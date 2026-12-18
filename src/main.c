#define R_NO_REMAP

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "lodepng.h"

// Conversion factor for DPI to pixels per metre
#define INCHES_PER_METRE (1.0 / 0.0254)

// Predefined compression levels, applied on top of LodePNG's default settings
typedef struct {
    unsigned btype;         // Block type (0 = uncompressed, 1 = fixed Huffman tree, 2 = dynamic Huffman tree)
    unsigned use_lz77;      // Whether to use LZ77
    unsigned windowsize;    // LZ77 window size, a power of two <= 32768
    unsigned nicematch;     // Threshold match length at which to stop searching
    unsigned lazymatching;  // Whether to use lazy matching
} compression_level;

static const compression_level compression_levels[] = {
    { 0, 0,  2048,  16, 0 },    // 0: No compression
    { 1, 1,   256,  32, 1 },    // 1: Fixed Huffman tree, small window
    { 1, 1,  1024,  64, 1 },    // 2: Fixed Huffman tree, medium window
    { 2, 1,  1024,  64, 1 },    // 3: Dynamic tree, medium window
    { 2, 1,  2048, 128, 1 },    // 4: LodePNG defaults
    { 2, 1,  8192, 128, 1 },    // 5: Dynamic tree, large window
    { 2, 1, 32768, 258, 1 }     // 6: Maximum compression
};

static void set_compression_level (LodePNGCompressSettings *settings, const int level)
{
    const int n_levels = (int) (sizeof(compression_levels) / sizeof(compression_level));
    if (level < 0 || level >= n_levels)
        Rf_error("Compression level must be between 0 and %d", n_levels - 1);
    
    const compression_level *values = &compression_levels[level];
    settings->btype = values->btype;
    settings->use_lz77 = values->use_lz77;
    settings->windowsize = values->windowsize;
    settings->minmatch = 3;
    settings->nicematch = values->nicematch;
    settings->lazymatching = values->lazymatching;
}

// Rescale a colour component at the specified bit depth to 8 bits, using the same arithmetic as LodePNG
static unsigned rescale_to_8bit (unsigned value, const unsigned bitdepth)
{
    const unsigned max_value = (1u << bitdepth) - 1u;
    if (value > max_value)
        value = max_value;
    return (value * (65535u / max_value)) >> 8;
}

// Convert a colour, stored in the image's colour mode (as in the bKGD and tRNS chunks), to an 8-bit RGB hex string
// Returns FALSE if the colour can't be converted (e.g. a palette index out of range)
static Rboolean colour_to_hex (char *buffer, const size_t length, const LodePNGColorMode *mode, const unsigned red, const unsigned green, const unsigned blue)
{
    // 8-bit components; using unsigned char lets the compiler see that each one fits in two hex digits
    unsigned char r, g, b;
    
    switch (mode->colortype)
    {
        case LCT_PALETTE:
        if (mode->palette == NULL || red >= mode->palettesize)
            return FALSE;
        r = mode->palette[4 * red];
        g = mode->palette[4 * red + 1];
        b = mode->palette[4 * red + 2];
        break;
        
        case LCT_GREY:
        case LCT_GREY_ALPHA:
        r = g = b = (unsigned char) rescale_to_8bit(red, mode->bitdepth);
        break;
        
        case LCT_RGB:
        case LCT_RGBA:
        r = (unsigned char) rescale_to_8bit(red, mode->bitdepth);
        g = (unsigned char) rescale_to_8bit(green, mode->bitdepth);
        b = (unsigned char) rescale_to_8bit(blue, mode->bitdepth);
        break;
        
        default:
        return FALSE;
    }
    
    snprintf(buffer, length, "#%02X%02X%02X", r, g, b);
    return TRUE;
}

// Check whether a string consists solely of ASCII characters
static Rboolean is_ascii (const char *string)
{
    for (const unsigned char *ptr = (const unsigned char *) string; *ptr != '\0'; ptr++)
    {
        if (*ptr > 0x7F)
            return FALSE;
    }
    return TRUE;
}

// Retrieve an element of a numeric or logical vector as a double, without coercing the whole vector; exactly one of
// the pointers should be non-NULL
static inline double get_value (const double *real_ptr, const int *int_ptr, const R_xlen_t index)
{
    if (real_ptr != NULL)
        return real_ptr[index];
    const int value = int_ptr[index];
    return (value == NA_INTEGER ? NA_REAL : (double) value);
}

// Quantise a value to the range 0 to max_value, given the window minimum and width. Missing values map to zero, and
// a zero-width window becomes a threshold at the minimum
// Number of days from 1970-01-01 to the specified date in the proleptic Gregorian calendar (after Howard Hinnant)
static double days_from_civil (int year, const unsigned month, const unsigned day)
{
    year -= (month <= 2);
    const int era = (year >= 0 ? year : year - 399) / 400;
    const unsigned year_of_era = (unsigned) (year - era * 400);
    const unsigned day_of_year = (153 * (month > 2 ? month - 3 : month + 9) + 2) / 5 + day - 1;
    const unsigned day_of_era = year_of_era * 365 + year_of_era / 4 - year_of_era / 100 + day_of_year;
    return (double) era * 146097.0 + (double) day_of_era - 719468.0;
}

// Create an R vector of significant bits from an sBIT chunk, with one value per output channel, clamped to the output
// bit depth. The chunk stores values for the channels of the file's colour type, which may differ from the output.
// Channels with no stored value (alpha derived from a colour key or palette) take the bit depth of their source
static SEXP sbit_vector (const LodePNGInfo *info, const unsigned out_channels, const unsigned out_bitdepth, const Rboolean indices)
{
    const LodePNGColorType colortype = info->color.colortype;
    const unsigned file_bitdepth = (colortype == LCT_PALETTE ? 8 : info->color.bitdepth);
    const Rboolean file_alpha = (colortype == LCT_GREY_ALPHA || colortype == LCT_RGBA);
    const unsigned colour_bits[3] = { info->sbit_r, info->sbit_g, info->sbit_b };
    
    // Indices: just the three palette components
    if (indices)
    {
        SEXP result = PROTECT(Rf_allocVector(INTSXP, 3));
        for (int i=0; i<3; i++)
            INTEGER(result)[i] = (int) colour_bits[i];
        UNPROTECT(1);
        return result;
    }
    
    const Rboolean out_alpha = (out_channels == 2 || out_channels == 4);
    const unsigned out_colours = out_channels - (out_alpha ? 1 : 0);
    const Rboolean file_grey = (colortype == LCT_GREY || colortype == LCT_GREY_ALPHA);
    SEXP result = PROTECT(Rf_allocVector(INTSXP, (R_xlen_t) out_channels));
    int *ptr = INTEGER(result);
    for (unsigned i=0; i<out_colours; i++)
    {
        const unsigned bits = (file_grey ? colour_bits[0] : colour_bits[out_colours == 1 ? 0 : i]);
        ptr[i] = (int) (bits < out_bitdepth ? bits : out_bitdepth);
    }
    if (out_alpha)
    {
        const unsigned bits = (file_alpha ? info->sbit_a : file_bitdepth);
        ptr[out_colours] = (int) (bits < out_bitdepth ? bits : out_bitdepth);
    }
    UNPROTECT(1);
    return result;
}

static unsigned quantise (const double value, const double min, const double range_width, const unsigned max_value)
{
    if (ISNAN(value))
        return 0;
    else if (range_width <= 0.0)
        return (value > min ? max_value : 0);
    
    const double scaled = round((value - min) / range_width * (double) max_value);
    if (scaled < 0.0)
        return 0;
    else if (scaled > (double) max_value)
        return max_value;
    else
        return (unsigned) scaled;
}

// Resources allocated on the C heap, which must be released even if an R error occurs
typedef struct {
    LodePNGState state;
    unsigned char *png;
    unsigned char *data;
    FILE *file;
} png_resources;

static void init_resources (png_resources *resources)
{
    lodepng_state_init(&resources->state);
    resources->png = NULL;
    resources->data = NULL;
    resources->file = NULL;
}

static void cleanup_resources (void *ptr)
{
    png_resources *resources = (png_resources *) ptr;
    lodepng_state_cleanup(&resources->state);
    free(resources->png);
    free(resources->data);
    resources->png = resources->data = NULL;
    if (resources->file != NULL)
        fclose(resources->file);
    resources->file = NULL;
}

// Make sure that the PNG buffer can hold at least the specified number of bytes, returning FALSE on failure
static Rboolean reserve_png_buffer (png_resources *resources, size_t *capacity, const size_t required)
{
    if (required <= *capacity)
        return TRUE;
    size_t new_capacity = (*capacity > 0 ? *capacity : 1024);
    while (new_capacity < required)
        new_capacity *= 2;
    unsigned char *buffer = (unsigned char *) realloc(resources->png, new_capacity);
    if (buffer == NULL)
        return FALSE;
    resources->png = buffer;
    *capacity = new_capacity;
    return TRUE;
}

// Read the chunks of a PNG file into memory for metadata purposes, skipping the contents of the image data (IDAT)
// chunks, which are usually most of the file. These are kept with zero length, so that the chunk structure is
// preserved. A chunk that is cut off by the end of the file is kept as far as it goes, so that the problem can be
// reported later. Returns a LodePNG error code
static unsigned load_metadata (png_resources *resources, const char *filename, size_t *buffer_size, double *file_size)
{
    FILE *file = resources->file = fopen(filename, "rb");
    if (file == NULL)
        return 78;
    long size = -1;
    if (fseek(file, 0, SEEK_END) == 0)
        size = ftell(file);
    if (size < 0 || fseek(file, 0, SEEK_SET) != 0)
        return 78;
    *file_size = (double) size;
    
    // Signature
    size_t capacity = 0, used = 0;
    if (!reserve_png_buffer(resources, &capacity, 1024))
        return 83;
    used = fread(resources->png, 1, 8, file);
    
    // Chunks: each has a length, a type, the data and a CRC
    unsigned char header[8];
    while (used >= 8 && fread(header, 1, 8, file) == 8)
    {
        const unsigned length = lodepng_chunk_length(header);
        const Rboolean is_idat = lodepng_chunk_type_equals(header, "IDAT");
        
        // Lengths over 2^31-1 are invalid, and will be flagged by LodePNG; we can go no further
        if (length > 2147483643u)
        {
            if (!reserve_png_buffer(resources, &capacity, used + 8))
                return 83;
            memcpy(resources->png + used, header, 8);
            used += 8;
            break;
        }
        
        if (is_idat && (double) ftell(file) + (double) length + 4.0 > *file_size)
        {
            // An IDAT chunk cut off by the end of the file: keep just the header, so that LodePNG sees the problem
            if (!reserve_png_buffer(resources, &capacity, used + 8))
                return 83;
            memcpy(resources->png + used, header, 8);
            used += 8;
            break;
        }
        else if (is_idat)
        {
            // Store an empty IDAT chunk (with a dummy CRC, which is not checked when inspecting), and skip the data
            if (!reserve_png_buffer(resources, &capacity, used + 12))
                return 83;
            memcpy(resources->png + used, header, 8);
            memset(resources->png + used, 0, 4);
            memset(resources->png + used + 8, 0, 4);
            used += 12;
            if (fseek(file, (long) length + 4, SEEK_CUR) != 0)
                break;
        }
        else
        {
            // Store the whole chunk, including its CRC
            if (!reserve_png_buffer(resources, &capacity, used + 12 + (size_t) length))
                return 83;
            memcpy(resources->png + used, header, 8);
            const size_t n_read = fread(resources->png + used + 8, 1, (size_t) length + 4, file);
            used += 8 + n_read;
            if (n_read != (size_t) length + 4 || lodepng_chunk_type_equals(header, "IEND"))
                break;
        }
    }
    
    fclose(file);
    resources->file = NULL;
    *buffer_size = used;
    return 0;
}

// Walk the chunks in a PNG blob, counting their types in order, with consecutive repeats (as with IDAT chunks)
// collapsed into one, and storing them in the result vector if one is given. The walk stops at any chunk whose type
// isn't made of letters, as required
static R_xlen_t walk_chunk_types (const unsigned char *png, const size_t png_size, SEXP result)
{
    const unsigned char *end = png + png_size;
    const unsigned char *previous = NULL;
    R_xlen_t count = 0;
    for (const unsigned char *chunk = lodepng_chunk_next_const(png, end); chunk < end && end - chunk >= 8; chunk = lodepng_chunk_next_const(chunk, end))
    {
        Rboolean valid = TRUE;
        for (int i=4; i<8; i++)
        {
            const unsigned char c = chunk[i];
            if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')))
                valid = FALSE;
        }
        if (!valid)
            break;
        if (previous == NULL || memcmp(previous + 4, chunk + 4, 4) != 0)
        {
            if (result != R_NilValue)
                SET_STRING_ELT(result, count, Rf_mkCharLen((const char *) chunk + 4, 4));
            count++;
        }
        previous = chunk;
    }
    return count;
}

// Create a character vector of the chunk types in a PNG blob, as above: count them first, then store them
static SEXP chunk_types (const unsigned char *png, const size_t png_size)
{
    const R_xlen_t count = walk_chunk_types(png, png_size, R_NilValue);
    SEXP result = PROTECT(Rf_allocVector(STRSXP, count));
    walk_chunk_types(png, png_size, result);
    UNPROTECT(1);
    return result;
}

// Retrieve a named element from a list, or R_NilValue if there isn't one
static SEXP get_metadata (SEXP metadata, const char *name)
{
    SEXP names = Rf_getAttrib(metadata, R_NamesSymbol);
    if (!Rf_isString(names))
        return R_NilValue;
    for (R_xlen_t i=0; i<Rf_xlength(names); i++)
    {
        if (strcmp(CHAR(STRING_ELT(names,i)), name) == 0)
            return VECTOR_ELT(metadata, i);
    }
    return R_NilValue;
}

// Retrieve a numeric attribute of length 1 or max_length, whose values must be finite and positive, into the values
// array, recycling a single value if necessary. Returns FALSE if the attribute is not set
static Rboolean get_positive_attrib (SEXP metadata, const char *name, double *values, const R_xlen_t max_length)
{
    SEXP attrib = get_metadata(metadata, name);
    if (Rf_isNull(attrib))
        return FALSE;
    
    const R_xlen_t length = Rf_xlength(attrib);
    if (!Rf_isNumeric(attrib) || (length != 1 && length != max_length))
        Rf_error("The \"%s\" attribute must be a numeric vector of length %s", name, max_length == 1 ? "1" : "1 or 2");
    
    SEXP real_attrib = PROTECT(Rf_coerceVector(attrib, REALSXP));
    for (R_xlen_t i=0; i<max_length; i++)
    {
        values[i] = REAL(real_attrib)[length == 1 ? 0 : i];
        if (!R_FINITE(values[i]) || values[i] <= 0.0)
            Rf_error("The \"%s\" attribute must contain only finite, positive values", name);
    }
    UNPROTECT(1);
    return TRUE;
}

// Extract a file name from an R object, translating it to the native encoding for use with fopen() (tilde expansion
// is done on the R side)
static const char * get_filename (SEXP file)
{
    if (!Rf_isString(file) || Rf_length(file) != 1 || STRING_ELT(file,0) == NA_STRING)
        Rf_error("File name must be a single, non-missing string");
    return Rf_translateChar(STRING_ELT(file,0));
}

// Describe the source of PNG data for error messages: a quoted file name, or a generic description for raw vectors
static const char * describe_source (const char *filename)
{
    if (filename == NULL)
        return "PNG data";
    const size_t length = strlen(filename) + 3;
    char *description = R_alloc(length, 1);
    snprintf(description, length, "\"%s\"", filename);
    return description;
}

// Retrieve a range-type attribute (a numeric 2-vector, in either order) into min and max. Returns FALSE if the
// attribute is not set, or doesn't have length 2
static Rboolean get_range_attrib (SEXP metadata, const char *name, double *min, double *max)
{
    SEXP attrib = get_metadata(metadata, name);
    if (Rf_isNull(attrib) || Rf_length(attrib) != 2)
        return FALSE;
    
    SEXP real_attrib = PROTECT(Rf_coerceVector(attrib, REALSXP));
    const double *values = REAL(real_attrib);
    *min = (values[0] < values[1] ? values[0] : values[1]);
    *max = (values[0] > values[1] ? values[0] : values[1]);
    UNPROTECT(1);
    
    if (!R_FINITE(*min) || !R_FINITE(*max))
        Rf_error("The \"%s\" attribute must contain only finite values", name);
    return TRUE;
}

// Round a value for storage in a pHYs chunk field, which the PNG specification limits to 2^31-1
static unsigned to_phys_value (const double value, const char *name)
{
    const double rounded = round(value);
    if (rounded < 1.0 || rounded > 2147483647.0)
        Rf_error("The \"%s\" attribute is outside the range that can be stored", name);
    return (unsigned) rounded;
}

typedef struct {
    png_resources resources;
    SEXP file;
    int mode;
    int bitdepth;
    Rboolean indexed;
    Rboolean recover;
} read_args;

// Modes for read_png(): metadata only, an integer array, or a native raster
#define READ_METADATA   0
#define READ_ARRAY      1
#define READ_NATIVE     2

static SEXP read_png_body (void *ptr)
{
    read_args *args = (read_args *) ptr;
    LodePNGState *state = &args->resources.state;
    const LodePNGInfo *info = &state->info_png;
    unsigned error;
    unsigned width, height, channels = 0;
    const unsigned char *png;
    size_t png_size;
    double file_size = 0.0;
    const char *filename = NULL;
    
    // Use the data in a raw vector directly, or read the file into memory
    if (TYPEOF(args->file) == RAWSXP)
    {
        png = RAW(args->file);
        png_size = (size_t) XLENGTH(args->file);
        file_size = (double) png_size;
    }
    else
    {
        filename = get_filename(args->file);
        
        // When only metadata is needed, the image data is skipped
        if (args->mode == READ_METADATA)
            error = load_metadata(&args->resources, filename, &png_size, &file_size);
        else
            error = lodepng_load_file(&args->resources.png, &png_size, filename);
        if (error)
            Rf_error("Failed to read \"%s\": %s", filename, lodepng_error_text(error));
        png = args->resources.png;
    }
    const char *source = describe_source(filename);
    
    // When recovering data, ignore checksum errors, unknown critical chunks and problems at the end of the file
    if (args->recover)
    {
        state->decoder.ignore_crc = 1;
        state->decoder.ignore_critical = 1;
        state->decoder.ignore_end = 1;
        state->decoder.zlibsettings.ignore_adler32 = 1;
    }
    
    // Read basic metadata from the image blob
    error = lodepng_inspect(&width, &height, state, png, png_size);
    if (error)
        Rf_error("Failed to read %s: %s", source, lodepng_error_text(error));
    
    // Read the metadata chunks that LodePNG understands, without decompressing the image data. The palette and any
    // transparency information (PLTE and tRNS chunks) must come before the image data, and we need them to decide on
    // the output format, so when reading pixel data we stop at the first IDAT chunk. (lodepng_decode() resets and
    // rereads all of this.) When inspecting, all chunks are read; unlike lodepng_decode(), this doesn't validate the
    // image data, but it does check each metadata chunk
    const unsigned char *end = png + png_size;
    for (const unsigned char *chunk = lodepng_chunk_next_const(png, end); chunk < end; chunk = lodepng_chunk_next_const(chunk, end))
    {
        // A fragment too short to hold a chunk header means the data has been cut off (error 30), and its type can't
        // be read without going past the end
        if (end - chunk < 8)
        {
            if (!args->recover)
                Rf_error("Failed to read %s: %s", source, lodepng_error_text(30));
            break;
        }
        if (lodepng_chunk_type_equals(chunk, "IEND") || (args->mode != READ_METADATA && lodepng_chunk_type_equals(chunk, "IDAT")))
            break;
        error = lodepng_inspect_chunk(state, (size_t) (chunk - png), png, png_size);
        if (error && !args->recover)
            Rf_error("Failed to read %s: %s", source, lodepng_error_text(error));
    }
    
    // For greyscale and RGB images, a tRNS chunk defines a colour key: a single colour that is fully transparent.
    // Such images are returned with an alpha channel
    const Rboolean has_key = (info->color.key_defined != 0);
    
    // Palette images are returned as indices if requested, or otherwise with as few channels as the palette needs
    const Rboolean as_indices = (args->indexed && args->mode == READ_ARRAY && info->color.colortype == LCT_PALETTE);
    Rboolean palette_grey = TRUE, palette_opaque = TRUE;
    if (info->color.colortype == LCT_PALETTE)
    {
        if (info->color.palette == NULL || info->color.palettesize == 0)
            Rf_error("Failed to read %s: palette image has no palette", source);
        for (size_t l=0; l<info->color.palettesize; l++)
        {
            const unsigned char *entry = info->color.palette + 4 * l;
            if (entry[0] != entry[1] || entry[0] != entry[2])
                palette_grey = FALSE;
            if (entry[3] != 255)
                palette_opaque = FALSE;
        }
    }
    
    // Figure out the number of channels
    switch (info->color.colortype)
    {
        case LCT_GREY:
        channels = (has_key ? 2 : 1);
        break;
        
        case LCT_GREY_ALPHA:
        channels = 2;
        break;
        
        case LCT_RGB:
        channels = (has_key ? 4 : 3);
        break;
        
        case LCT_RGBA:
        channels = 4;
        break;
        
        case LCT_PALETTE:
        channels = (as_indices ? 1 : (palette_grey ? 1 : 3) + (palette_opaque ? 0 : 1));
        break;
        
        default:
        Rf_error("Failed to read %s: unexpected colour type", source);
    }
    
    // The bit depth of the result, which significant bit counts are relative to
    unsigned out_bitdepth;
    if (args->mode == READ_NATIVE || as_indices)
        out_bitdepth = 8;
    else if (args->mode == READ_ARRAY)
        out_bitdepth = (args->bitdepth == 16 || (args->bitdepth == 0 && info->color.bitdepth == 16)) ? 16 : 8;
    else
        out_bitdepth = (info->color.colortype == LCT_PALETTE ? 8 : info->color.bitdepth);
    
    SEXP image, dim, class, asp, dpi, pixdim, text_keys, text_vals;
    char background[8] = "";
    const R_xlen_t length = (R_xlen_t) width * height * channels;
    
    if (args->mode == READ_NATIVE)
    {
        // Native rasters are always 8-bit RGBA
        state->info_raw.colortype = LCT_RGBA;
        state->info_raw.bitdepth = 8;
        error = lodepng_decode(&args->resources.data, &width, &height, state, png, png_size);
        if (error)
            Rf_error("Failed to read %s: %s", source, lodepng_error_text(error));
        free(args->resources.png);
        args->resources.png = NULL;
        png = NULL;
        
        // Each pixel is packed into an integer, with red in the lowest byte and alpha in the highest (as with
        // R_RGBA()), in row-major order. Signed and unsigned ints may alias, so we write through an unsigned pointer
        const unsigned char *data_ptr = args->resources.data;
        const size_t n_pixels = (size_t) width * height;
        PROTECT(image = Rf_allocVector(INTSXP, (R_xlen_t) n_pixels));
        unsigned int *image_ptr = (unsigned int *) INTEGER(image);
        for (size_t l=0; l<n_pixels; l++, data_ptr += 4)
            image_ptr[l] = (unsigned) data_ptr[0] | ((unsigned) data_ptr[1] << 8) | ((unsigned) data_ptr[2] << 16) | ((unsigned) data_ptr[3] << 24);
        
        PROTECT(dim = Rf_allocVector(INTSXP,2));
        INTEGER(dim)[0] = height;
        INTEGER(dim)[1] = width;
        Rf_setAttrib(image, R_DimSymbol, dim);
        Rf_setAttrib(image, R_ClassSymbol, PROTECT(Rf_mkString("nativeRaster")));
        Rf_setAttrib(image, Rf_install("channels"), PROTECT(Rf_ScalarInteger(channels)));
        UNPROTECT(3);
    }
    else if (as_indices)
    {
        // Decode without colour conversion, so that we get the palette indices, packed at the file's bit depth with
        // no padding between rows
        const unsigned bitdepth = info->color.bitdepth;
        state->decoder.color_convert = 0;
        error = lodepng_decode(&args->resources.data, &width, &height, state, png, png_size);
        if (error)
            Rf_error("Failed to read %s: %s", source, lodepng_error_text(error));
        free(args->resources.png);
        args->resources.png = NULL;
        png = NULL;
        const unsigned char *data = args->resources.data;
        
        // Unpack the indices in R's order, converting to 1-based values
        PROTECT(image = Rf_allocVector(INTSXP, (R_xlen_t) width * height));
        int *image_ptr = INTEGER(image);
        const unsigned mask = (1u << bitdepth) - 1;
        for (unsigned j=0; j<width; j++)
        {
            for (unsigned i=0; i<height; i++)
            {
                const size_t pixel = (size_t) i * width + j;
                unsigned index;
                if (bitdepth == 8)
                    index = data[pixel];
                else
                {
                    const size_t bit = pixel * bitdepth;
                    index = (data[bit >> 3] >> (8 - bitdepth - (bit & 7))) & mask;
                }
                *image_ptr++ = (int) index + 1;
            }
        }
        
        PROTECT(dim = Rf_allocVector(INTSXP,2));
        INTEGER(dim)[0] = height;
        INTEGER(dim)[1] = width;
        Rf_setAttrib(image, R_DimSymbol, dim);
        
        PROTECT(class = Rf_allocVector(STRSXP,2));
        SET_STRING_ELT(class, 0, Rf_mkChar("indexed"));
        SET_STRING_ELT(class, 1, Rf_mkChar("loder"));
        Rf_setAttrib(image, R_ClassSymbol, class);
        
        // The palette, as colour strings, including alpha only if any entry is transparent
        const size_t palette_size = info->color.palettesize;
        SEXP palette = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t) palette_size));
        char colour[10];
        for (size_t l=0; l<palette_size; l++)
        {
            const unsigned char *entry = info->color.palette + 4 * l;
            if (palette_opaque)
                snprintf(colour, sizeof(colour), "#%02X%02X%02X", entry[0], entry[1], entry[2]);
            else
                snprintf(colour, sizeof(colour), "#%02X%02X%02X%02X", entry[0], entry[1], entry[2], entry[3]);
            SET_STRING_ELT(palette, (R_xlen_t) l, Rf_mkChar(colour));
        }
        Rf_setAttrib(image, Rf_install("palette"), palette);
        UNPROTECT(3);
    }
    else if (args->mode == READ_ARRAY)
    {
        // Set the required colour type and bit depth (8 or 16, or matching the file if zero), and decode the blob.
        // LodePNG can't convert greyscale images to 16 bits, so images that aren't already 16-bit are always decoded
        // at 8 bits, and scaled up afterwards if necessary, by a factor of 257 (as LodePNG does for colour images)
        const unsigned bitdepth = (args->bitdepth == 16 || (args->bitdepth == 0 && info->color.bitdepth == 16)) ? 16 : 8;
        const unsigned decode_bitdepth = (info->color.bitdepth == 16 ? bitdepth : 8);
        const int scale = (bitdepth == decode_bitdepth ? 1 : 257);
        const unsigned max_value = (1u << bitdepth) - 1;
        
        // Palette images are expanded to RGBA, and images with a colour key gain an alpha channel. LodePNG also can't
        // convert to 16-bit grey + alpha, so in that case we decode to RGBA and use only the red and alpha channels
        unsigned src_channels = channels;
        unsigned src_index[4] = { 0, 1, 2, 3 };
        switch (info->color.colortype)
        {
            case LCT_PALETTE:
            switch (channels)
            {
                case 1: state->info_raw.colortype = LCT_GREY;        break;
                case 2: state->info_raw.colortype = LCT_GREY_ALPHA;  break;
                case 3: state->info_raw.colortype = LCT_RGB;         break;
                default: state->info_raw.colortype = LCT_RGBA;       break;
            }
            break;
            
            case LCT_GREY:
            if (has_key && decode_bitdepth == 16)
            {
                state->info_raw.colortype = LCT_RGBA;
                src_channels = 4;
                src_index[1] = 3;
            }
            else
                state->info_raw.colortype = (has_key ? LCT_GREY_ALPHA : LCT_GREY);
            break;
            
            case LCT_RGB:
            state->info_raw.colortype = (has_key ? LCT_RGBA : LCT_RGB);
            break;
            
            default:
            state->info_raw.colortype = info->color.colortype;
        }
        state->info_raw.bitdepth = decode_bitdepth;
        error = lodepng_decode(&args->resources.data, &width, &height, state, png, png_size);
        if (error)
            Rf_error("Failed to read %s: %s", source, lodepng_error_text(error));
        
        // The encoded data is no longer needed, if we allocated it
        free(args->resources.png);
        args->resources.png = NULL;
        png = NULL;
        const unsigned char *data = args->resources.data;
        
        // LodePNG returns pixel data in row-major order with interleaved channels, while R arrays are column-major
        // with channels last. Loop in R's order, so that the (larger) output is written contiguously. 16-bit samples
        // are big-endian
        PROTECT(image = Rf_allocVector(INTSXP,length));
        int *image_ptr = INTEGER(image);
        const size_t sample_bytes = decode_bitdepth / 8;
        const size_t pixel_stride = (size_t) src_channels * sample_bytes;
        const size_t row_stride = (size_t) width * pixel_stride;
        for (unsigned k=0; k<channels; k++)
        {
            for (unsigned j=0; j<width; j++)
            {
                const unsigned char *data_ptr = data + (size_t) j * pixel_stride + src_index[k] * sample_bytes;
                if (decode_bitdepth == 8)
                {
                    for (unsigned i=0; i<height; i++, data_ptr += row_stride)
                        *image_ptr++ = (int) *data_ptr * scale;
                }
                else
                {
                    for (unsigned i=0; i<height; i++, data_ptr += row_stride)
                        *image_ptr++ = ((int) data_ptr[0] << 8) | (int) data_ptr[1];
                }
            }
        }
        
        // Set the image dimensions
        PROTECT(dim = Rf_allocVector(INTSXP,3));
        int *dim_ptr = INTEGER(dim);
        dim_ptr[0] = height;
        dim_ptr[1] = width;
        dim_ptr[2] = channels;
        Rf_setAttrib(image, R_DimSymbol, dim);
        
        // Set the object class
        PROTECT(class = Rf_allocVector(STRSXP,2));
        SET_STRING_ELT(class, 0, Rf_mkChar("loder"));
        SET_STRING_ELT(class, 1, Rf_mkChar("array"));
        Rf_setAttrib(image, R_ClassSymbol, class);
        
        // Set the theoretical range of the data, and the bit depth that it corresponds to
        SEXP range;
        PROTECT(range = Rf_allocVector(INTSXP,2));
        INTEGER(range)[0] = 0;
        INTEGER(range)[1] = (int) max_value;
        Rf_setAttrib(image, Rf_install("range"), range);
        Rf_setAttrib(image, Rf_install("bitdepth"), PROTECT(Rf_ScalarInteger((int) bitdepth)));
        
        // The alpha channel, if present, is always on the same scale
        if (channels == 2 || channels == 4)
            Rf_setAttrib(image, Rf_install("alpharange"), range);
        
        UNPROTECT(4);
    }
    else
    {
        // We don't need the data, so return the file name with attributes, or NA for raw vectors
        PROTECT(image = (filename == NULL ? Rf_ScalarString(NA_STRING) : Rf_duplicate(args->file)));
        
        // Set the object class and other basic attributes
        Rf_setAttrib(image, R_ClassSymbol, PROTECT(Rf_mkString("lodermeta")));
        Rf_setAttrib(image, Rf_install("width"), PROTECT(Rf_ScalarInteger(width)));
        Rf_setAttrib(image, Rf_install("height"), PROTECT(Rf_ScalarInteger(height)));
        Rf_setAttrib(image, Rf_install("channels"), PROTECT(Rf_ScalarInteger(channels)));
        Rf_setAttrib(image, Rf_install("bitdepth"), PROTECT(Rf_ScalarInteger(info->color.bitdepth)));
        Rf_setAttrib(image, Rf_install("filesize"), PROTECT(Rf_ScalarReal(file_size)));
        Rf_setAttrib(image, Rf_install("interlaced"), PROTECT(Rf_ScalarLogical(info->interlace_method)));
        Rf_setAttrib(image, Rf_install("chunks"), PROTECT(chunk_types(png, png_size)));
        
        // If a palette is used, capture the number of colours
        if (info->color.colortype == LCT_PALETTE)
        {
            Rf_setAttrib(image, Rf_install("palette"), PROTECT(Rf_ScalarInteger((int) info->color.palettesize)));
            UNPROTECT(1);
        }
        
        UNPROTECT(8);
    }
    
    // When inspecting, report any colour key as a hex code
    if (args->mode == READ_METADATA && info->color.key_defined && colour_to_hex(background, sizeof(background), &info->color, info->color.key_r, info->color.key_g, info->color.key_b))
    {
        Rf_setAttrib(image, Rf_install("colkey"), PROTECT(Rf_mkString(background)));
        UNPROTECT(1);
    }
    
    // If a background colour is defined in the file, convert it to a hex code and store it
    if (info->background_defined && colour_to_hex(background, sizeof(background), &info->color, info->background_r, info->background_g, info->background_b))
    {
        Rf_setAttrib(image, Rf_install("background"), PROTECT(Rf_mkString(background)));
        UNPROTECT(1);
    }

    // Significant bits, one value per channel of the result
    if (info->sbit_defined)
    {
        Rf_setAttrib(image, Rf_install("sigbits"), PROTECT(sbit_vector(info, args->mode == READ_NATIVE ? 4 : channels, out_bitdepth, as_indices)));
        UNPROTECT(1);
    }
    
    // Last modification time, as a POSIXct value in UTC. Invalid times are ignored
    const LodePNGTime *time = &info->time;
    if (info->time_defined && time->month >= 1 && time->month <= 12 && time->day >= 1 && time->day <= 31 && time->hour <= 23 && time->minute <= 59 && time->second <= 60)
    {
        SEXP time_ = PROTECT(Rf_ScalarReal(days_from_civil((int) time->year, time->month, time->day) * 86400.0 + time->hour * 3600.0 + time->minute * 60.0 + (double) time->second));
        SEXP time_class = PROTECT(Rf_allocVector(STRSXP, 2));
        SET_STRING_ELT(time_class, 0, Rf_mkChar("POSIXct"));
        SET_STRING_ELT(time_class, 1, Rf_mkChar("POSIXt"));
        Rf_setAttrib(time_, R_ClassSymbol, time_class);
        Rf_setAttrib(time_, Rf_install("tzone"), PROTECT(Rf_mkString("UTC")));
        Rf_setAttrib(image, Rf_install("time"), time_);
        UNPROTECT(3);
    }
    
    // Set the aspect ratio or DPI/pixel size if available (zero values are invalid, and ignored)
    if (info->phys_defined && info->phys_x > 0 && info->phys_y > 0)
    {
        if (info->phys_unit == 0)
        {
            PROTECT(asp = Rf_allocVector(REALSXP,1));
            *REAL(asp) = (double) info->phys_y / (double) info->phys_x;
            Rf_setAttrib(image, Rf_install("asp"), asp);
            UNPROTECT(1);
        }
        else
        {
            PROTECT(dpi = Rf_allocVector(REALSXP,2));
            PROTECT(pixdim = Rf_allocVector(REALSXP,2));
            REAL(dpi)[0] = (double) info->phys_x / INCHES_PER_METRE;
            REAL(dpi)[1] = (double) info->phys_y / INCHES_PER_METRE;
            REAL(pixdim)[0] = 1000.0 / (double) info->phys_x;
            REAL(pixdim)[1] = 1000.0 / (double) info->phys_y;
            Rf_setAttrib(image, Rf_install("dpi"), dpi);
            Rf_setAttrib(image, Rf_install("pixdim"), pixdim);
            Rf_setAttrib(image, Rf_install("pixunits"), PROTECT(Rf_mkString("mm")));
            UNPROTECT(3);
        }
    }
    
    // Convert text chunks. Per the PNG specification, all keywords and tEXt/zTXt strings are Latin-1, while iTXt
    // strings are UTF-8. Keywords are used as names; the translated keywords and language tags of iTXt chunks are not
    // currently returned
    const size_t n_itext = info->itext_num, n_text = info->text_num;
    if (n_itext + n_text > 0)
    {
        PROTECT(text_keys = Rf_allocVector(STRSXP, (R_xlen_t) (n_itext + n_text)));
        PROTECT(text_vals = Rf_allocVector(STRSXP, (R_xlen_t) (n_itext + n_text)));
        
        for (size_t i=0; i<n_itext; i++)
        {
            SET_STRING_ELT(text_keys, i, Rf_mkCharCE(info->itext_keys[i], CE_LATIN1));
            SET_STRING_ELT(text_vals, i, Rf_mkCharCE(info->itext_strings[i], CE_UTF8));
        }
        for (size_t i=0; i<n_text; i++)
        {
            SET_STRING_ELT(text_keys, n_itext+i, Rf_mkCharCE(info->text_keys[i], CE_LATIN1));
            SET_STRING_ELT(text_vals, n_itext+i, Rf_mkCharCE(info->text_strings[i], CE_LATIN1));
        }
        
        Rf_setAttrib(text_vals, R_NamesSymbol, text_keys);
        Rf_setAttrib(image, Rf_install("text"), text_vals);
        UNPROTECT(2);
    }
    
    UNPROTECT(1);
    return image;
}

SEXP read_png (SEXP file_, SEXP mode_, SEXP bitdepth_, SEXP indexed_, SEXP recover_)
{
    // All the work is done by read_png_body(), with C heap memory freed afterwards whether or not an error occurs
    read_args args;
    args.file = file_;
    args.mode = Rf_asInteger(mode_);
    args.bitdepth = Rf_asInteger(bitdepth_);
    args.indexed = (Rf_asLogical(indexed_) == TRUE);
    args.recover = (Rf_asLogical(recover_) == TRUE);
    if (args.mode < READ_METADATA || args.mode > READ_NATIVE)
        Rf_error("Invalid read mode");
    if (args.bitdepth != 0 && args.bitdepth != 8 && args.bitdepth != 16)
        Rf_error("Bit depth must be 8 or 16");
    init_resources(&args.resources);
    return R_ExecWithCleanup(read_png_body, &args, cleanup_resources, &args.resources);
}

typedef struct {
    png_resources resources;
    SEXP image;
    SEXP metadata;
    SEXP file;
    int compression_level;
    Rboolean interlace;
    int filter;
    Rboolean compress_text;
} write_args;

static SEXP write_png_body (void *ptr)
{
    write_args *args = (write_args *) ptr;
    LodePNGState *state = &args->resources.state;
    SEXP image_ = args->image;
    SEXP metadata = args->metadata;
    if (TYPEOF(metadata) != VECSXP)
        Rf_error("Image metadata must be a list");
    unsigned width, height, channels;
    
    const char *filename = (Rf_isNull(args->file) ? NULL : get_filename(args->file));
    
    // Native rasters are integer matrices of packed 8-bit RGBA values, stored in row-major order
    const Rboolean is_native = Rf_inherits(image_, "nativeRaster");
    
    // Read the image dimensions from the source object
    SEXP dim = Rf_getAttrib(image_, R_DimSymbol);
    if (Rf_isNull(dim))
        Rf_error("Image does not have a \"dim\" attribute");
    const int n_dims = Rf_length(dim);
    if (n_dims < 2 || n_dims > 3 || (is_native && n_dims != 2))
        Rf_error("Image must have two or three dimensions (or two for native rasters)");
    const int *dim_ptr = INTEGER(dim);
    if (dim_ptr[0] < 1 || dim_ptr[1] < 1)
        Rf_error("Image must have nonzero width and height");
    if (n_dims == 3 && (dim_ptr[2] < 1 || dim_ptr[2] > 4))
        Rf_error("Image must have between 1 and 4 channels");
    height = (unsigned) dim_ptr[0];
    width = (unsigned) dim_ptr[1];
    channels = (is_native ? 4u : (n_dims == 3 ? (unsigned) dim_ptr[2] : 1u));
    const unsigned input_channels = channels;
    
    // Check for a bit depth, which may be 8 (the default) or 16
    unsigned bitdepth = 8;
    SEXP bitdepth_ = get_metadata(metadata, "bitdepth");
    if (!Rf_isNull(bitdepth_))
    {
        const double value = (Rf_isNumeric(bitdepth_) && Rf_length(bitdepth_) == 1) ? Rf_asReal(bitdepth_) : NA_REAL;
        if (value != 8.0 && value != 16.0)
            Rf_error("Bit depth must be 8 or 16");
        bitdepth = (unsigned) value;
    }
    if (is_native && bitdepth != 8)
        Rf_error("Native rasters can only be written with a bit depth of 8");
    const size_t sample_bytes = bitdepth / 8;
    
    // Check that the image data is numeric or logical; values are converted to double as needed, to avoid a copy
    const int image_type = TYPEOF(image_);
    if (is_native ? image_type != INTSXP : (image_type != INTSXP && image_type != LGLSXP && image_type != REALSXP))
        Rf_error(is_native ? "Native raster data must be integer" : "Image data must be numeric or logical");
    if (Rf_xlength(image_) != (R_xlen_t) width * height * (is_native ? 1 : channels))
        Rf_error("Image data length does not match its dimensions");
    
    // Images with a palette attribute contain palette indices. writePng() standardises the palette to an integer
    // vector of RGBA values, four per colour
    SEXP palette = (is_native ? R_NilValue : get_metadata(metadata, "palette"));
    const Rboolean is_indexed = !Rf_isNull(palette);
    size_t palette_size = 0;
    if (is_indexed)
    {
        if (TYPEOF(palette) != INTSXP || Rf_xlength(palette) % 4 != 0)
            Rf_error("Palette must be an integer vector of RGBA values");
        palette_size = (size_t) Rf_xlength(palette) / 4;
        if (palette_size < 1 || palette_size > 256)
            Rf_error("Palette must contain between 1 and 256 colours");
        if (channels != 1)
            Rf_error("Indexed images must have a single channel");
        if (image_type == LGLSXP)
            Rf_error("Indexed image data must be numeric");
    }
    
    unsigned error;
    size_t png_size;
    unsigned char *data;
    const size_t n_pixels = (size_t) width * height;
    
    if (is_native)
    {
        png_size = n_pixels * 4;
        data = (unsigned char *) R_alloc(png_size, 1);
        // Unpack each pixel into bytes, with red in the lowest byte of the integer; the order already matches
        const unsigned int *image_ptr = (const unsigned int *) INTEGER(image_);
        unsigned char *data_ptr = data;
        for (size_t l=0; l<n_pixels; l++)
        {
            const unsigned int value = image_ptr[l];
            *data_ptr++ = (unsigned char) (value & 0xff);
            *data_ptr++ = (unsigned char) ((value >> 8) & 0xff);
            *data_ptr++ = (unsigned char) ((value >> 16) & 0xff);
            *data_ptr++ = (unsigned char) ((value >> 24) & 0xff);
        }
    }
    else if (is_indexed)
    {
        // Use the smallest bit depth that can hold all the palette indices
        bitdepth = (palette_size <= 2 ? 1 : (palette_size <= 4 ? 2 : (palette_size <= 16 ? 4 : 8)));
        
        // The palette is attached to both the raw and PNG colour modes, and automatic conversion is disabled, so that
        // the palette and indices are stored exactly as given
        const int *palette_ptr = INTEGER(palette);
        for (size_t l=0; l<palette_size; l++)
        {
            const int *entry = palette_ptr + 4 * l;
            for (int c=0; c<4; c++)
            {
                if (entry[c] == NA_INTEGER || entry[c] < 0 || entry[c] > 255)
                    Rf_error("Palette values must be between 0 and 255");
            }
            if (lodepng_palette_add(&state->info_raw, entry[0], entry[1], entry[2], entry[3]) || lodepng_palette_add(&state->info_png.color, entry[0], entry[1], entry[2], entry[3]))
                Rf_error("Failed to store palette");
        }
        state->info_raw.colortype = state->info_png.color.colortype = LCT_PALETTE;
        state->info_raw.bitdepth = state->info_png.color.bitdepth = bitdepth;
        state->encoder.auto_convert = 0;
        
        // Pack the 0-based indices in row-major order, with no padding between rows (as LodePNG expects)
        png_size = (n_pixels * bitdepth + 7) / 8;
        data = (unsigned char *) R_alloc(png_size, 1);
        memset(data, 0, png_size);
        const double *real_ptr = (image_type == REALSXP ? REAL(image_) : NULL);
        const int *int_ptr = (image_type == INTSXP ? INTEGER(image_) : NULL);
        R_xlen_t index = 0;
        for (unsigned j=0; j<width; j++)
        {
            for (unsigned i=0; i<height; i++)
            {
                const double value = get_value(real_ptr, int_ptr, index++);
                if (ISNAN(value) || value < 1.0 || value > (double) palette_size || value != floor(value))
                    Rf_error("Indexed image values must be whole numbers between 1 and the palette size (%d)", (int) palette_size);
                const unsigned palette_index = (unsigned) value - 1;
                const size_t pixel = (size_t) i * width + j;
                if (bitdepth == 8)
                    data[pixel] = (unsigned char) palette_index;
                else
                {
                    const size_t bit = pixel * bitdepth;
                    data[bit >> 3] |= (unsigned char) (palette_index << (8 - bitdepth - (bit & 7)));
                }
            }
        }
    }
    else
    {
        const double *real_ptr = (image_type == REALSXP ? REAL(image_) : NULL);
        const int *int_ptr = (image_type == INTSXP ? INTEGER(image_) : (image_type == LGLSXP ? LOGICAL(image_) : NULL));
        
        // The last channel of grey + alpha or RGBA images is the alpha channel, which may have its own range. Since
        // channels are the last dimension, the colour channels form a contiguous block at the start of the data
        const Rboolean has_alpha = (channels == 2 || channels == 4);
        const R_xlen_t colour_length = (R_xlen_t) width * height * (has_alpha ? channels - 1 : channels);
        double min = R_PosInf, max = R_NegInf, alpha_min, alpha_max;
        
        // Check for a range attribute, or use a default (0 to 1 for logical data, or calculated from the colour channels)
        if (get_range_attrib(metadata, "range", &min, &max))
            ;
        else if (image_type == LGLSXP)
        {
            min = 0.0;
            max = 1.0;
        }
        else
        {
            // Missing and infinite values are excluded from the range calculation
            for (R_xlen_t l=0; l<colour_length; l++)
            {
                const double value = get_value(real_ptr, int_ptr, l);
                if (R_FINITE(value))
                {
                    if (value < min)
                        min = value;
                    if (value > max)
                        max = value;
                }
            }
            
            // No finite values at all
            if (min > max)
                min = max = 0.0;
        }
        
        if (min == max)
            Rf_warning("Image is totally flat");
        
        // The alpha range defaults to the colour range
        if (!has_alpha || !get_range_attrib(metadata, "alpharange", &alpha_min, &alpha_max))
        {
            alpha_min = min;
            alpha_max = max;
        }
        
        const double range_width = max - min, alpha_range_width = alpha_max - alpha_min;
        const unsigned max_value = (1u << bitdepth) - 1;
        
        // Pixels with a missing value in any channel are written as fully transparent (with all channels zero, so
        // that LodePNG can represent them compactly). The mask is indexed in R's (column-major) pixel order
        unsigned char *missing = NULL;
        const R_xlen_t total_length = (R_xlen_t) n_pixels * channels;
        for (R_xlen_t l=0; l<total_length; l++)
        {
            if (ISNAN(get_value(real_ptr, int_ptr, l)))
            {
                if (missing == NULL)
                {
                    missing = (unsigned char *) R_alloc(n_pixels, 1);
                    memset(missing, 0, n_pixels);
                }
                missing[l % (R_xlen_t) n_pixels] = 1;
            }
        }
        
        // Add an alpha channel if needed for transparency
        const Rboolean add_alpha = (missing != NULL && !has_alpha);
        const unsigned out_channels = channels + (add_alpha ? 1 : 0);
        png_size = n_pixels * out_channels * sample_bytes;
        data = (unsigned char *) R_alloc(png_size, 1);
        
        // Convert to final form, quantising as necessary. LodePNG expects row-major order with interleaved channels,
        // and big-endian 16-bit samples; we loop in R's order, so that the source data is read contiguously
        const size_t pixel_stride = (size_t) out_channels * sample_bytes;
        const size_t row_stride = (size_t) width * pixel_stride;
        R_xlen_t index = 0;
        for (unsigned k=0; k<out_channels; k++)
        {
            const Rboolean is_added_alpha = (add_alpha && k == out_channels - 1);
            const Rboolean is_alpha = (has_alpha && k == channels - 1);
            const double channel_min = (is_alpha ? alpha_min : min);
            const double channel_width = (is_alpha ? alpha_range_width : range_width);
            for (unsigned j=0; j<width; j++)
            {
                unsigned char *data_ptr = data + (size_t) j * pixel_stride + k * sample_bytes;
                const size_t column_offset = (size_t) j * height;
                for (unsigned i=0; i<height; i++, data_ptr += row_stride)
                {
                    unsigned value;
                    if (missing != NULL && missing[column_offset + i])
                    {
                        value = 0;
                        if (!is_added_alpha)
                            index++;
                    }
                    else if (is_added_alpha)
                        value = max_value;
                    else
                        value = quantise(get_value(real_ptr, int_ptr, index++), channel_min, channel_width, max_value);
                    
                    if (bitdepth == 8)
                        *data_ptr = (unsigned char) value;
                    else
                    {
                        data_ptr[0] = (unsigned char) (value >> 8);
                        data_ptr[1] = (unsigned char) (value & 0xff);
                    }
                }
            }
        }
        channels = out_channels;
    }
    
    // Set the final data representation (already done for indexed images)
    if (!is_indexed)
    {
        switch (channels)
        {
            case 1: state->info_raw.colortype = LCT_GREY;        break;
            case 2: state->info_raw.colortype = LCT_GREY_ALPHA;  break;
            case 3: state->info_raw.colortype = LCT_RGB;         break;
            case 4: state->info_raw.colortype = LCT_RGBA;        break;
        }
        state->info_raw.bitdepth = bitdepth;
    }
    
    // Check for a background attribute, which must be of the form "#RRGGBB", and attach it to the state if present
    SEXP background = get_metadata(metadata, "background");
    if (!Rf_isNull(background))
    {
        const char *background_string = NULL;
        if (Rf_isString(background) && Rf_length(background) == 1 && STRING_ELT(background,0) != NA_STRING)
            background_string = CHAR(STRING_ELT(background,0));
        if (background_string == NULL || strlen(background_string) != 7 || background_string[0] != '#' || strspn(background_string+1, "0123456789abcdefABCDEF") != 6)
            Rf_error("Background colour must be a string of the form \"#RRGGBB\"");
        const unsigned long background_value = strtoul(background_string+1, NULL, 16);
        state->info_png.background_defined = 1;
        state->info_png.background_r = (unsigned) ((background_value & 0xff0000) >> 16);
        state->info_png.background_g = (unsigned) ((background_value & 0x00ff00) >> 8);
        state->info_png.background_b = (unsigned) (background_value & 0x0000ff);
        
        // For indexed images, the background must be stored as a palette index, so we look for a matching colour
        if (is_indexed)
        {
            const unsigned char *palette_ptr = state->info_png.color.palette;
            size_t l;
            for (l=0; l<palette_size; l++)
            {
                if (palette_ptr[4*l] == state->info_png.background_r && palette_ptr[4*l+1] == state->info_png.background_g && palette_ptr[4*l+2] == state->info_png.background_b)
                    break;
            }
            if (l < palette_size)
                state->info_png.background_r = state->info_png.background_g = state->info_png.background_b = (unsigned) l;
            else
            {
                state->info_png.background_defined = 0;
                Rf_warning("Background colour %s is not in the palette, so it will not be stored", background_string);
            }
        }
    }
    
    // Check for significant bits: one value, or one per channel (or per palette component for indexed images). A
    // single value applies to every channel
    SEXP sbit_ = get_metadata(metadata, "sigbits");
    if (!Rf_isNull(sbit_))
    {
        const unsigned max_bits = (is_indexed ? 8 : bitdepth);
        const R_xlen_t n_expected = (is_indexed ? 3 : (R_xlen_t) input_channels);
        const R_xlen_t n_sbit = Rf_xlength(sbit_);
        if (!(TYPEOF(sbit_) == INTSXP || TYPEOF(sbit_) == REALSXP) || Rf_isFactor(sbit_) || (n_sbit != 1 && n_sbit != n_expected))
            Rf_error("Significant bits must be given as a single number, or one per channel (three for indexed images)");
        unsigned values[4];
        for (R_xlen_t i=0; i<n_expected; i++)
        {
            const double value = (TYPEOF(sbit_) == INTSXP ? (INTEGER(sbit_)[n_sbit == 1 ? 0 : i] == NA_INTEGER ? NA_REAL : (double) INTEGER(sbit_)[n_sbit == 1 ? 0 : i]) : REAL(sbit_)[n_sbit == 1 ? 0 : i]);
            if (!R_FINITE(value) || value != floor(value) || value < 1.0 || value > (double) max_bits)
                Rf_error("Significant bits must be whole numbers between 1 and %u", max_bits);
            values[i] = (unsigned) value;
        }
        
        state->info_png.sbit_defined = 1;
        if (is_indexed)
        {
            state->info_png.sbit_r = values[0];
            state->info_png.sbit_g = values[1];
            state->info_png.sbit_b = values[2];
        }
        else
        {
            // An alpha channel added for missing values uses the full bit depth
            if (channels > input_channels)
                values[input_channels] = bitdepth;
            const Rboolean grey = (channels <= 2);
            state->info_png.sbit_r = values[0];
            state->info_png.sbit_g = (grey ? values[0] : values[1]);
            state->info_png.sbit_b = (grey ? values[0] : values[2]);
            state->info_png.sbit_a = (channels == 2 ? values[1] : (channels == 4 ? values[3] : 0));
            
            // The sBIT chunk depends on the file's colour type, and LodePNG only changes the colour type in limited
            // cases when it's present, so the image's own type must be set. A greyscale image with a non-grey
            // background must be stored as RGB
            const Rboolean grey_background = (state->info_png.background_r == state->info_png.background_g && state->info_png.background_r == state->info_png.background_b);
            if (grey && state->info_png.background_defined && !grey_background)
                state->info_png.color.colortype = (channels == 2 ? LCT_RGBA : LCT_RGB);
            else
                state->info_png.color.colortype = state->info_raw.colortype;
            state->info_png.color.bitdepth = bitdepth;
            
            // The background colour is expressed in the file's colour mode, so it must be rescaled for 16-bit images
            if (bitdepth == 16)
            {
                state->info_png.background_r *= 257;
                state->info_png.background_g *= 257;
                state->info_png.background_b *= 257;
            }
        }
    }
    
    // Check for a modification time, which writePng() standardises to a vector of UTC date and time components
    SEXP time_ = get_metadata(metadata, "time");
    if (!Rf_isNull(time_))
    {
        if (TYPEOF(time_) != INTSXP || Rf_xlength(time_) != 6)
            Rf_error("Modification time must be an integer vector of six date and time components");
        const int *time_ptr = INTEGER(time_);
        if (time_ptr[0] < 0 || time_ptr[0] > 65535 || time_ptr[1] < 1 || time_ptr[1] > 12 || time_ptr[2] < 1 || time_ptr[2] > 31 || time_ptr[3] < 0 || time_ptr[3] > 23 || time_ptr[4] < 0 || time_ptr[4] > 59 || time_ptr[5] < 0 || time_ptr[5] > 60)
            Rf_error("Modification time is invalid or out of range");
        state->info_png.time_defined = 1;
        state->info_png.time.year = (unsigned) time_ptr[0];
        state->info_png.time.month = (unsigned) time_ptr[1];
        state->info_png.time.day = (unsigned) time_ptr[2];
        state->info_png.time.hour = (unsigned) time_ptr[3];
        state->info_png.time.minute = (unsigned) time_ptr[4];
        state->info_png.time.second = (unsigned) time_ptr[5];
    }
    
    // Check for a DPI or aspect ratio attribute (in that order of preference)
    double phys_values[2];
    if (get_positive_attrib(metadata, "dpi", phys_values, 2))
    {
        // Real units: convert DPI to pixels per metre
        state->info_png.phys_defined = 1;
        state->info_png.phys_unit = 1;
        state->info_png.phys_x = to_phys_value(phys_values[0] * INCHES_PER_METRE, "dpi");
        state->info_png.phys_y = to_phys_value(phys_values[1] * INCHES_PER_METRE, "dpi");
    }
    else if (get_positive_attrib(metadata, "asp", phys_values, 1))
    {
        // Aspect ratio only: scale so that the larger value is 10^6, for precision
        const double scale = 1e6 / (phys_values[0] > 1.0 ? phys_values[0] : 1.0);
        state->info_png.phys_defined = 1;
        state->info_png.phys_unit = 0;
        state->info_png.phys_x = to_phys_value(scale, "asp");
        state->info_png.phys_y = to_phys_value(phys_values[0] * scale, "asp");
    }
    
    // Check for a text attribute. writePng() standardises this to a character vector of UTF-8 strings, named with
    // Latin-1 keywords. Pure ASCII strings are stored in tEXt/zTXt chunks, and anything else in iTXt chunks, which
    // are explicitly UTF-8. Keyword lengths are checked by LodePNG during encoding
    SEXP text_vals = get_metadata(metadata, "text");
    if (Rf_isString(text_vals))
    {
        const R_xlen_t text_length = Rf_xlength(text_vals);
        SEXP text_keys = Rf_getAttrib(text_vals, R_NamesSymbol);
        const Rboolean have_keys = Rf_isString(text_keys);
        for (R_xlen_t i=0; i<text_length; i++)
        {
            const SEXP key_elt = have_keys ? STRING_ELT(text_keys,i) : NA_STRING;
            const char *key = (key_elt == NA_STRING || CHAR(key_elt)[0] == '\0') ? "Comment" : CHAR(key_elt);
            const SEXP string = STRING_ELT(text_vals, i);
            if (string == NA_STRING)
                continue;
            
            if (is_ascii(CHAR(string)))
                error = lodepng_add_text(&state->info_png, key, CHAR(string));
            else
                error = lodepng_add_itext(&state->info_png, key, "", "", CHAR(string));
            
            if (error)
                Rf_error("Failed to store text chunk: %s", lodepng_error_text(error));
        }
    }
    
    state->info_png.interlace_method = args->interlace;
    
    set_compression_level(&state->encoder.zlibsettings, args->compression_level);
    
    // Filter strategy. LodePNG never filters palette images or those with less than 8 bits per sample, as the PNG
    // specification recommends; in testing, overriding this made files larger
    switch (args->filter)
    {
        case 0: state->encoder.filter_strategy = LFS_MINSUM;        break;
        case 1: state->encoder.filter_strategy = LFS_ENTROPY;       break;
        case 2: state->encoder.filter_strategy = LFS_BRUTE_FORCE;   break;
        case 3: state->encoder.filter_strategy = LFS_ZERO;          break;
        default: Rf_error("Invalid filter strategy");
    }
    state->encoder.text_compression = (args->compress_text ? 1 : 0);
    
    // Encode the data in memory
    error = lodepng_encode(&args->resources.png, &png_size, data, width, height, state);
    if (error)
        Rf_error("Failed to encode image: %s", lodepng_error_text(error));
    
    // Return the encoded data as a raw vector if no file name was given, or otherwise save to file
    if (filename == NULL)
    {
        SEXP result = PROTECT(Rf_allocVector(RAWSXP, (R_xlen_t) png_size));
        memcpy(RAW(result), args->resources.png, png_size);
        UNPROTECT(1);
        return result;
    }
    
    error = lodepng_save_file(args->resources.png, png_size, filename);
    if (error)
        Rf_error("Failed to write \"%s\": %s", filename, lodepng_error_text(error));
    
    return R_NilValue;
}

SEXP write_png (SEXP image_, SEXP metadata_, SEXP file_, SEXP compression_level_, SEXP interlace_, SEXP filter_, SEXP compress_text_)
{
    // All the work is done by write_png_body(), with C heap memory freed afterwards whether or not an error occurs
    write_args args;
    args.image = image_;
    args.metadata = metadata_;
    args.file = file_;
    args.compression_level = Rf_asInteger(compression_level_);
    args.interlace = (Rf_asLogical(interlace_) == TRUE);
    args.filter = Rf_asInteger(filter_);
    args.compress_text = (Rf_asLogical(compress_text_) == TRUE);
    init_resources(&args.resources);
    return R_ExecWithCleanup(write_png_body, &args, cleanup_resources, &args.resources);
}

// Encode a raw vector as a base64 string, with an optional prefix (as for a data URI)
SEXP base64_encode (SEXP data_, SEXP prefix_)
{
    static const char alphabet[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    
    if (TYPEOF(data_) != RAWSXP)
        Rf_error("Data to encode must be a raw vector");
    if (!Rf_isString(prefix_) || Rf_length(prefix_) != 1 || STRING_ELT(prefix_,0) == NA_STRING)
        Rf_error("Prefix must be a single, non-missing string");
    
    const unsigned char *data = RAW(data_);
    const size_t length = (size_t) XLENGTH(data_);
    const char *prefix = CHAR(STRING_ELT(prefix_,0));
    const size_t prefix_length = strlen(prefix);
    
    // R strings are limited to 2^31-1 bytes
    const double total_length = (double) prefix_length + 4.0 * ceil((double) length / 3.0);
    if (total_length > 2147483647.0)
        Rf_error("Data is too large to encode as a single string");
    
    // R_alloc() returns NULL for zero-length requests, which can't be passed to memcpy()
    if (total_length == 0.0)
        return Rf_mkString("");
    
    char *result = R_alloc((size_t) total_length, 1);
    if (prefix_length > 0)
        memcpy(result, prefix, prefix_length);
    char *ptr = result + prefix_length;
    
    // Encode each complete group of three bytes as four characters
    size_t i = 0;
    for (; i + 2 < length; i += 3)
    {
        const unsigned long group = ((unsigned long) data[i] << 16) | ((unsigned long) data[i+1] << 8) | data[i+2];
        *ptr++ = alphabet[(group >> 18) & 0x3F];
        *ptr++ = alphabet[(group >> 12) & 0x3F];
        *ptr++ = alphabet[(group >> 6) & 0x3F];
        *ptr++ = alphabet[group & 0x3F];
    }
    
    // Encode any remaining one or two bytes, with padding
    if (i < length)
    {
        const unsigned long group = ((unsigned long) data[i] << 16) | (i + 1 < length ? (unsigned long) data[i+1] << 8 : 0);
        *ptr++ = alphabet[(group >> 18) & 0x3F];
        *ptr++ = alphabet[(group >> 12) & 0x3F];
        *ptr++ = (i + 1 < length ? alphabet[(group >> 6) & 0x3F] : '=');
        *ptr++ = '=';
    }
    
    return Rf_ScalarString(Rf_mkCharLenCE(result, (int) total_length, CE_UTF8));
}

static R_CallMethodDef callMethods[] = {
    { "read_png",       (DL_FUNC) &read_png,        5 },
    { "write_png",      (DL_FUNC) &write_png,       7 },
    { "base64_encode",  (DL_FUNC) &base64_encode,   2 },
    { NULL, NULL, 0 }
};

void R_init_loder (DllInfo *info)
{
   R_registerRoutines(info, NULL, callMethods, NULL, NULL);
   R_useDynamicSymbols(info, FALSE);
   R_forceSymbols(info, TRUE);
}
