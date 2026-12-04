#define R_NO_REMAP

#include <string.h>

#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "lodepng.h"

// Conversion factor for DPI to pixels per metre
#define INCHES_PER_METRE (1.0 / 0.0254)

// Predefined compression levels
// Elements are block type, use LZ77, window size, minimum LZ77 length, threshold length to stop searching, use lazy matching
// Last three elements are for custom hooks and are not used here
const LodePNGCompressSettings level0 = { 0, 0,  2048, 3,  16, 0, 0, 0, 0 };  // No compression
const LodePNGCompressSettings level1 = { 1, 1,   256, 3,  32, 1, 0, 0, 0 };  // Fixed Huffman tree, small window
const LodePNGCompressSettings level2 = { 1, 1,  1024, 3,  64, 1, 0, 0, 0 };  // Fixed Huffman tree, medium window
const LodePNGCompressSettings level3 = { 2, 1,  1024, 3,  64, 1, 0, 0, 0 };  // Dynamic tree, medium window
const LodePNGCompressSettings level4 = { 2, 1,  2048, 3, 128, 1, 0, 0, 0 };  // LodePNG defaults
const LodePNGCompressSettings level5 = { 2, 1,  8192, 3, 128, 1, 0, 0, 0 };  // Dynamic tree, large window
const LodePNGCompressSettings level6 = { 2, 1, 32768, 3, 258, 1, 0, 0, 0 };  // Maximum compression

// Rescale a colour component at the specified bit depth to 8 bits, using the same arithmetic as LodePNG
static unsigned rescale_to_8bit (unsigned value, const unsigned bitdepth)
{
    const unsigned max_value = (1u << bitdepth) - 1u;
    if (value > max_value)
        value = max_value;
    return (value * (65535u / max_value)) >> 8;
}

// Convert a background colour, stored as in the bKGD chunk, to an 8-bit RGB hex string
// Returns FALSE if the colour can't be converted (e.g. a palette index out of range)
static Rboolean background_to_hex (char *buffer, const size_t length, const LodePNGInfo *info)
{
    const LodePNGColorMode *mode = &info->color;
    unsigned r, g, b;
    
    switch (mode->colortype)
    {
        case LCT_PALETTE:
        if (mode->palette == NULL || info->background_r >= mode->palettesize)
            return FALSE;
        r = mode->palette[4 * info->background_r];
        g = mode->palette[4 * info->background_r + 1];
        b = mode->palette[4 * info->background_r + 2];
        break;
        
        case LCT_GREY:
        case LCT_GREY_ALPHA:
        r = g = b = rescale_to_8bit(info->background_r, mode->bitdepth);
        break;
        
        case LCT_RGB:
        case LCT_RGBA:
        r = rescale_to_8bit(info->background_r, mode->bitdepth);
        g = rescale_to_8bit(info->background_g, mode->bitdepth);
        b = rescale_to_8bit(info->background_b, mode->bitdepth);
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

// Quantise a value to 8 bits given the window minimum and width. Missing values map to zero, and a zero-width window
// becomes a threshold at the minimum
static unsigned char quantise (const double value, const double min, const double range_width)
{
    if (ISNAN(value))
        return 0;
    else if (range_width <= 0.0)
        return (value > min ? 255 : 0);
    
    const double scaled = round((value - min) / range_width * 255.0);
    if (scaled < 0.0)
        return 0;
    else if (scaled > 255.0)
        return 255;
    else
        return (unsigned char) scaled;
}

// Retrieve a numeric attribute of length 1 or max_length, whose values must be finite and positive, into the values
// array, recycling a single value if necessary. Returns FALSE if the attribute is not set
static Rboolean get_positive_attrib (SEXP object, const char *name, double *values, const R_xlen_t max_length)
{
    SEXP attrib = Rf_getAttrib(object, Rf_install(name));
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

// Round a value for storage in a pHYs chunk field, which the PNG specification limits to 2^31-1
static unsigned to_phys_value (const double value, const char *name)
{
    const double rounded = round(value);
    if (rounded < 1.0 || rounded > 2147483647.0)
        Rf_error("The \"%s\" attribute is outside the range that can be stored", name);
    return (unsigned) rounded;
}

SEXP read_png (SEXP file_, SEXP require_data_)
{
    const Rboolean require_data = (Rf_asLogical(require_data_) == TRUE);
    unsigned error;
    unsigned width, height, channels = 0;
    unsigned char *png = NULL, *data = NULL;
    size_t png_size;
    LodePNGState state;
    
    // Initialise the state object
    lodepng_state_init(&state);
    
    // Read the file into memory
    const char *filename = CHAR(STRING_ELT(file_, 0));
    error = lodepng_load_file(&png, &png_size, filename);
    if (error)
    {
        free(png);
        Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
    }
    
    // Read basic metadata from the image blob
    error = lodepng_inspect(&width, &height, &state, png, png_size);
    if (error)
    {
        free(png);
        Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
    }
    
    // Figure out the number of channels
    switch (state.info_png.color.colortype)
    {
        case LCT_GREY:
        channels = 1;
        break;
        
        case LCT_GREY_ALPHA:
        channels = 2;
        break;
        
        case LCT_RGB:
        channels = 3;
        break;
        
        case LCT_PALETTE:
        case LCT_RGBA:
        channels = 4;
        break;
        
        default:
        Rf_error("Unexpected colour type");
    }
    
    // Allocate memory for the final image
    R_len_t length;
    SEXP image, dim, class, asp, dpi, pixdim, text_keys, text_vals;
    char background[8] = "";
    length = (R_len_t) width * height * channels;
    
    // Set the required colour type and bit depth, and decode the blob
    state.info_raw.colortype = (state.info_png.color.colortype == LCT_PALETTE ? LCT_RGBA : state.info_png.color.colortype);
    state.info_raw.bitdepth = 8;
    error = lodepng_decode(&data, &width, &height, &state, png, png_size);
    free(png);
    if (error)
    {
        free(data);
        Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
    }
    
    if (require_data)
    {
        // LodePNG returns pixel data with dimensions reversed relative to R, so we need to correct it back
        PROTECT(image = Rf_allocVector(INTSXP,length));
        int *image_ptr = INTEGER(image);
        size_t image_strides[2] = { (size_t) height, (size_t) height * width };
        size_t data_strides[2] = { (size_t) channels, (size_t) channels * width };
        size_t image_offset, data_offset;
        for (unsigned i=0; i<height; i++)
        {
            data_offset = i * data_strides[1];
            for (unsigned j=0; j<width; j++)
            {
                image_offset = j * image_strides[0];
                for (unsigned k=0; k<channels; k++)
                    image_ptr[i+image_offset+k*image_strides[1]] = (int) data[k+data_offset];
                data_offset += data_strides[0];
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
        
        // Set the theoretical range of the data
        SEXP range;
        PROTECT(range = Rf_allocVector(INTSXP,2));
        INTEGER(range)[0] = 0;
        INTEGER(range)[1] = 255;
        Rf_setAttrib(image, Rf_install("range"), range);
        
        UNPROTECT(3);
    }
    else
    {
        // We don't need the data, so just return the input vector with attributes
        PROTECT(image = Rf_duplicate(file_));
        
        // Set the object class and other basic attributes
        Rf_setAttrib(image, R_ClassSymbol, PROTECT(Rf_mkString("lodermeta")));
        Rf_setAttrib(image, Rf_install("width"), PROTECT(Rf_ScalarInteger(width)));
        Rf_setAttrib(image, Rf_install("height"), PROTECT(Rf_ScalarInteger(height)));
        Rf_setAttrib(image, Rf_install("channels"), PROTECT(Rf_ScalarInteger(channels)));
        Rf_setAttrib(image, Rf_install("bitdepth"), PROTECT(Rf_ScalarInteger(state.info_png.color.bitdepth)));
        Rf_setAttrib(image, Rf_install("filesize"), PROTECT(Rf_ScalarReal((double) png_size)));
        Rf_setAttrib(image, Rf_install("interlaced"), PROTECT(Rf_ScalarLogical(state.info_png.interlace_method)));
        
        // If a palette is used, capture the number of colours
        if (state.info_png.color.colortype == LCT_PALETTE)
        {
            Rf_setAttrib(image, Rf_install("palette"), PROTECT(Rf_ScalarInteger((int) state.info_png.color.palettesize)));
            UNPROTECT(1);
        }
        
        UNPROTECT(7);
    }
    
    // If a background colour is defined in the file, convert it to a hex code and store it
    if (state.info_png.background_defined && background_to_hex(background, sizeof(background), &state.info_png))
    {
        Rf_setAttrib(image, Rf_install("background"), PROTECT(Rf_mkString(background)));
        UNPROTECT(1);
    }

    // Set the aspect ratio or DPI/pixel size if available (zero values are invalid, and ignored)
    if (state.info_png.phys_defined && state.info_png.phys_x > 0 && state.info_png.phys_y > 0)
    {
        if (state.info_png.phys_unit == 0)
        {
            PROTECT(asp = Rf_allocVector(REALSXP,1));
            *REAL(asp) = (double) state.info_png.phys_y / (double) state.info_png.phys_x;
            Rf_setAttrib(image, Rf_install("asp"), asp);
            UNPROTECT(1);
        }
        else
        {
            PROTECT(dpi = Rf_allocVector(REALSXP,2));
            PROTECT(pixdim = Rf_allocVector(REALSXP,2));
            REAL(dpi)[0] = (double) state.info_png.phys_x / INCHES_PER_METRE;
            REAL(dpi)[1] = (double) state.info_png.phys_y / INCHES_PER_METRE;
            REAL(pixdim)[0] = 1000.0 / (double) state.info_png.phys_x;
            REAL(pixdim)[1] = 1000.0 / (double) state.info_png.phys_y;
            Rf_setAttrib(image, Rf_install("dpi"), dpi);
            Rf_setAttrib(image, Rf_install("pixdim"), pixdim);
            Rf_setAttrib(image, Rf_install("pixunits"), PROTECT(Rf_mkString("mm")));
            UNPROTECT(3);
        }
    }
    
    // Convert text chunks. Per the PNG specification, all keywords and tEXt/zTXt strings are Latin-1, while iTXt
    // strings are UTF-8. Keywords are used as names; the translated keywords and language tags of iTXt chunks are not
    // currently returned
    const size_t n_itext = state.info_png.itext_num, n_text = state.info_png.text_num;
    if (n_itext + n_text > 0)
    {
        PROTECT(text_keys = Rf_allocVector(STRSXP, (R_xlen_t) (n_itext + n_text)));
        PROTECT(text_vals = Rf_allocVector(STRSXP, (R_xlen_t) (n_itext + n_text)));
        
        for (size_t i=0; i<n_itext; i++)
        {
            SET_STRING_ELT(text_keys, i, Rf_mkCharCE(state.info_png.itext_keys[i], CE_LATIN1));
            SET_STRING_ELT(text_vals, i, Rf_mkCharCE(state.info_png.itext_strings[i], CE_UTF8));
        }
        for (size_t i=0; i<n_text; i++)
        {
            SET_STRING_ELT(text_keys, n_itext+i, Rf_mkCharCE(state.info_png.text_keys[i], CE_LATIN1));
            SET_STRING_ELT(text_vals, n_itext+i, Rf_mkCharCE(state.info_png.text_strings[i], CE_LATIN1));
        }
        
        Rf_setAttrib(text_vals, R_NamesSymbol, text_keys);
        Rf_setAttrib(image, Rf_install("text"), text_vals);
        UNPROTECT(2);
    }
    
    // Tidy up
    lodepng_state_cleanup(&state);
    free(data);
    
    UNPROTECT(1);
    return image;
}

SEXP write_png (SEXP image_, SEXP file_, SEXP compression_level_, SEXP interlace_)
{
    const int compression_level = Rf_asInteger(compression_level_);
    const Rboolean interlace = (Rf_asLogical(interlace_) == TRUE);
    unsigned width, height, channels;
    
    // Read the image dimensions from the source object
    SEXP dim = Rf_getAttrib(image_, R_DimSymbol);
    if (Rf_isNull(dim))
        Rf_error("Image does not have a \"dim\" attribute");
    const int n_dims = Rf_length(dim);
    if (n_dims < 2 || n_dims > 3)
        Rf_error("Image must have two or three dimensions");
    const int *dim_ptr = INTEGER(dim);
    if (dim_ptr[0] < 1 || dim_ptr[1] < 1)
        Rf_error("Image must have nonzero width and height");
    if (n_dims == 3 && (dim_ptr[2] < 1 || dim_ptr[2] > 4))
        Rf_error("Image must have between 1 and 4 channels");
    height = (unsigned) dim_ptr[0];
    width = (unsigned) dim_ptr[1];
    channels = (n_dims == 3 ? (unsigned) dim_ptr[2] : 1u);
    
    // Check that the image data is numeric, then coerce it to double
    const int image_type = TYPEOF(image_);
    SEXP image;
    double *image_ptr;
    if (image_type != INTSXP && image_type != LGLSXP && image_type != REALSXP)
        Rf_error("Image data must be numeric or logical");
    PROTECT(image = Rf_coerceVector(image_, REALSXP));
    image_ptr = REAL(image);
    
    double min = R_PosInf, max = R_NegInf;
    R_len_t length = (R_len_t) width * height * channels;
    
    // Check for a range attribute, or calculate from data
    SEXP range = Rf_getAttrib(image_, Rf_install("range"));
    if (!Rf_isNull(range) && Rf_length(range) == 2)
    {
        SEXP dbl_range;
        PROTECT(dbl_range = Rf_coerceVector(range, REALSXP));
        double *range_ptr = REAL(dbl_range);
        min = (range_ptr[0] < range_ptr[1] ? range_ptr[0] : range_ptr[1]);
        max = (range_ptr[0] > range_ptr[1] ? range_ptr[0] : range_ptr[1]);
        UNPROTECT(1);
        if (!R_FINITE(min) || !R_FINITE(max))
            Rf_error("Image range must be finite");
    }
    else if (image_type == LGLSXP)
    {
        min = 0.0;
        max = 255.0;
    }
    else
    {
        // Missing and infinite values are excluded from the range calculation
        for (R_len_t l=0; l<length; l++)
        {
            const double value = image_ptr[l];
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
    
    const double range_width = max - min;
    unsigned error;
    unsigned char *png = NULL, *data;
    size_t png_size = (size_t) height * width * channels;
    LodePNGState state;
    
    // Convert to final unsigned char form, quantising as necessary
    data = (unsigned char *) R_alloc(png_size, 1);
    unsigned char *data_ptr = data;
    size_t image_stride = (size_t) height * width;
    size_t data_offset;
    for (unsigned i=0; i<height; i++)
    {
        for (unsigned j=0; j<width; j++)
        {
            data_offset = j * height;
            for (unsigned k=0; k<channels; k++)
                *data_ptr++ = quantise(image_ptr[i+data_offset+k*image_stride], min, range_width);
        }
    }
    
    // Check for a background attribute, which must be of the form "#RRGGBB"
    // This is done before initialising the state object so that an error doesn't leak memory
    Rboolean background_defined = FALSE;
    unsigned long background_value = 0;
    SEXP background = Rf_getAttrib(image_, Rf_install("background"));
    if (!Rf_isNull(background))
    {
        const char *background_string = NULL;
        if (Rf_isString(background) && Rf_length(background) == 1 && STRING_ELT(background,0) != NA_STRING)
            background_string = CHAR(STRING_ELT(background,0));
        if (background_string == NULL || strlen(background_string) != 7 || background_string[0] != '#' || strspn(background_string+1, "0123456789abcdefABCDEF") != 6)
            Rf_error("Background colour must be a string of the form \"#RRGGBB\"");
        background_value = strtoul(background_string+1, NULL, 16);
        background_defined = TRUE;
    }
    
    // Initialise the state object
    lodepng_state_init(&state);
    
    // Set the final data representation
    switch (channels)
    {
        case 1: state.info_raw.colortype = LCT_GREY;        break;
        case 2: state.info_raw.colortype = LCT_GREY_ALPHA;  break;
        case 3: state.info_raw.colortype = LCT_RGB;         break;
        case 4: state.info_raw.colortype = LCT_RGBA;        break;
    }
    
    // Attach the background colour, if any, to the state
    if (background_defined)
    {
        state.info_png.background_defined = 1;
        state.info_png.background_r = (unsigned) ((background_value & 0xff0000) >> 16);
        state.info_png.background_g = (unsigned) ((background_value & 0x00ff00) >> 8);
        state.info_png.background_b = (unsigned) (background_value & 0x0000ff);
    }
    
    // Check for a DPI or aspect ratio attribute (in that order of preference)
    double phys_values[2];
    if (get_positive_attrib(image_, "dpi", phys_values, 2))
    {
        // Real units: convert DPI to pixels per metre
        state.info_png.phys_defined = 1;
        state.info_png.phys_unit = 1;
        state.info_png.phys_x = to_phys_value(phys_values[0] * INCHES_PER_METRE, "dpi");
        state.info_png.phys_y = to_phys_value(phys_values[1] * INCHES_PER_METRE, "dpi");
    }
    else if (get_positive_attrib(image_, "asp", phys_values, 1))
    {
        // Aspect ratio only: scale so that the larger value is 10^6, for precision
        const double scale = 1e6 / (phys_values[0] > 1.0 ? phys_values[0] : 1.0);
        state.info_png.phys_defined = 1;
        state.info_png.phys_unit = 0;
        state.info_png.phys_x = to_phys_value(scale, "asp");
        state.info_png.phys_y = to_phys_value(phys_values[0] * scale, "asp");
    }
    
    // Check for a text attribute. writePng() standardises this to a character vector of UTF-8 strings, named with
    // Latin-1 keywords. Pure ASCII strings are stored in tEXt/zTXt chunks, and anything else in iTXt chunks, which
    // are explicitly UTF-8. Keyword lengths are checked by LodePNG during encoding
    SEXP text_vals = Rf_getAttrib(image_, Rf_install("text"));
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
                error = lodepng_add_text(&state.info_png, key, CHAR(string));
            else
                error = lodepng_add_itext(&state.info_png, key, "", "", CHAR(string));
            
            if (error)
            {
                lodepng_state_cleanup(&state);
                Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
            }
        }
    }
    
    state.info_png.interlace_method = interlace;
    
    switch (compression_level)
    {
        case 0: state.encoder.zlibsettings = level0; break;
        case 1: state.encoder.zlibsettings = level1; break;
        case 2: state.encoder.zlibsettings = level2; break;
        case 3: state.encoder.zlibsettings = level3; break;
        case 4: state.encoder.zlibsettings = level4; break;
        case 5: state.encoder.zlibsettings = level5; break;
        case 6: state.encoder.zlibsettings = level6; break;
    }
    
    // Encode the data in memory
    const char *filename = CHAR(STRING_ELT(file_, 0));
    error = lodepng_encode(&png, &png_size, data, width, height, &state);
    lodepng_state_cleanup(&state);
    if (error)
    {
        free(png);
        Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
    }
    
    // Save to file
    error = lodepng_save_file(png, png_size, filename);
    free(png);
    if (error)
        Rf_error("LodePNG error: %s\n", lodepng_error_text(error));
    
    UNPROTECT(1);
    return R_NilValue;
}

static R_CallMethodDef callMethods[] = {
    { "read_png",   (DL_FUNC) &read_png,    2 },
    { "write_png",  (DL_FUNC) &write_png,   4 },
    { NULL, NULL, 0 }
};

void R_init_loder (DllInfo *info)
{
   R_registerRoutines(info, NULL, callMethods, NULL, NULL);
   R_useDynamicSymbols(info, FALSE);
   R_forceSymbols(info, TRUE);
}
