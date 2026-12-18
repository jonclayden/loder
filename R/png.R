#' Read metadata from a PNG file
#' 
#' Inspect a PNG file, returning parsed metadata relating to it.
#' 
#' The LodePNG library is used to parse the PNG file at the specified path, or
#' PNG data held in memory as a raw vector or available from a connection. The
#' result is a string like the input, but of class \code{"lodermeta"} and with
#' several attributes set describing the file's contents. (For raw vectors the
#' string is \code{NA}, and for connections it is the connection's
#' description.) There is a \code{print} method for these objects.
#' 
#' The \code{channels} attribute gives the number of channels that
#' \code{\link{readPng}} would return by default. For palette images this
#' depends on the colours in the palette (see \code{\link{readPng}}), and
#' greyscale or RGB images with a transparent colour key (whose colour is given
#' by the \code{colkey} attribute) count as having an alpha channel. Only
#' the file's metadata chunks are read, so this is much faster than
#' \code{\link{readPng}} for large images, but it follows that problems with
#' the pixel data will not be detected.
#' 
#' The \code{chunks} attribute lists the types of the chunks in the file, in
#' order, with consecutive repeats (as for image data, which is often split
#' between several \code{IDAT} chunks) shown once. See \code{\link{scanPng}}
#' for summarising many files at once.
#' 
#' The \code{sigbits} and \code{time} attributes are described under
#' \code{\link{readPng}}; for this function, significant bit counts are
#' relative to the file's own bit depth.
#' 
#' @param file A character string giving the file name to read from, a raw
#'   vector containing PNG data, or a \code{\link{connection}} to read PNG
#'   data from.
#' @param recover Logical value. If \code{TRUE}, problems that may indicate a
#'   damaged file but don't prevent the data being read, such as incorrect
#'   checksums, unknown critical chunks or a truncated end of file, are
#'   ignored. See \code{\link{readPng}}.
#' @param x An object of class \code{"lodermeta"}.
#' @param ... Additional arguments (which are ignored).
#' @return \code{inspectPng} returns a character vector of class
#'   \code{"lodermeta"}. The \code{print} method is called for its side-effect.
#' 
#' @examples
#' path <- system.file("extdata", "pngsuite", package="loder")
#' inspectPng(file.path(path, "basn6a08.png"))
#' 
#' # Metadata can also be read from PNG data in memory
#' inspectPng(writePng(array(1:256, c(16,16))))
#' 
#' @seealso \code{readPng} to read the pixel values.
#' 
#' @export
inspectPng <- function (file, recover = FALSE)
{
    recover <- isTRUE(as.logical(recover))
    if (inherits(file, "connection"))
    {
        # Get the description first, because closing a connection destroys it
        description <- summary(file)$description
        result <- .Call(C_read_png, .readConnection(file), 0L, 8L, FALSE, recover)
        result[] <- description
        return (result)
    }
    .Call(C_read_png, .checkFile(file), 0L, 8L, FALSE, recover)
}

#' @rdname inspectPng
#' @export
print.lodermeta <- function (x, ...)
{
    size <- function (n) switch(which(n>=c(2^30,2^20,2^10,0))[1], paste(round(n/(2^30),2),"GiB"), paste(round(n/(2^20),2),"MiB"), paste(round(n/(2^10),2),"kiB"), paste(n,"B"))
    
    palette <- attr(x, "palette")
    hasKey <- !is.null(attr(x, "colkey"))
    channelString <- switch(attr(x,"channels"), "grey", "grey + alpha", "RGB", "RGB + alpha")
    if (!is.null(palette))
        channelString <- paste0(channelString, " (palette of ", palette, " colours)")
    else if (hasKey)
        channelString <- paste0(channelString, " (as colour key)")
    
    # Palette images store one index per pixel, colour-keyed images have no stored alpha channel, and rows are padded
    # to a whole number of bytes
    fileChannels <- if (!is.null(palette)) 1L else attr(x,"channels") - hasKey
    totalBytes <- attr(x,"height") * ceiling(attr(x,"width") * fileChannels * attr(x,"bitdepth") / 8)
    depthString <- paste0(attr(x,"bitdepth"), "-bit ", if (is.null(palette)) "samples" else "palette indices")
    
    textLength <- length(attr(x, "text"))
    textNames <- names(attr(x, "text"))
    textString <- paste0("- ", textLength, ifelse(is.null(textNames) || all(textNames==""), " unnamed", " named"), " text chunk", ifelse(textLength==1,"","s"))
    
    # Dimensions are reported in the same order as the array, i.e. height x width
    lines <- c(if (is.na(x)) "PNG data in memory" else paste0("PNG file: ", as.character(x)),
               paste0("- ", attr(x,"height"), " x ", attr(x,"width"), " pixels, ", ifelse(attr(x,"interlaced"),"interlaced, ",""), channelString),
               paste0("- ", depthString, " (uncompressed data size ", size(totalBytes), "; file size is ", size(attr(x,"filesize")), ")"))
    
    if (!is.null(attr(x, "colkey")))
        lines <- c(lines, paste("- Transparent colour key is", attr(x,"colkey")))
    if (!is.null(attr(x, "background")))
        lines <- c(lines, paste("- Background colour is", attr(x,"background")))
    if (!is.null(attr(x, "pixdim")))
        lines <- c(lines, paste0("- Pixel dimensions are ", signif(attr(x,"pixdim")[2],3), " x ", signif(attr(x,"pixdim")[1],3), " mm (", round(attr(x,"dpi")[2],2), " x ", round(attr(x,"dpi")[1],2), " dpi)"))
    else if (!is.null(attr(x, "asp")))
        lines <- c(lines, paste("- Aspect ratio is", signif(attr(x,"asp"),3), ": 1"))
    if (!is.null(attr(x, "sigbits")))
        lines <- c(lines, paste("- Significant bits per channel:", paste(attr(x,"sigbits"), collapse=", ")))
    if (!is.null(attr(x, "time")))
        lines <- c(lines, paste("- Last modified", format(attr(x,"time"), "%Y-%m-%d %H:%M:%S %Z")))
    if (textLength > 0)
        lines <- c(lines, textString)
    
    cat(paste(lines, collapse="\n"))
    cat("\n")
    invisible(x)
}

#' Read a PNG file
#' 
#' Read an image from a PNG file and convert the pixel data into an R array.
#' 
#' The LodePNG library is used to read the PNG file at the specified path, or
#' PNG data held in memory as a raw vector or available from a connection.
#' LodePNG can handle a wide variety of subformats and bit depths, but the
#' output of this function is standardised to an integer-mode array with either
#' 8-bit range, i.e. between 0 and 255, or 16-bit range, between 0 and 65535,
#' depending on the \code{bitdepth} argument. The \code{range},
#' \code{bitdepth} and (for images with an alpha channel) \code{alpharange}
#' attributes are set to reflect this. Greyscale or RGB images with a
#' transparent colour key are given an alpha channel, so that transparency is
#' always represented explicitly.
#' 
#' Palette images are expanded to colour values, using as few channels as the
#' palette needs: one if all of its colours are opaque greys, three if they are
#' opaque but not all grey, and two or four if any are transparent.
#' 
#' The form of the result is determined by the \code{to} argument. For the
#' first three options it is the same for every file, while the last follows
#' the way the image is stored:
#' \describe{
#'   \item{\code{"array"}}{An integer-mode array of class \code{"loder"}, as
#'     described above.}
#'   \item{\code{"indexed"}}{An integer matrix of 1-based palette indices, of
#'     class \code{c("indexed","loder")}, with a \code{palette} attribute
#'     containing the colours. See \code{\link{indexPng}} for details. Palette
#'     images are read directly, preserving their palette and indices exactly;
#'     other images are read as arrays and converted with \code{indexPng}, which
#'     fails if they contain more than 256 distinct colours. The
#'     \code{bitdepth} argument is not used.}
#'   \item{\code{"native"}}{A \code{"nativeRaster"} object: an integer matrix
#'     with one element per pixel, with 8-bit RGBA values packed into each
#'     integer. This is R's own internal representation for bitmap images,
#'     which can be drawn efficiently with \code{\link{rasterImage}} or
#'     \code{\link[grid]{grid.raster}}, and is also returned by
#'     \code{\link{dev.capture}}. The \code{channels} attribute gives the
#'     number of channels that the image would have as an array. The
#'     \code{bitdepth} argument is not used.}
#'   \item{\code{"asis"}}{The form closest to the file's own: an indexed
#'     image for palette images, and otherwise an array, with 16-bit values
#'     for 16-bit images and 8-bit values for any others. Use
#'     \code{\link{isIndexed}} to check which was returned, or call it on the
#'     result of \code{\link{inspectPng}} beforehand. The \code{bitdepth}
#'     argument is not used.}
#' }
#' 
#' In all cases, attributes specifying the
#' background colour, spatial resolution and/or aspect ratio are attached to
#' the result if this information is stored with the image. Note that the
#' \code{dpi} and \code{pixdim} attributes give the resolution along the x
#' (width) axis first, which is the second dimension of the array.
#' 
#' If the file records the number of significant bits in the original data
#' (for example, 12-bit sensor data stored in 16-bit samples), the \code{sigbits}
#' attribute gives this as an integer vector with one value per channel of the
#' result, or one per palette component (red, green and blue) for indexed
#' images. Values are limited to the bit depth of the result. The data are
#' still scaled to the full range of that bit depth, so for example 12-bit
#' values stored at 16 bits can be recovered by dividing by 16 and rounding
#' down. If the file records the time it was last modified, the \code{time}
#' attribute gives this as a \code{\link{POSIXct}} value in UTC. (Unlike other
#' metadata, this isn't written back by \code{\link{writePng}} unless it is
#' passed explicitly.)
#' 
#' @param file A character string giving the file name to read from, a raw
#'   vector containing PNG data, or a \code{\link{connection}} to read PNG
#'   data from. Connections that are not already open are opened in binary
#'   mode, and closed again afterwards.
#' @param to The form of the result: \code{"array"} (the default),
#'   \code{"indexed"}, \code{"native"} or \code{"asis"}. See Details.
#' @param bitdepth The bit depth of the result: 8 or 16, or \code{NA} to use
#'   16 for 16-bit images and 8 otherwise. Images are scaled to the requested
#'   depth if necessary. Only used if \code{to} is \code{"array"}.
#' @param recover Logical value. If \code{TRUE}, try to read a damaged file by
#'   ignoring incorrect checksums, unknown critical chunks and problems at the
#'   end of the file, such as truncation. The result may then be incomplete or
#'   wrong, and other kinds of damage will still cause an error.
#' @param x An object of class \code{"loder"}.
#' @param ... Additional arguments (which are ignored).
#' @return \code{readPng} returns an integer-mode array of class
#'   \code{"loder"}, an indexed image of class \code{c("indexed","loder")}, or
#'   a \code{"nativeRaster"} object, according to \code{to}. The \code{print}
#'   method is called for its side-effect.
#' 
#' @examples
#' path <- system.file("extdata", "pngsuite", package="loder")
#' image <- readPng(file.path(path, "basn6a08.png"))
#' print(image)
#' attributes(image)
#' 
#' # PNG data in memory can also be read
#' data <- readBin(file.path(path, "basn6a08.png"), "raw", 1e4)
#' readPng(data)
#' 
#' # Read a 16-bit image at full precision, or as a native raster for drawing
#' image16 <- readPng(file.path(path, "basn6a16.png"), bitdepth=16)
#' range(image16)
#' raster <- readPng(file.path(path, "basn6a16.png"), to="native")
#' plot(0:1, 0:1, type="n")
#' rasterImage(raster, 0, 0, 1, 1)
#' 
#' # Read a palette image as indices
#' indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
#' print(indices)
#' attr(indices, "palette")
#' 
#' @seealso \code{inspectPng} to read only metadata from the file. In addition,
#'   the \code{readPNG} function in the venerable \code{png} package offers
#'   similar functionality to \code{readPng}, but relies on an external
#'   installation of libpng. By contrast, \code{loder} includes the LodePNG
#'   library.
#' 
#' @export
readPng <- function (file, to = c("array","indexed","native","asis"), bitdepth = 8L, recover = FALSE)
{
    to <- match.arg(to)
    if (!(is.numeric(bitdepth) || is.logical(bitdepth)) || length(bitdepth) != 1L || !(is.na(bitdepth) || bitdepth %in% c(8,16)))
        stop("Bit depth must be 8, 16 or NA")
    if (to == "asis")
        bitdepth <- NA
    else if (to != "array")
        bitdepth <- 8L
    if (inherits(file, "connection"))
        file <- .readConnection(file)
    
    # Palette images are read directly as indices (for "indexed" and "asis"); anything else that should be indexed is
    # converted afterwards, while "asis" leaves other images as arrays at their own bit depth
    result <- .Call(C_read_png, .checkFile(file), if (to == "native") 2L else 1L, if (is.na(bitdepth)) 0L else as.integer(bitdepth), to %in% c("indexed","asis"), isTRUE(as.logical(recover)))
    if (to == "indexed" && !isIndexed(result))
        result <- indexPng(result)
    return (result)
}

#' @rdname readPng
#' @export
print.loder <- function (x, ...)
{
    dim <- dim(x)
    if (isIndexed(x))
        type <- paste0("indexed (palette of ", length(attr(x,"palette")), " colours)")
    else
    {
        channels <- if (length(dim) > 2L) dim[3] else 1L
        type <- paste0(switch(channels, "grey", "grey + alpha", "RGB", "RGB + alpha"), if (isTRUE(attr(x,"bitdepth") == 16L)) ", 16-bit" else "")
    }
    cat(paste0("PNG image array: ", dim[1], " x ", dim[2], " pixels, ", type, "\n"))
    invisible(x)
}

#' Write a PNG file
#' 
#' Write a numeric or logical array to a PNG file.
#'
#' The LodePNG library is used to write a PNG file at the specified path, or
#' to a connection, or to encode the image in memory as a raw vector. The
#' source data should be of logical, integer or numeric mode, an indexed image
#' (see \code{\link{indexPng}}), or a \code{"nativeRaster"} object such as
#' that returned by \code{\link{dev.capture}} or
#' \code{readPng(..., to="native")}. Metadata
#' attributes of the image will be stored where applicable, and may be
#' overwritten using named arguments. Data are quantised to 8 or 16 bits per
#' sample, according to the \code{bitdepth} attribute, but LodePNG will choose
#' the final bit depth and colour type of the file, using the smallest that can
#' represent the image without loss.
#' 
#' Attributes which are currently stored are as follows. In each case an
#' argument of the appropriate name can be used to override a value stored with
#' the image.
#' \describe{
#'   \item{\code{range}}{A numeric 2-vector giving the extremes of the
#'     intensity window, i.e. the black and white points. Values outside this
#'     range will be clipped. If this is missing, the range is 0 to 1 for
#'     logical images, and otherwise the range of the finite values in the
#'     colour (i.e., non-alpha) channels.}
#'   \item{\code{palette}}{For indexed images only (see
#'     \code{\link{indexPng}}), a vector of up to 256 colours, in any form
#'     accepted by \code{\link{col2rgb}}, including an alpha component if
#'     required.}
#'   \item{\code{bitdepth}}{The number of bits per sample that the data are
#'     quantised to: 8 (the default) or 16. Images read with
#'     \code{\link{readPng}} carry this attribute, so their precision is
#'     preserved when they are written back.}
#'   \item{\code{alpharange}}{A numeric 2-vector giving the values that
#'     correspond to full transparency and full opacity in the alpha channel,
#'     if there is one. Defaults to the value of \code{range}. This allows
#'     the intensity window to be changed without affecting transparency.}
#'   \item{\code{background}}{A single colour specification giving the
#'     background colour, in any form accepted by \code{\link{col2rgb}}, such
#'     as a colour name or hexadecimal string. Any alpha component is ignored.}
#'   \item{\code{dpi}}{A positive numeric 2-vector giving the dots-per-inch
#'     resolution of the image along the x (width) and y (height) axes, in
#'     that order. A single value is used for both.}
#'   \item{\code{asp}}{A positive number giving the aspect ratio of the image.
#'     Ignored if \code{dpi} is present.}
#'   \item{\code{text}}{A character vector (possibly named) of text strings to
#'     store in the file. Names are used as keywords, with \code{"Comment"}
#'     used for unnamed elements; per the PNG specification, keywords must be
#'     representable in Latin-1 and be at most 79 bytes long. ASCII strings are
#'     stored in \code{zTXt} chunks (or \code{tEXt} if
#'     \code{compressText} is \code{FALSE}), and any others in UTF-8
#'     \code{iTXt} chunks, which are compressed unless
#'     \code{compressText} is \code{FALSE}.}
#'   \item{\code{sigbits}}{The number of significant bits in the original data,
#'     as a single number or one per channel (one per palette component, i.e.
#'     three, for indexed images), between 1 and the bit depth. This doesn't
#'     change the data, which should still span the full \code{range}. Note
#'     that LodePNG can't always choose the most compact format for the file
#'     when this is given.}
#'   \item{\code{time}}{The time the image was last modified, as a
#'     \code{\link{POSIXct}}, \code{\link{POSIXlt}} or \code{\link{Date}}
#'     value. This is stored in UTC, to the nearest second (rounding down).
#'     Unlike the other attributes, it is only stored if given as an argument,
#'     e.g. \code{time=Sys.time()} to record the current time, and any
#'     \code{time} attribute of the image is ignored. The PNG specification
#'     says that this time should be updated whenever the image changes, and
#'     the image may have been modified since it was read. A creation time can
#'     be stored as text instead, with the standard keyword
#'     \code{"Creation Time"}.}
#' }
#' Pixels with a missing value (\code{NA} or \code{NaN}) in any channel are
#' written as fully transparent. If the image has no alpha channel, one is
#' added for this purpose, although LodePNG will usually store a single
#' transparent colour key rather than a full alpha channel, if it can.
#' 
#' Dimensions are always taken from the image, and cannot be modified here.
#' The \code{range}, \code{alpharange} and \code{bitdepth} attributes are
#' not used for native rasters, which are always 8-bit.
#' 
#' Indexed images, of class \code{"indexed"}, are written as palette images,
#' with their palette and indices stored exactly as given, at the smallest bit
#' depth that can hold the indices. A background colour is only stored if it
#' appears in the palette. Any other image with a \code{palette} attribute is
#' rejected, to avoid ambiguity; use \code{\link{indexPng}} to create an
#' indexed image.
#' 
#' @param image An array containing the pixel data.
#' @param file A character string giving the file name to write to, or a
#'   \code{\link{connection}}. Connections that are not already open are opened
#'   in binary mode, and closed again afterwards. If \code{NULL}, the default,
#'   the encoded PNG data is returned as a raw vector instead.
#' @param ... Additional metadata elements, which override equivalently named
#'   attributes of \code{image}. See Details.
#' @param compression Compression level, an integer value between 0 (no
#'   compression, fastest) and 6 (maximum compression, slowest).
#' @param interlace Logical value: should the image be interlaced?
#'   Interlaced images store the pixels in several passes, so that a
#'   low-resolution version can be shown while the file is still loading,
#'   which can be useful on the web. The cost is a larger file, often
#'   substantially so (by half or more in some cases), so it's rarely
#'   worthwhile otherwise.
#' @param filter The strategy used to choose a filter for each row of the
#'   image, which transforms the data to make it more compressible:
#'   \code{"minsum"} (the default, and the heuristic recommended by the PNG
#'   specification), \code{"entropy"}, \code{"brute"} or \code{"none"}. The
#'   \code{"brute"} strategy compresses each row with every filter and keeps
#'   the smallest, which is several times slower; since rows are compressed
#'   together in the file, this doesn't guarantee a smaller file. Which
#'   strategy works best depends on the image, so it may be worth trying
#'   more than one if file size matters. Palette images and those with fewer
#'   than 8 bits per sample are never filtered, as the PNG specification
#'   recommends.
#' @param compressText Logical value: should text chunks be compressed?
#'   Uncompressed text is more widely readable, and may be smaller for short
#'   strings.
#' @return The \code{file} argument, invisibly, or a raw vector containing the
#'   PNG data, if \code{file} is \code{NULL}.
#' 
#' @examples
#' image <- array(1:256, c(16,16))
#' 
#' # Write to a temporary file
#' writePng(image, tempfile(fileext=".png"))
#' 
#' # Encode in memory, e.g. for embedding in HTML, and decode again
#' data <- writePng(image)
#' readPng(data)
#' 
#' @seealso \code{\link{readPng}} for reading images.
#' 
#' @export
writePng <- function (image, file = NULL, ..., compression = 4L, interlace = FALSE, filter = c("minsum","entropy","brute","none"), compressText = TRUE)
{
    con <- NULL
    if (inherits(file, "connection"))
    {
        con <- file
        file <- NULL
    }
    else if (!is.null(file))
        file <- .checkFile(file)
    if (!is.numeric(compression) || length(compression) != 1L || !isTRUE(compression %in% 0:6))
        stop("Compression level must be a single integer between 0 and 6")
    filter <- match.arg(filter)
    
    # Combine the image's attributes with any overrides, without modifying (and therefore copying) the image itself
    # A NULL override removes the corresponding attribute
    overrides <- list(...)
    if (length(overrides) > 0L && (is.null(names(overrides)) || any(names(overrides) == "")))
        stop("Additional arguments must be named")
    metadata <- attributes(image)
    if (is.null(metadata))
        metadata <- list()
    for (name in names(overrides))
        metadata[[name]] <- overrides[[name]]

    # Standardise the background colour to the "#RRGGBB" form expected by the C code
    background <- metadata[["background"]]
    if (!is.null(background))
    {
        if (length(background) != 1L || is.na(background))
            stop("Background colour must be a single, non-missing value")
        rgb <- tryCatch(col2rgb(background), error=function(e) stop("Invalid background colour: ", conditionMessage(e), call.=FALSE))
        metadata[["background"]] <- sprintf("#%02X%02X%02X", rgb[1L], rgb[2L], rgb[3L])
    }

    # Indexed images must have a palette, which is standardised to an integer vector of RGBA values, as expected by the
    # C code. Any other image with a palette is ambiguous, so it's rejected
    if (isIndexed(image))
    {
        if (is.null(metadata[["palette"]]))
            stop("Indexed images must have a palette")
        metadata[["palette"]] <- as.integer(.paletteRgba(metadata[["palette"]]))
    }
    else if (!is.null(metadata[["palette"]]))
        stop("Only indexed images may have a palette: use indexPng() to create one")
    
    # Standardise text to UTF-8 values named with Latin-1 keywords, as expected by the C code
    text <- metadata[["text"]]
    if (!is.null(text))
    {
        values <- as.character(text)
        if (anyNA(values))
            stop("Text values must not be missing")
        keys <- names(text)
        if (is.null(keys))
            keys <- rep("Comment", length(values))
        keys[is.na(keys) | keys == ""] <- "Comment"
        latin1Keys <- iconv(enc2utf8(keys), "UTF-8", "latin1")
        invalid <- is.na(latin1Keys) | nchar(latin1Keys, "bytes") > 79L
        if (any(invalid))
            stop("Text keywords must be representable in Latin-1 and at most 79 bytes long: ", paste0("\"", keys[invalid], "\"", collapse=", "), call.=FALSE)
        metadata[["text"]] <- structure(enc2utf8(values), names=latin1Keys)
    }
    
    # Standardise the modification time to a vector of UTC date and time components. This is only taken from the
    # arguments, since the image may have changed since any stored time
    time <- overrides[["time"]]
    metadata[["time"]] <- NULL
    if (!is.null(time))
    {
        if (length(time) != 1L || !(inherits(time, "POSIXt") || inherits(time, "Date")) || is.na(time))
            stop("Modification time must be a single, non-missing date-time or date")
        time <- as.POSIXlt(time, tz="UTC")
        metadata[["time"]] <- as.integer(c(time$year + 1900L, time$mon + 1L, time$mday, time$hour, time$min, floor(time$sec)))
    }
    
    filterCode <- match(filter, c("minsum","entropy","brute","none")) - 1L
    result <- .Call(C_write_png, image, metadata, file, as.integer(compression), isTRUE(as.logical(interlace)), filterCode, isTRUE(as.logical(compressText)))
    if (!is.null(con))
    {
        .writeConnection(con, result)
        invisible(con)
    }
    else if (is.null(file))
        result
    else
        invisible(file)
}

# Check that a file name is a single, non-missing string, and expand any tilde
# Raw vectors pass through as-is
.checkFile <- function (file)
{
    if (is.raw(file))
        return (file)
    if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file))
        stop("File name must be a single, non-missing, non-empty string")
    path.expand(file)
}

# Read all available data from a connection, opening (and afterwards closing) it in binary mode if necessary
.readConnection <- function (con)
{
    if (!isOpen(con))
    {
        open(con, "rb")
        on.exit(close(con))
    }
    chunks <- list()
    repeat
    {
        chunk <- readBin(con, "raw", 65536L)
        if (length(chunk) == 0L)
            break
        chunks[[length(chunks) + 1L]] <- chunk
    }
    if (length(chunks) == 0L)
        raw(0)
    else
        do.call(c, chunks)
}

# Write raw data to a connection, opening (and afterwards closing) it in binary mode if necessary
.writeConnection <- function (con, data)
{
    if (!isOpen(con))
    {
        open(con, "wb")
        on.exit(close(con))
    }
    writeBin(data, con)
}

#' Create a data URI containing a PNG image
#' 
#' Encode a PNG image as a base64 data URI, which can be embedded directly in
#' HTML, CSS, SVG or Markdown documents without the need for a separate file.
#' 
#' @param image An array containing pixel data, which is encoded using
#'   \code{\link{writePng}}; a raw vector containing PNG data; or a character
#'   string giving the name of a PNG file to embed.
#' @param ... Further arguments to \code{\link{writePng}}, such as metadata
#'   overrides or the compression level. Only used if \code{image} is an
#'   array.
#' @return A character string beginning \code{"data:image/png;base64,"}.
#' 
#' @examples
#' uri <- pngDataUri(array(1:256, c(16,16)))
#' substr(uri, 1, 40)
#' 
#' # An HTML image element
#' html <- paste0("<img src=\"", uri, "\" alt=\"Gradient\">")
#' 
#' @seealso \code{\link{writePng}}, which is used to encode arrays.
#' 
#' @export
pngDataUri <- function (image, ...)
{
    if (is.character(image) && is.null(dim(image)))
    {
        file <- .checkFile(image)
        if (!file.exists(file) || dir.exists(file))
            stop("File \"", file, "\" does not exist")
        data <- readBin(file, "raw", file.size(file))
    }
    else if (is.raw(image))
        data <- image
    else
        data <- writePng(image, NULL, ...)
    
    signature <- as.raw(c(0x89,0x50,0x4e,0x47,0x0d,0x0a,0x1a,0x0a))
    if (length(data) < 8L || !identical(data[1:8], signature))
        stop("Data does not appear to be in PNG format")
    
    .Call(C_base64_encode, data, "data:image/png;base64,")
}

#' Convert a PNG image array to a raster object
#' 
#' Convert an image array, as returned by \code{\link{readPng}}, into a
#' \code{"raster"} object: a matrix of colour strings, as used by R's graphics
#' functions. The \code{range} and \code{alpharange} attributes are used to
#' map values to intensities and opacities, in the same way as
#' \code{\link{writePng}}, or the \code{palette} attribute for indexed
#' images. Pixels with a missing value in any channel are
#' returned as \code{NA}, which R's graphics functions draw as transparent.
#' 
#' @param x An object of class \code{"loder"}, which may be indexed.
#' @param ... Additional arguments (which are ignored).
#' @return A \code{"raster"} object with the same height and width as
#'   \code{x}.
#' 
#' @examples
#' path <- system.file("extdata", "pngsuite", package="loder")
#' image <- readPng(file.path(path, "basn6a08.png"))
#' plot(as.raster(image))
#' 
#' @seealso \code{\link{as.raster}}, and \code{readPng(..., to="native")} for
#'   a faster representation that is better suited to large images.
#' 
#' @importFrom grDevices as.raster rgb
#' @export
as.raster.loder <- function (x, ...)
{
    dims <- dim(x)
    channels <- if (length(dims) == 3L) dims[3] else 1L
    if (length(dims) < 2L || length(dims) > 3L || !(channels %in% 1:4))
        stop("Image must have two or three dimensions, and between 1 and 4 channels")
    
    # Indexed images are looked up in the palette, with invalid or missing indices becoming NA
    if (isIndexed(x))
    {
        if (channels != 1L)
            stop("Indexed images must have a single channel")
        colours <- .formatPalette(.paletteRgba(attr(x, "palette")))
        return (as.raster(matrix(colours[as.vector(unclass(x))], dims[1], dims[2])))
    }
    
    as.raster(.colourStrings(x))
}

# Convert an image array to a matrix of colour strings, using the range and alpha range in the same way as writePng(),
# with NA for pixels that have a missing value in any channel
.colourStrings <- function (x)
{
    dims <- dim(x)
    channels <- if (length(dims) == 3L) dims[3] else 1L
    if (length(dims) < 2L || length(dims) > 3L || !(channels %in% 1:4))
        stop("Image must have two or three dimensions, and between 1 and 4 channels")
    if (!(is.numeric(x) || is.logical(x)))
        stop("Image data must be numeric or logical")
    hasAlpha <- (channels %in% c(2L,4L))
    nColour <- channels - hasAlpha
    data <- array(unclass(x), c(dims[1:2], channels))
    # Use the same range defaults as writePng()
    range <- attr(x, "range")
    if (length(range) != 2L)
    {
        if (is.logical(x))
            range <- c(0, 1)
        else
        {
            values <- data[,,seq_len(nColour)]
            values <- values[is.finite(values)]
            range <- if (length(values) == 0L) c(0, 0) else range(values)
        }
    }
    alphaRange <- attr(x, "alpharange")
    if (length(alphaRange) != 2L)
        alphaRange <- range
    
    # Rescale to the unit interval, with a zero-width range acting as a threshold. Missing values are temporarily set
    # to zero, because rgb() doesn't accept them, and the affected pixels are set to NA afterwards
    rescale <- function (values, range)
    {
        range <- sort(as.numeric(range))
        if (length(range) != 2L || any(!is.finite(range)))
            stop("Range attributes must contain only finite values")
        values <- as.numeric(values)
        result <- if (range[1] == range[2]) as.numeric(values > range[1]) else (values - range[1]) / (range[2] - range[1])
        result[is.na(result)] <- 0
        pmin(pmax(result, 0), 1)
    }
    
    colour <- lapply(seq_len(nColour), function(k) rescale(data[,,k], range))
    if (nColour == 1L)
        colour <- rep(colour, 3L)
    alpha <- if (hasAlpha) rescale(data[,,channels], alphaRange) else NULL
    strings <- do.call(rgb, c(colour, list(alpha=alpha)))
    strings[apply(is.na(data), 1:2, any)] <- NA_character_
    
    matrix(strings, dims[1], dims[2])
}
