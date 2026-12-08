#' Indexed images
#'
#' Convert between conventional image arrays and indexed images, in which each
#' pixel is stored as an index into a palette of up to 256 colours.
#'
#' An indexed image is an integer matrix of class \code{c("indexed","loder")},
#' whose values are 1-based indices into a \code{palette} attribute containing
#' the colours, as a character vector. Hence \code{attr(x,"palette")[x]} gives
#' the colour of each pixel. Colours are given in the form \code{"#RRGGBB"},
#' or \code{"#RRGGBBAA"} if any of them is not fully opaque. Indexed images are
#' returned by \code{readPng(..., to="indexed")}, and are written by
#' \code{\link{writePng}} as palette images, preserving the palette and
#' indices exactly.
#'
#' \code{indexPng} creates an indexed image. If \code{palette} is
#' \code{NULL}, the default, \code{x} is treated as an image array, and is
#' converted to colours in the same way as by \code{\link{writePng}}, using its
#' \code{range} and \code{alpharange} attributes if present. The distinct
#' colours, in order of first appearance, form the palette, and it is an error
#' if there are more than 256 of them. Pixels with a missing value in any
#' channel are given a fully transparent palette entry, again consistent with
#' \code{writePng}. If a \code{palette} is given, \code{x} should instead be a
#' matrix (or single-channel array) of 1-based indices into it, and it is
#' simply marked as an indexed image. If \code{x} is already indexed and no
#' palette is given, it is returned unchanged.
#'
#' \code{unindexPng} performs the opposite conversion, looking each pixel up
#' in the palette. The result is an 8-bit image array of class \code{"loder"},
#' with as few channels as the palette needs, in the same way as for palette
#' images read by \code{\link{readPng}}.
#'
#' In both cases, other attributes such as \code{background}, \code{dpi} and
#' \code{text} are preserved.
#'
#' \code{isIndexed} also accepts the metadata returned by
#' \code{\link{inspectPng}}, in which case it indicates whether the file
#' stores a palette image, and hence whether \code{readPng(..., to="indexed")}
#' will read its palette and indices directly rather than by calling
#' \code{indexPng}. This allows the form of a file to be checked before
#' reading it.
#'
#' @param x An image array, or an indexed image. For \code{isIndexed}, this
#'   may also be an object of class \code{"lodermeta"}, as returned by
#'   \code{\link{inspectPng}}.
#' @param palette Optionally, a vector of up to 256 colours, in any form
#'   accepted by \code{\link{col2rgb}}. See Details.
#' @return \code{indexPng} returns an indexed image, \code{unindexPng} an
#'   image array, and \code{isIndexed} a logical value indicating whether
#'   \code{x} is an indexed image.
#'
#' @examples
#' path <- system.file("extdata", "pngsuite", package="loder")
#' indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
#' isIndexed(indices)
#' image <- unindexPng(indices)
#' print(image)
#' identical(indexPng(image)[], indices[])
#'
#' # Create an indexed image from scratch
#' indices <- indexPng(matrix(c(1,2,2,3), 2, 2), palette=c("red","white","blue"))
#'
#' @seealso \code{\link{readPng}} and \code{\link{writePng}} for reading and
#'   writing indexed images.
#'
#' @export
indexPng <- function (x, palette = NULL)
{
    if (isIndexed(x) && is.null(palette))
        return (x)

    dims <- dim(x)
    if (length(dims) < 2L || length(dims) > 3L)
        stop("Image must have two or three dimensions")

    if (!is.null(palette))
    {
        # The data are indices into the given palette
        if (length(dims) == 3L && dims[3] != 1L)
            stop("Indexed images must have a single channel")
        palette <- .formatPalette(.paletteRgba(palette))
        values <- unclass(x)
        if (!is.numeric(values) || anyNA(values) || any(values < 1 | values > length(palette) | values != round(values)))
            stop("Indices must be whole numbers between 1 and the palette size (", length(palette), ")")
        values <- as.integer(values)
    }
    else
    {
        if (inherits(x, "nativeRaster"))
            stop("Native rasters cannot be indexed directly")

        # Find the distinct colours; missing pixels are fully transparent, with all channels zero as in writePng()
        # (The palette is reformatted consistently afterwards, so the mixture of colour string forms doesn't matter)
        colours <- .colourStrings(x)
        colours[is.na(colours)] <- "#00000000"
        unique <- unique(as.vector(colours))
        if (length(unique) > 256L)
            stop("Image contains more than 256 distinct colours, so it cannot be indexed")
        palette <- .formatPalette(.paletteRgba(unique))
        values <- match(colours, unique)
    }

    # Keep metadata attributes that still make sense
    attribs <- attributes(x)
    attribs <- attribs[setdiff(names(attribs), c("dim","dimnames","class","range","alpharange","bitdepth","palette"))]
    if (!is.null(attribs$sigbits))
        attribs$sigbits <- .indexedSbit(attribs$sigbits, if (length(dims) > 2L) dims[3] else 1L)
    result <- matrix(values, dims[1], dims[2])
    attributes(result) <- c(list(dim=dims[1:2]), attribs, list(palette=palette, class=c("indexed","loder")))
    return (result)
}

#' @rdname indexPng
#' @export
unindexPng <- function (x)
{
    if (!isIndexed(x))
        stop("Image is not indexed")
    dims <- dim(x)
    if (length(dims) == 3L && dims[3] != 1L)
        stop("Indexed images must have a single channel")

    rgba <- .paletteRgba(attr(x, "palette"))
    indices <- as.vector(unclass(x))
    if (!is.numeric(indices) || anyNA(indices) || any(indices < 1 | indices > ncol(rgba) | indices != round(indices)))
        stop("Indices must be whole numbers between 1 and the palette size (", ncol(rgba), ")")

    # Use as few channels as the palette needs, as readPng() does for palette images
    grey <- all(rgba[1,] == rgba[2,] & rgba[1,] == rgba[3,])
    opaque <- all(rgba[4,] == 255L)
    channels <- c(if (grey) 1L else 1:3, if (!opaque) 4L)
    result <- array(t(rgba[channels,,drop=FALSE])[indices,,drop=FALSE], c(dims[1:2], length(channels)))

    attribs <- attributes(x)
    attribs <- attribs[setdiff(names(attribs), c("dim","dimnames","class","palette"))]
    if (!is.null(attribs$sigbits))
        attribs$sigbits <- c(rep(attribs$sigbits, length.out=3L)[if (grey) 1L else 1:3], if (!opaque) 8L)
    attributes(result) <- c(list(dim=dim(result)), attribs, list(class=c("loder","array"), range=c(0L,255L)), if (!opaque) list(alpharange=c(0L,255L)), list(bitdepth=8L))
    return (result)
}

#' @rdname indexPng
#' @export
isIndexed <- function (x)
{
    # For file metadata, the palette attribute (which gives the palette size) is only present for palette images
    if (inherits(x, "lodermeta"))
        return (!is.null(attr(x, "palette")))
    else
        return (inherits(x, "indexed"))
}

# Convert a palette to a 4-row integer matrix of RGBA values
.paletteRgba <- function (palette)
{
    if (length(palette) < 1L || length(palette) > 256L || anyNA(palette))
        stop("Palette must contain between 1 and 256 non-missing colours")
    tryCatch(col2rgb(palette, alpha=TRUE), error=function(e) stop("Invalid palette: ", conditionMessage(e), call.=FALSE))
}

# Format a 4-row matrix of RGBA values as colour strings, including alpha only if any colour is not fully opaque
.formatPalette <- function (rgba)
{
    if (all(rgba[4,] == 255L))
        sprintf("#%02X%02X%02X", rgba[1,], rgba[2,], rgba[3,])
    else
        sprintf("#%02X%02X%02X%02X", rgba[1,], rgba[2,], rgba[3,], rgba[4,])
}

# Convert significant bit counts for an image array to the three palette components of an indexed image, which are
# always 8-bit. A single value applies to all channels; alpha is not represented
.indexedSbit <- function (sbit, channels)
{
    sbit <- pmin(as.integer(sbit), 8L)
    if (length(sbit) == 1L)
        rep(sbit, 3L)
    else if (channels <= 2L)
        rep(sbit[1], 3L)
    else
        sbit[1:3]
}
