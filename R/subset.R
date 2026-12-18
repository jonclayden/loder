#' Subset a PNG image
#'
#' Extract part of an image, keeping its class and metadata if the result is
#' still an image.
#'
#' The result keeps the class and metadata attributes of \code{x}, such as
#' \code{range}, \code{palette}, \code{background}, \code{text} and
#' \code{dpi}, when all of the following are true:
#' \itemize{
#'   \item rows and columns are both indexed, as in \code{x[i,j]} or
#'     \code{x[i,j,k]}, rather than indexing elements with \code{x[i]};
#'   \item all channels are kept, in their original order, since otherwise
#'     attributes such as \code{alpharange} and \code{sigbits} would no
#'     longer apply; and
#'   \item the result still has rows and columns, i.e. neither dimension has
#'     been dropped. Use \code{drop=FALSE} to keep a single row or column as
#'     an image.
#' }
#' A single-channel image stored as a three-dimensional array may lose its
#' third dimension, and still be treated as an image. In any other case, the
#' result is a plain vector, matrix or array, as for any other array.
#'
#' Attributes are kept as they are, so for example \code{dpi} is not changed
#' if only every second row is selected, and an indexed image keeps its whole
#' palette even if some colours are no longer used.
#'
#' @param x An image of class \code{"loder"}, including an indexed image.
#' @param i,j,k Indices for rows, columns and channels, respectively, as for
#'   any array (see \code{\link{Extract}}).
#' @param drop Logical value: should dimensions of length one be dropped?
#' @return The subset of \code{x}.
#'
#' @examples
#' path <- system.file("extdata", "pngsuite", package="loder")
#' image <- readPng(file.path(path, "basn6a08.png"))
#' print(image[1:16,1:16,])
#'
#' # Indexed images keep their palette
#' indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
#' print(indices[1:16,1:16])
#'
#' # Selecting a subset of channels gives a plain array
#' class(image[,,1:3])
#'
#' @rdname subset
#' @export
"[.loder" <- function (x, i, j, k, drop = TRUE)
{
    # With no indices at all (as in x[] or x[,,]), the whole image is returned unchanged
    if (missing(i) && missing(j) && missing(k))
        return (x)
    
    result <- NextMethod()

    # Only indexing every dimension, giving a result with rows and columns, can produce an image
    dims <- dim(x)
    nIndices <- nargs() - 1L - !missing(drop)
    resultDims <- dim(result)
    if (nIndices != length(dims) || length(resultDims) < 2L)
        return (result)

    # All channels must be kept, in order, and only the channel dimension of a single-channel image may be dropped
    channels <- if (length(dims) > 2L) dims[3] else 1L
    if (length(dims) > 2L && !missing(k))
    {
        selected <- tryCatch(seq_len(channels)[k], error=function(e) NULL)
        if (!identical(selected, seq_len(channels)))
            return (result)
    }
    if (length(resultDims) != length(dims) && !(channels == 1L && length(resultDims) == 2L))
        return (result)

    attribs <- attributes(x)
    attribs <- attribs[setdiff(names(attribs), c("dim","dimnames","names"))]
    attributes(result) <- c(attributes(result), attribs)
    return (result)
}
