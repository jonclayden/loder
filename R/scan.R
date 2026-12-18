#' Summarise the PNG files in a set of paths
#'
#' Find the PNG files among a set of files and directories, and summarise
#' their metadata in a data frame, with one row per file.
#'
#' Directories are searched for files, recursively if requested, and any file
#' that doesn't start with the PNG signature is silently skipped, whatever its
#' name. Each PNG file is then read with \code{\link{inspectPng}}, which
#' skips the pixel data, so this is fast even for large files. Files that
#' look like PNGs but can't be read are omitted from the result, with a
#' warning.
#'
#' @param paths A character vector of file and/or directory paths.
#' @param recursive Logical value: should directories be searched
#'   recursively?
#' @param recover Logical value, passed to \code{\link{inspectPng}}: should
#'   problems that may indicate a damaged file be ignored where possible?
#' @return A data frame with one row per PNG file, and columns
#'   \describe{
#'     \item{\code{file}}{The file path.}
#'     \item{\code{width}, \code{height}}{The image dimensions, in pixels.}
#'     \item{\code{channels}}{The number of channels that
#'       \code{\link{readPng}} would return by default.}
#'     \item{\code{bitdepth}}{The number of bits per sample (or per palette
#'       index) in the file.}
#'     \item{\code{indexed}}{Logical: is this a palette image? See
#'       \code{\link{isIndexed}}.}
#'     \item{\code{interlaced}}{Logical: is the image interlaced?}
#'     \item{\code{filesize}}{The file size, in bytes.}
#'     \item{\code{xdpi}, \code{ydpi}}{The resolution along the x (width) and
#'       y (height) axes, in dots per inch, or \code{NA} if not stored.}
#'     \item{\code{background}}{The background colour, or \code{NA}.}
#'     \item{\code{time}}{The last modification time recorded in the file,
#'       as a \code{\link{POSIXct}} value in UTC, or \code{NA}.}
#'     \item{\code{text}}{The number of text chunks.}
#'     \item{\code{chunks}}{The types of any other ancillary (non-critical)
#'       chunks present, in order of first appearance and separated by commas,
#'       such as \code{"gAMA,sBIT"}. Chunks reflected in the other columns,
#'       namely \code{bKGD}, \code{pHYs}, \code{tIME}, \code{tEXt},
#'       \code{zTXt} and \code{iTXt}, are not included.}
#'   }
#'
#' @examples
#' # The PngSuite includes some deliberately damaged files, which are reported
#' path <- system.file("extdata", "pngsuite", package="loder")
#' info <- scanPng(path)
#' head(info)
#'
#' # Find palette images, or those with gamma information
#' basename(info$file[info$indexed])
#' basename(info$file[grepl("gAMA", info$chunks)])
#'
#' @seealso \code{\link{inspectPng}} to read the metadata of a single file in
#'   full.
#' @export
scanPng <- function (paths, recursive = FALSE, recover = FALSE)
{
    if (!is.character(paths) || anyNA(paths))
        stop("Paths must be given as a character vector without missing values")
    paths <- path.expand(paths)
    exists <- file.exists(paths)
    if (!all(exists))
        warning("Some paths do not exist: ", paste0("\"", paths[!exists], "\"", collapse=", "), call.=FALSE)
    paths <- paths[exists]

    # Expand directories into the files they contain
    isDir <- dir.exists(paths)
    files <- c(paths[!isDir], unlist(lapply(paths[isDir], list.files, full.names=TRUE, recursive=recursive)))
    files <- unique(files[!dir.exists(files)])
    files <- files[vapply(files, .hasPngSignature, logical(1), USE.NAMES=FALSE)]

    metadata <- lapply(files, function(file) tryCatch(inspectPng(file, recover=recover), error=function(e) e))
    failed <- vapply(metadata, inherits, logical(1), "error")
    if (any(failed))
        warning("Some files could not be read: ", paste0("\"", files[failed], "\"", collapse=", "), call.=FALSE)
    files <- files[!failed]
    metadata <- metadata[!failed]

    # Extract a single attribute from each file's metadata, with a default for missing values
    extract <- function (name, default, index = 1L)
    {
        vapply(metadata, function(x) {
            value <- attr(x, name)
            if (is.null(value)) default else as.vector(value[index], mode=typeof(default))
        }, default, USE.NAMES=FALSE)
    }

    covered <- c("bKGD", "pHYs", "tIME", "tEXt", "zTXt", "iTXt")
    chunks <- vapply(metadata, function(x) {
        types <- attr(x, "chunks")
        # Ancillary chunks have a lower-case first letter
        types <- types[substr(types,1,1) %in% letters & !(types %in% covered)]
        paste(unique(types), collapse=",")
    }, character(1), USE.NAMES=FALSE)

    time <- vapply(metadata, function(x) if (is.null(attr(x,"time"))) NA_real_ else as.numeric(attr(x,"time")), numeric(1), USE.NAMES=FALSE)

    data.frame(file = files,
               width = extract("width", NA_integer_),
               height = extract("height", NA_integer_),
               channels = extract("channels", NA_integer_),
               bitdepth = extract("bitdepth", NA_integer_),
               indexed = vapply(metadata, isIndexed, logical(1), USE.NAMES=FALSE),
               interlaced = extract("interlaced", NA),
               filesize = extract("filesize", NA_real_),
               xdpi = extract("dpi", NA_real_, 1L),
               ydpi = extract("dpi", NA_real_, 2L),
               background = extract("background", NA_character_),
               time = structure(time, class=c("POSIXct","POSIXt"), tzone="UTC"),
               text = vapply(metadata, function(x) length(attr(x,"text")), integer(1), USE.NAMES=FALSE),
               chunks = chunks,
               stringsAsFactors = FALSE)
}

# Check whether a file starts with the PNG signature
.hasPngSignature <- function (file)
{
    con <- tryCatch(file(file, "rb"), error=function(e) NULL, warning=function(w) NULL)
    if (is.null(con))
        return (FALSE)
    on.exit(close(con))
    signature <- readBin(con, "raw", 8L)
    identical(signature, as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
}
