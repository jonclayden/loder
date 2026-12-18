# Path to PngSuite
path <- system.file("extdata", "pngsuite", package="loder")

# Read from PNG images in different subformats
expect_stdout(print(readPng(file.path(path,"basn0g01.png"))), "PNG image array: 32 x 32 pixels, grey")
expect_equal(readPng(file.path(path,"basn0g01.png"))[16,16,], 255L)
expect_equal(readPng(file.path(path,"basn0g02.png"))[16,16,], 170L)
expect_equal(readPng(file.path(path,"basn0g04.png"))[16,16,], 102L)
expect_equal(readPng(file.path(path,"basn0g08.png"))[16,16,], 15L)
expect_equal(readPng(file.path(path,"basn0g16.png"))[16,16,], 165L)
expect_equal(readPng(file.path(path,"basn2c08.png"))[16,16,], c(255L,16L,255L))
expect_equal(readPng(file.path(path,"basn2c16.png"))[16,16,], c(132L,132L,0L))
expect_equal(readPng(file.path(path,"basn3p01.png"))[16,16,], c(238L,255L,34L))
expect_equal(readPng(file.path(path,"basn3p02.png"))[16,16,], c(0L,0L,255L))
expect_equal(readPng(file.path(path,"basn3p04.png"))[16,16,], c(0L,255L,68L))
expect_equal(readPng(file.path(path,"basn3p08.png"))[16,16,], c(123L,254L,0L))
expect_equal(readPng(file.path(path,"basn4a08.png"))[16,16,], c(131L,123L))
expect_equal(readPng(file.path(path,"basn4a16.png"))[16,16,], c(0L,247L))
expect_equal(readPng(file.path(path,"basn6a08.png"))[16,16,], c(32L,255L,4L,123L))
expect_equal(readPng(file.path(path,"basn6a16.png"))[16,16,], c(255L,255L,0L,247L))
expect_equal(readPng(file.path(path,"basi6a08.png"))[16,16,], c(32L,255L,4L,123L))
expect_equal(readPng(file.path(path,"z00n2c08.png"))[16,16,], c(132L,132L,0L))
expect_equal(readPng(file.path(path,"z03n2c08.png"))[16,16,], c(132L,132L,0L))

# Check that errors are raised for defective files
expect_error(readPng(file.path(path,"nosuchfile.png")))
expect_error(readPng(file.path(path,"xc1n0g08.png")))
expect_error(readPng(file.path(path,"xc9n2c08.png")))
expect_error(readPng(file.path(path,"xcrn0g04.png")))
expect_error(readPng(file.path(path,"xcsn0g01.png")))
expect_error(readPng(file.path(path,"xd0n2c08.png")))
expect_error(readPng(file.path(path,"xd3n2c08.png")))
expect_error(readPng(file.path(path,"xd9n2c08.png")))
expect_error(readPng(file.path(path,"xdtn0g01.png")))
expect_error(readPng(file.path(path,"xhdn0g08.png")))
expect_error(readPng(file.path(path,"xlfn0g04.png")))
expect_error(readPng(file.path(path,"xs1n0g01.png")))
expect_error(readPng(file.path(path,"xs2n0g01.png")))
expect_error(readPng(file.path(path,"xs4n0g01.png")))
expect_error(readPng(file.path(path,"xs7n0g01.png")))

# File names must be single strings, and errors mention the file concerned
expect_error(readPng(character(0)), "File name")
expect_error(readPng(NA_character_), "File name")
expect_error(readPng(c("a.png","b.png")), "File name")
expect_error(inspectPng(1), "File name")
expect_error(readPng(file.path(path,"nosuchfile.png")), "nosuchfile.png", fixed=TRUE)
expect_error(readPng(file.path(path,"xcrn0g04.png")), "xcrn0g04.png", fixed=TRUE)

# Non-ASCII file names work, where the native encoding can represent them
name <- file.path(tempdir(), "café.png")
if (!is.na(iconv(name, "UTF-8", "")))
    expect_equal(readPng(writePng(readPng(file.path(path,"basn0g08.png")), name))[16,16,], 15L)

# The print method returns its argument invisibly
image <- readPng(file.path(path,"basn0g08.png"))
output <- capture.output(result <- withVisible(print(image)))
expect_identical(result$value, image)
expect_false(result$visible)

# PNG data can be read from raw vectors and connections, with the same result as from a file
file <- file.path(system.file("extdata", "pngsuite", package="loder"), "basn6a08.png")
data <- readBin(file, "raw", file.size(file))
expect_identical(readPng(data), readPng(file))
expect_identical(readPng(file(file)), readPng(file))
con <- rawConnection(data)
expect_identical(readPng(con), readPng(file))
expect_true(isOpen(con))
close(con)
metadata <- inspectPng(data)
expect_true(is.na(metadata))
expect_equal(attr(metadata,"filesize"), length(data))
expect_identical(attributes(metadata)[-1], attributes(inspectPng(file))[-1])
expect_stdout(print(metadata), "PNG data in memory")
expect_equal(as.character(inspectPng(file(file))), file)
expect_error(readPng(data[1:50]), "PNG data")
# This leaves one byte after the last complete chunk, which is too short to be read as a chunk
expect_error(inspectPng(data[1:50]), "broken off")
expect_identical(attr(inspectPng(data[1:50], recover=TRUE), "chunks"), c("IHDR","gAMA"))
expect_error(readPng(raw(0)), "PNG data")

# 16-bit images can be read at full precision; the default is still 8-bit
path <- system.file("extdata", "pngsuite", package="loder")
image8 <- readPng(file.path(path, "basn0g16.png"))
image16 <- readPng(file.path(path, "basn0g16.png"), bitdepth=16)
expect_identical(attr(image8,"bitdepth"), 8L)
expect_identical(attr(image16,"bitdepth"), 16L)
expect_identical(attr(image16,"range"), c(0L,65535L))
expect_true(max(image16) > 255L)
expect_true(all(abs(round(unclass(image16) / 257) - unclass(image8)) <= 1))
expect_identical(attr(readPng(file.path(path,"basn6a16.png"), bitdepth=16),"alpharange"), c(0L,65535L))
expect_identical(readPng(file.path(path,"basn0g16.png"), bitdepth=NA), image16)
expect_identical(readPng(file.path(path,"basn0g08.png"), bitdepth=NA), readPng(file.path(path,"basn0g08.png")))
# 8-bit images are scaled up when read at 16 bits
expect_identical(c(readPng(file.path(path,"basn0g08.png"), bitdepth=16)), c(readPng(file.path(path,"basn0g08.png"))) * 257L)
expect_error(readPng(file.path(path,"basn0g08.png"), bitdepth=12), "Bit depth")
expect_error(readPng(file.path(path,"basn0g08.png"), bitdepth="16"), "Bit depth")

# Native rasters pack 8-bit RGBA values with red in the lowest byte, in row-major order, with opaque alpha if needed
native <- readPng(file.path(path, "basn6a08.png"), to="native")
image <- readPng(file.path(path, "basn6a08.png"))
expect_inherits(native, "nativeRaster")
expect_identical(dim(native), dim(image)[1:2])
expect_identical(attr(native,"channels"), 4L)
# Pixels are stored row by row, so the pixel at row i and column j is element (i-1)*ncol+j
pixel <- function (x, i, j) { x <- unclass(x)[(i-1)*ncol(x)+j]; c(bitwAnd(x,255L), bitwAnd(bitwShiftR(x,8L),255L), bitwAnd(bitwShiftR(x,16L),255L), bitwAnd(bitwShiftR(x,24L),255L)) }
expect_identical(pixel(native,3,7), image[3,7,])
expect_identical(pixel(native,7,3), image[7,3,])
native <- readPng(file.path(path, "basn2c08.png"), to="native")
expect_identical(attr(native,"channels"), 3L)
expect_identical(pixel(native,5,2), c(readPng(file.path(path,"basn2c08.png"))[5,2,], 255L))
expect_identical(attr(readPng(file.path(path,"cdun2c08.png"), to="native"),"dpi"), attr(readPng(file.path(path,"cdun2c08.png")),"dpi"))

# Palette images are read with as few channels as their palette needs, or as indices if requested
for (file in c("basn3p01.png","basn3p02.png","basn3p04.png","basn3p08.png"))
{
    indices <- readPng(file.path(path, file), to="indexed")
    image <- readPng(file.path(path, file))
    expect_identical(dim(indices), dim(image)[1:2], info=file)
    expect_identical(as.matrix(as.raster(indices)), as.matrix(as.raster(image)), info=file)
    expect_identical(attr(inspectPng(file.path(path, file)),"channels"), dim(image)[3], info=file)
}
indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
expect_inherits(indices, "loder")
expect_identical(length(attr(indices,"palette")), 15L)
expect_true(all(indices >= 1L & indices <= 15L))
expect_identical(attr(indices,"palette")[indices[16,16]], "#00FF44")
expect_stdout(print(indices), "indexed (palette of 15 colours)", fixed=TRUE)
expect_true(isIndexed(indices))
expect_false(isIndexed(readPng(file.path(path, "basn3p04.png"))))

# Other images are indexed if they have at most 256 colours, and otherwise reading them as indexed fails
indices <- readPng(file.path(path, "basn0g04.png"), to="indexed")
expect_true(isIndexed(indices))
expect_true(length(attr(indices,"palette")) <= 16L)
expect_identical(unclass(unindexPng(indices))[], unclass(readPng(file.path(path, "basn0g04.png")))[])
expect_error(readPng(file.path(path, "basn2c08.png"), to="indexed"), "256")
expect_error(readPng(file.path(path, "basn2c08.png"), to="other"), "arg")

# Damaged files can sometimes be read with recover=TRUE: here an incorrect IDAT checksum, and a missing IEND chunk
expect_error(readPng(file.path(path,"xcsn0g01.png")), "CRC")
expect_identical(readPng(file.path(path,"xcsn0g01.png"), recover=TRUE)[], readPng(file.path(path,"basn0g01.png"))[])
expect_error(readPng(file.path(path,"xhdn0g08.png")), "CRC")
expect_inherits(inspectPng(file.path(path,"xhdn0g08.png"), recover=TRUE), "lodermeta")
data <- writePng(matrix(1:400, 20, 20))
truncated <- data[seq_len(length(data) - 12L)]
expect_error(readPng(truncated))
expect_identical(readPng(truncated, recover=TRUE)[], readPng(data)[])
expect_identical(attr(inspectPng(truncated, recover=TRUE), "width"), 20L)
expect_error(readPng(file.path(path,"xd0n2c08.png"), recover=TRUE), "bit depth")

# The "asis" option follows the stored form: indexed for palette images, and otherwise arrays at the file's bit depth
indices <- readPng(file.path(path, "basn3p04.png"), to="asis")
expect_true(isIndexed(indices))
expect_identical(indices, readPng(file.path(path, "basn3p04.png"), to="indexed"))
image <- readPng(file.path(path, "basn6a16.png"), to="asis")
expect_false(isIndexed(image))
expect_identical(attr(image, "bitdepth"), 16L)
expect_identical(image, readPng(file.path(path, "basn6a16.png"), bitdepth=NA))
image <- readPng(file.path(path, "basn0g04.png"), to="asis", bitdepth=16)
expect_identical(attr(image, "bitdepth"), 8L)
expect_identical(image, readPng(file.path(path, "basn0g04.png")))
expect_identical(isIndexed(readPng(file.path(path, "basn2c08.png"), to="asis")), isIndexed(inspectPng(file.path(path, "basn2c08.png"))))
