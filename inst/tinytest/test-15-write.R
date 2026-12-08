# Check we can write data and metadata correctly
path <- system.file("extdata", "pngsuite", package="loder")
images <- lapply(c("basn6a08.png","bgwn6a08.png","cdfn2c08.png","cdun2c08.png","ct1n0g04.png","ctgn0g04.png"), function(file) readPng(file.path(path,file)))
temp <- tempfile()

image <- readPng(writePng(images[[1]],temp))
expect_equal(image[16,16,], c(32L,255L,4L,123L))
image <- readPng(writePng(images[[1]],temp,interlace=TRUE))
expect_equal(image[16,16,], c(32L,255L,4L,123L))
image <- readPng(writePng(images[[1]],temp,range=c(0,127)))
expect_equal(image[16,16,], c(64L,255L,8L,123L))
image <- readPng(writePng(images[[1]]==255L,temp))
expect_equal(image[16,16,], c(0L,255L,0L,0L))
image <- readPng(writePng(structure(images[[1]],range=NULL),temp))
expect_equal(image[16,16,], c(32L,255L,4L,123L))

image <- readPng(writePng(images[[2]],temp))
expect_equal(attr(image,"background"), "#FFFFFF")

image <- readPng(writePng(images[[3]],temp))
expect_equal(attr(image,"asp"), 4)

image <- readPng(writePng(images[[4]],temp))
expect_equal(attr(image,"dpi"), c(25.4,25.4))

image <- readPng(writePng(images[[5]],temp))
expect_equal(attr(image,"text"), attr(images[[5]],"text"))
image <- readPng(writePng(images[[6]],temp))
expect_equal(sort(attr(image,"text")), sort(attr(images[[6]],"text")))

# Check we can write with various compression schemes
image <- readPng(file.path(path, "z00n2c08.png"))

meta0 <- inspectPng(writePng(image, temp, compression=0L))
meta1 <- inspectPng(writePng(image, temp, compression=1L))
meta4 <- inspectPng(writePng(image, temp, compression=4L))
meta6 <- inspectPng(writePng(image, temp, compression=6L))

expect_true(attr(meta0,"filesize") >= attr(meta1,"filesize"))
expect_true(attr(meta1,"filesize") >= attr(meta4,"filesize"))
expect_true(attr(meta4,"filesize") >= attr(meta6,"filesize"))

# Write failures are reported
expect_error(writePng(image, file.path(tempdir(),"nosuchdir","image.png")), "open file")

# Invalid dimensions are rejected
expect_error(writePng(array(1:16), temp), "dimensions")
expect_error(writePng(array(1:16,c(2,2,2,2)), temp), "dimensions")
expect_error(writePng(array(1:80,c(4,4,5)), temp), "channels")
expect_error(writePng(array(integer(0),c(4,4,0)), temp), "channels")

# Flat images, and missing or infinite values, are handled consistently
expect_warning(writePng(matrix(7,4,4), temp), "flat")
expect_equal(unique(c(readPng(temp))), 0L)
# Missing values are transparent, so an alpha channel is added
expect_equal(c(readPng(writePng(matrix(c(NA,0,128,255),2,2), temp))), c(0L,0L,128L,255L, 0L,255L,255L,255L))
image <- readPng(writePng(matrix(c(NaN,0,-Inf,Inf,128,255),2,3), temp))
expect_equal(c(image[,,c(1,dim(image)[3])]), c(0L,0L,0L,255L,128L,255L, 0L,rep(255L,5)))
expect_error(writePng(matrix(1:4,2,2), temp, range=c(0,NA)), "finite")

# Background colours are zero-padded, black is kept, and invalid values are rejected
expect_equal(attr(readPng(writePng(structure(matrix(1:16,4,4),background="#000000"),temp)),"background"), "#000000")
rgb <- array(c(rep(255,4),rep(0,8), rep(0,4),rep(255,4),rep(0,4), rep(0,8),rep(255,4)), c(4,4,3))
expect_equal(attr(readPng(writePng(structure(rgb,background="#0A0B0C"),temp)),"background"), "#0A0B0C")
expect_equal(attr(readPng(writePng(rgb,temp,background="white")),"background"), "#FFFFFF")
expect_equal(attr(readPng(writePng(rgb,temp,background="#0A0B0C80")),"background"), "#0A0B0C")
if (!inherits(try(grDevices::col2rgb("#FFF"), silent=TRUE), "try-error"))
    expect_equal(attr(readPng(writePng(rgb,temp,background="#FFF")),"background"), "#FFFFFF")
expect_error(writePng(rgb,temp,background="notacolour"), "background", ignore.case=TRUE)
expect_error(writePng(rgb,temp,background=c("white","black")), "background", ignore.case=TRUE)
expect_error(writePng(rgb,temp,background=NA), "background", ignore.case=TRUE)

# Background colours are converted to 8-bit RGB from low bit depth and palette images
meta <- inspectPng(writePng(structure(matrix(c(0,255),4,4),background="#FFFFFF"), temp))
expect_equal(attr(meta,"bitdepth"), 1L)
expect_equal(attr(meta,"background"), "#FFFFFF")
meta <- inspectPng(writePng(structure(rgb,background="#0000FF"), temp))
expect_false(is.null(attr(meta,"palette")))
expect_equal(attr(meta,"background"), "#0000FF")

# Text is stored with keywords in the right field, and encodings are respected
hasChunk <- function (file, type, keyword) length(grepRaw(c(charToRaw(type), charToRaw(keyword), as.raw(0)), readBin(file,"raw",file.size(file)), fixed=TRUE)) > 0
latin1Value <- iconv("caf\u00e9", "UTF-8", "latin1")
text <- c(Title="na\u00efve", Author="loder", "Schl\u00fcssel"=latin1Value)
image <- matrix(1:16, 4, 4)
writePng(image, temp, text=text)
expect_true(hasChunk(temp, "iTXt", "Title"))
expect_true(hasChunk(temp, "zTXt", "Author"))
expect_true(hasChunk(temp, "iTXt", iconv("Schl\u00fcssel","UTF-8","latin1")))
expect_equal(attr(readPng(temp),"text")[names(text)], text)
expect_equal(attr(readPng(writePng(image,temp,text=c("a","b"))),"text"), c(Comment="a",Comment="b"))
expect_equal(attr(readPng(writePng(image,temp,text=c(Number=1))),"text"), c(Number="1"))

# Invalid keywords and missing values are rejected
expect_error(writePng(image, temp, text=c("\u03a4\u03af\u03c4\u03bb\u03bf\u03c2"="x")), "Latin-1")
expect_error(writePng(image, temp, text=structure("x",names=strrep("a",80))), "79")
expect_error(writePng(image, temp, text=c(Key=NA)), "missing")

# Resolution and aspect ratio attributes may be integer, and a single DPI value is recycled
expect_equal(attr(readPng(writePng(image,temp,dpi=c(72L,72L))),"dpi"), c(72,72), tolerance=0.001)
expect_equal(attr(readPng(writePng(image,temp,dpi=300)),"dpi"), c(300,300), tolerance=0.001)
expect_equal(attr(readPng(writePng(image,temp,asp=2L)),"asp"), 2)
expect_equal(attr(readPng(writePng(image,temp,asp=1/3)),"asp"), 1/3, tolerance=1e-6)

# Invalid resolution and aspect ratio values are rejected
expect_error(writePng(image, temp, dpi=c(72,0)), "positive")
expect_error(writePng(image, temp, dpi=-72), "positive")
expect_error(writePng(image, temp, dpi=c(72,NA)), "positive")
expect_error(writePng(image, temp, dpi=c(1,2,3)), "length")
expect_error(writePng(image, temp, dpi="72"), "numeric")
expect_error(writePng(image, temp, asp=0), "positive")
expect_error(writePng(image, temp, asp=c(1,2)), "length")
expect_error(writePng(image, temp, asp=1e10), "range")

# File names and compression levels are validated
expect_error(writePng(image, character(0)), "File name")
expect_error(writePng(image, NA_character_), "File name")
expect_error(writePng(image, temp, compression=9), "Compression")
expect_error(writePng(image, temp, compression=-1), "Compression")
expect_error(writePng(image, temp, compression=4.5), "Compression")
expect_error(writePng(image, temp, compression="4"), "Compression")
expect_error(writePng(image, temp, compression=c(1,2)), "Compression")
expect_error(writePng(image, file.path(tempdir(),"nosuchdir","image.png")), "nosuchdir")

# Logical images default to a range of 0 to 1, and so are written as black and white
mask <- matrix(c(TRUE,FALSE), 4, 4)
expect_equal(c(readPng(writePng(mask, temp))[,,1]), rep(c(255L,0L), 8))
expect_equal(attr(inspectPng(temp),"bitdepth"), 1L)

# The automatic range uses only the colour channels, and the alpha channel has its own range
greyAlpha <- array(c(0,50,100,100, 0,500,1000,1000), c(2,2,2))
image <- readPng(writePng(greyAlpha, temp, alpharange=c(0,1000)))
expect_equal(c(image[,,1]), c(0L,128L,255L,255L))
expect_equal(c(image[,,dim(image)[3]]), c(0L,128L,255L,255L))
image <- readPng(writePng(greyAlpha, temp))
expect_equal(c(image[,,dim(image)[3]]), c(0L,255L,255L,255L))
expect_error(writePng(greyAlpha, temp, alpharange=c(0,Inf)), "finite")

# Metadata overrides must be named; NULL removes an attribute, and dimensions can't be overridden
image <- readPng(file.path(path, "bgwn6a08.png"))
expect_error(writePng(image, temp, "#FFFFFF"), "named")
expect_null(attr(readPng(writePng(image, temp, background=NULL)), "background"))
expect_equal(attr(image, "background"), "#FFFFFF")
expect_equal(dim(readPng(writePng(image, temp, dim=c(16L,64L,4L)))), dim(image))

# Images can be encoded in memory, and written to connections
image <- readPng(file.path(path, "basn6a08.png"))
data <- writePng(image)
expect_true(is.raw(data))
expect_identical(data[1:8], as.raw(c(0x89,0x50,0x4e,0x47,0x0d,0x0a,0x1a,0x0a)))
writePng(image, temp)
expect_identical(data, readBin(temp, "raw", file.size(temp)))
expect_identical(readPng(data), readPng(temp))
unlink(temp)
writePng(image, file(temp))
expect_identical(readBin(temp, "raw", file.size(temp)), data)
con <- rawConnection(raw(0), "wb")
expect_identical(writePng(image, con), con)
expect_identical(rawConnectionValue(con), data)
close(con)

# 16-bit images keep their precision when written, and values are quantised to 16 bits if requested
image <- readPng(file.path(path, "basn6a16.png"), bitdepth=16)
expect_identical(attr(inspectPng(writePng(image, temp)),"bitdepth"), 16L)
expect_identical(readPng(temp, bitdepth=16), image)
expect_identical(attr(inspectPng(writePng(image, temp, bitdepth=8)),"bitdepth"), 8L)
ramp <- matrix(seq(0, 1, length.out=1000), 25, 40)
expect_identical(c(readPng(writePng(ramp, temp, bitdepth=16), bitdepth=16)), as.integer(round(c(ramp) * 65535)))
expect_identical(attr(inspectPng(writePng(ramp * 255, temp, bitdepth=16, range=c(0,255))),"bitdepth"), 16L)
# Values that are representable at 8 bits are stored that way by LodePNG, without loss
expect_identical(attr(inspectPng(writePng(readPng(file.path(path,"basn0g08.png"), bitdepth=16), temp)),"bitdepth"), 8L)
expect_error(writePng(ramp, temp, bitdepth=12), "Bit depth")
expect_error(writePng(ramp, temp, bitdepth="16"), "Bit depth")

# Native rasters can be written, and round-trip exactly
native <- readPng(file.path(path, "basn6a08.png"), to="native")
expect_identical(readPng(writePng(native), to="native"), native)
expect_identical(readPng(writePng(native)), readPng(file.path(path, "basn6a08.png")))
native <- readPng(file.path(path, "basn2c08.png"), to="native")
expect_identical(attr(inspectPng(writePng(native)),"channels"), 3L)
expect_error(writePng(native, temp, bitdepth=16), "Native")
expect_error(writePng(structure(as.numeric(native), dim=dim(native), class="nativeRaster"), temp), "integer")

# Pixels with a missing value in any channel are written as fully transparent, using a colour key where possible
grey <- matrix(c(NA, seq(1, 255, length.out=399)), 20, 20)
metadata <- inspectPng(writePng(grey, temp, range=c(0,255)))
expect_identical(attr(metadata,"colkey"), "#000000")
expect_identical(attr(metadata,"channels"), 2L)
expect_stdout(print(metadata), "grey + alpha (as colour key)", fixed=TRUE)
expect_stdout(print(metadata), "uncompressed data size 400 B", fixed=TRUE)
image <- readPng(temp)
expect_identical(dim(image), c(20L,20L,2L))
expect_identical(image[1:2,1,2], c(0L,255L))
rgbImage <- array(seq(50, 250, length.out=1200), c(20,20,3))
rgbImage[5,5,2] <- NA
image <- readPng(writePng(rgbImage, temp, range=c(0,255)))
expect_identical(dim(image), c(20L,20L,4L))
expect_identical(image[5,5,], c(0L,0L,0L,0L))
expect_identical(image[5,4,4], 255L)
expect_identical(attr(readPng(temp, to="native"),"channels"), 4L)
rgbaImage <- array(255, c(2,2,4))
rgbaImage[1,2,4] <- NA
image <- readPng(writePng(rgbaImage, temp, range=c(0,255)))
# (This image only contains greys, so it may be read back with two channels rather than four)
expect_identical(c(image[1,2,]), rep(0L,dim(image)[3]))
expect_identical(c(image[2,2,]), rep(255L,dim(image)[3]))

# Colour keys are applied when reading 16-bit greyscale images, at either bit depth
grey16 <- matrix(c(NA, seq(1, 65535, length.out=399)), 20, 20)
expect_identical(attr(inspectPng(writePng(grey16, temp, range=c(0,65535), bitdepth=16)),"bitdepth"), 16L)
image <- readPng(temp, bitdepth=16)
expect_identical(c(image[1:2,1,]), c(0L,1L, 0L,65535L))
expect_identical(c(readPng(temp)[1:2,1,2]), c(0L,255L))

# Greyscale images that LodePNG stores with a palette are read back as greyscale
grey <- matrix(c(0,128,255,0,128,255), 2, 3)
expect_false(is.null(attr(inspectPng(writePng(grey, temp, range=c(0,255))),"palette")))
image <- readPng(temp)
expect_identical(dim(image), c(2L,3L,1L))
expect_identical(c(image), as.integer(c(grey)))

# Indexed images are written with their palette and indices preserved exactly, at the smallest bit depth
path <- system.file("extdata", "pngsuite", package="loder")
for (file in c("basn3p01.png","basn3p02.png","basn3p04.png","basn3p08.png"))
{
    indices <- readPng(file.path(path, file), to="indexed")
    expect_identical(readPng(writePng(indices), to="indexed"), indices, info=file)
    expect_identical(attr(inspectPng(writePng(indices)),"bitdepth"), attr(inspectPng(file.path(path,file)),"bitdepth"), info=file)
}
indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
expect_identical(readPng(writePng(indices, interlace=TRUE), to="indexed"), indices)
# Duplicate palette entries are kept
expect_identical(c(readPng(writePng(indexPng(matrix(1:4,2,2), palette=c("red","red","blue","blue"))), to="indexed")), 1:4)

# Palettes may use any colour specification, including transparency, and the background must be in the palette
palette <- c("red", "#00FF0080", "blue")
indices <- matrix(c(1,2,3,1,1,2), 2, 3)
image <- readPng(writePng(indexPng(indices, palette), background="blue"), to="indexed")
expect_identical(c(image), as.integer(c(indices)))
expect_identical(attr(image,"palette"), c("#FF0000FF","#00FF0080","#0000FFFF"))
expect_identical(attr(image,"background"), "#0000FF")
expect_identical(c(readPng(writePng(indexPng(indices, palette)))[2,1,]), c(0L,255L,0L,128L))
expect_warning(data <- writePng(indexPng(indices, palette), background="white"), "not in the palette")
expect_null(attr(readPng(data),"background"))

# Only indexed images may have a palette, and invalid ones are rejected by the C code too
expect_error(writePng(indices, palette=palette), "Only indexed images")
expect_error(writePng(structure(indices, palette=palette)), "Only indexed images")
expect_error(writePng(structure(indices*2, palette=palette, class=c("indexed","loder"))), "between 1 and the palette size")
expect_error(writePng(structure(indices, class=c("indexed","loder"))), "must have a palette")
expect_error(writePng(structure(array(1,c(2,2,2)), palette=palette, class=c("indexed","loder"))), "single channel")

# All filter strategies give valid files with the same contents
for (filter in c("minsum","entropy","brute","none"))
    expect_identical(readPng(writePng(images[[1]], filter=filter))[], images[[1]][])
expect_true(length(writePng(images[[1]], filter="none")) > length(writePng(images[[1]])))
expect_error(writePng(images[[1]], filter="best"))

# Text can be stored uncompressed, in tEXt chunks for ASCII and uncompressed iTXt chunks otherwise
writePng(images[[1]], temp, text=c(Title="Título", Author="Someone"), compressText=FALSE)
expect_true(hasChunk(temp, "tEXt", "Author"))
expect_true(hasChunk(temp, "iTXt", "Title"))
expect_false(hasChunk(temp, "zTXt", "Author"))
expect_identical(attr(readPng(temp),"text")[c("Title","Author")], c(Title="Título", Author="Someone"))
