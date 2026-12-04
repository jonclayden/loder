path <- system.file("extdata", "pngsuite", package="loder")
image <- readPng(file.path(path, "basn6a08.png"))

expect_inherits(image, "loder")
expect_equal(dim(image), c(32L,32L,4L))
expect_equal(attr(image,"range"), c(0L,255L))
expect_equal(attr(image,"alpharange"), c(0L,255L))
expect_null(attr(readPng(file.path(path,"basn0g08.png")),"alpharange"))

# The inspectPng function and associated print method
metadata <- inspectPng(file.path(path, "basn6a08.png"))
expect_inherits(metadata, "lodermeta")
expect_identical(attr(metadata,"bitdepth"), 8L)
expect_equal(attr(metadata,"filesize"), 184)
expect_false(attr(metadata,"interlaced"))
expect_stdout(print(metadata), "file size is 184 B")
expect_identical(attr(inspectPng(file.path(path,"basn3p04.png")),"palette"), 15L)

expect_equal(attr(readPng(file.path(path,"bgwn6a08.png")),"background"), "#FFFFFF")
expect_equal(attr(readPng(file.path(path,"cdfn2c08.png")),"asp"), 4)

image <- readPng(file.path(path, "cdun2c08.png"))
expect_equal(attr(image,"dpi"), c(25.4,25.4))
expect_equal(attr(image,"pixdim"), c(1,1))
expect_equal(attr(image,"pixunits"), "mm")

# Reading text chunks
image <- readPng(file.path(path, "ct1n0g04.png"))
expect_equal(attr(image,"text")["Title"], c(Title="PngSuite"))
image <- readPng(file.path(path, "ctzn0g04.png"))
expect_equal(attr(image,"text")["Title"], c(Title="PngSuite"))
image <- readPng(file.path(path, "ctgn0g04.png"))
expect_true(any(Encoding(attr(image,"text")) == "UTF-8"))
# iTXt chunks are named with their (English) keywords, not their translated keywords
expect_equal(names(attr(image,"text")), c("Title","Author","Copyright","Description","Software","Disclaimer"))

# tEXt chunks are Latin-1 encoded
text <- attr(readPng("latin1-text.png"), "text")
expect_equal(text, c(Title="Caf\u00e9 na\u00efve"))
expect_equal(Encoding(text), "latin1")

# Invalid (zero) pHYs values are ignored rather than producing infinite values
expect_null(attr(readPng("zero-phys.png"), "asp"))

# Uncompressed size for palette images is based on the stored indices, and the print method returns invisibly
metadata <- inspectPng(file.path(path, "basn3p04.png"))
expect_stdout(print(metadata), "4-bit palette indices (uncompressed data size 512 B", fixed=TRUE)
output <- capture.output(result <- withVisible(print(metadata)))
expect_identical(result$value, metadata)
expect_false(result$visible)

# Pixel dimensions and resolution are printed in array order (height x width), like the image dimensions
temp <- tempfile()
metadata <- inspectPng(writePng(readPng(file.path(path,"basn0g08.png")), temp, dpi=c(25.4,50.8)))
expect_equal(attr(metadata,"dpi"), c(25.4,50.8))
expect_stdout(print(metadata), "Pixel dimensions are 0.5 x 1 mm (50.8 x 25.4 dpi)", fixed=TRUE)
