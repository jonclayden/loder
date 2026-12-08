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

# Significant bits are given per channel of the result, limited to its bit depth
expect_identical(attr(readPng(file.path(path, "cdfn2c08.png")), "sigbits"), c(4L,4L,4L))
expect_identical(attr(readPng(file.path(path, "basn3p04.png"), to="indexed"), "sigbits"), c(4L,4L,4L))
expect_identical(attr(readPng(file.path(path, "basn3p04.png"), to="native"), "sigbits"), c(4L,4L,4L,8L))
expect_identical(attr(inspectPng(file.path(path, "basn3p02.png")), "sigbits"), c(1L,1L,1L))
expect_null(attr(readPng(file.path(path, "basn0g08.png")), "sigbits"))
expect_stdout(print(inspectPng(file.path(path, "cdfn2c08.png"))), "Significant bits per channel: 4, 4, 4", fixed=TRUE)

# Significant bits are written and read back, and the data can be rescaled to recover the original values
set.seed(1)
values <- matrix(sample(0:4095, 100, replace=TRUE), 10, 10)
image <- readPng(writePng(values, range=c(0,4095), bitdepth=16, sigbits=12), bitdepth=NA)
expect_identical(attr(image, "sigbits"), 12L)
expect_identical(c(image[] %/% 16L), c(values))
expect_identical(attr(readPng(writePng(values, range=c(0,4095), bitdepth=16, sigbits=12)), "sigbits"), 8L)
rgb <- array(sample(0:255, 300, replace=TRUE), c(10,10,3))
expect_identical(attr(inspectPng(writePng(rgb, range=c(0,255), sigbits=c(5,6,5))), "sigbits"), c(5L,6L,5L))
expect_identical(attr(inspectPng(writePng(rgb, range=c(0,255), sigbits=7)), "sigbits"), c(7L,7L,7L))

# A non-grey background forces a greyscale image with significant bits to be stored as RGB
metadata <- inspectPng(writePng(values, range=c(0,4095), bitdepth=16, sigbits=12, background="red"))
expect_identical(attr(metadata, "channels"), 3L)
expect_identical(attr(metadata, "sigbits"), c(12L,12L,12L))
expect_identical(attr(metadata, "background"), "#FF0000")

# An alpha channel added for missing values uses the full bit depth
missing <- values
missing[1] <- NA
expect_identical(attr(readPng(writePng(missing, range=c(0,4095), bitdepth=16, sigbits=12), bitdepth=NA), "sigbits"), c(12L,16L))

# Indexed images have one value per palette component, which is preserved by (un)indexing
indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
expect_identical(attr(readPng(writePng(indices), to="indexed"), "sigbits"), c(4L,4L,4L))
expect_identical(attr(inspectPng(writePng(indices, sigbits=c(3,3,2))), "sigbits"), c(3L,3L,2L))
expect_identical(attr(unindexPng(indices), "sigbits"), c(4L,4L,4L))
expect_identical(attr(indexPng(readPng(file.path(path, "cdfn2c08.png"))), "sigbits"), c(4L,4L,4L))

expect_error(writePng(rgb, sigbits=c(5,6)), "one per channel")
expect_error(writePng(rgb, sigbits=9), "between 1 and 8")
expect_error(writePng(rgb, sigbits=0), "between 1 and 8")
expect_error(writePng(rgb, sigbits=NA_integer_), "between 1 and 8")
expect_error(writePng(rgb, sigbits="5"), "one per channel")

# Modification times are stored in UTC, to the second
time <- as.POSIXct("2024-02-29 23:59:30", tz="America/New_York")
image <- readPng(writePng(values, time=time))
expect_inherits(attr(image, "time"), "POSIXct")
expect_identical(attr(attr(image, "time"), "tzone"), "UTC")
expect_equal(as.numeric(attr(image, "time")), as.numeric(time))
expect_null(attr(readPng(writePng(image)), "time"))
expect_equal(attr(readPng(writePng(image, time=attr(image,"time"))), "time"), attr(image, "time"))
expect_equal(as.numeric(attr(readPng(writePng(values, time=as.Date("1999-12-31"))), "time")), as.numeric(as.POSIXct("1999-12-31", tz="UTC")))
expect_equal(as.numeric(attr(readPng(writePng(values, time=as.POSIXlt("1960-06-01 12:00:00.9", tz="UTC"))), "time")), as.numeric(as.POSIXct("1960-06-01 12:00:00", tz="UTC")))
expect_stdout(print(inspectPng(writePng(values, time=time))), "Last modified 2024-03-01 04:59:30 UTC", fixed=TRUE)
expect_error(writePng(values, time="2024-01-01"), "date-time")
expect_error(writePng(values, time=as.POSIXct(NA)), "date-time")
expect_error(writePng(values, time=as.Date(-800000)), "out of range")
