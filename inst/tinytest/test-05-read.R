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
expect_equal(readPng(file.path(path,"basn3p01.png"))[16,16,], c(238L,255L,34L,255L))
expect_equal(readPng(file.path(path,"basn3p02.png"))[16,16,], c(0L,0L,255L,255L))
expect_equal(readPng(file.path(path,"basn3p04.png"))[16,16,], c(0L,255L,68L,255L))
expect_equal(readPng(file.path(path,"basn3p08.png"))[16,16,], c(123L,254L,0L,255L))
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
