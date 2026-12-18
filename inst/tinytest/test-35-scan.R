path <- system.file("extdata", "pngsuite", package="loder")

# Make a directory with some PNG files, a non-PNG file and a subdirectory
dir <- tempfile()
dir.create(file.path(dir, "sub"), recursive=TRUE)
file.copy(file.path(path, c("basn3p04.png","cdfn2c08.png","ctzn0g04.png")), dir)
file.copy(file.path(path, "basn6a08.png"), file.path(dir, "sub", "image.dat"))
writeLines("not a PNG", file.path(dir, "notes.png"))
writePng(matrix(1:16, 4, 4), file.path(dir, "sub", "written.png"), time=as.POSIXct("2024-01-02 03:04:05", tz="UTC"), background="red", text="hello")

# Non-PNG files and subdirectories are skipped, unless searching recursively, and PNGs are found by content
info <- scanPng(dir)
expect_inherits(info, "data.frame")
expect_identical(sort(basename(info$file)), c("basn3p04.png","cdfn2c08.png","ctzn0g04.png"))
info <- scanPng(dir, recursive=TRUE)
expect_identical(sort(basename(info$file)), c("basn3p04.png","cdfn2c08.png","ctzn0g04.png","image.dat","written.png"))
expect_identical(names(info), c("file","width","height","channels","bitdepth","indexed","interlaced","filesize","xdpi","ydpi","background","time","text","chunks"))

# Values match inspectPng()
row <- info[basename(info$file) == "basn3p04.png",]
expect_identical(row$width, 32L)
expect_identical(row$bitdepth, 4L)
expect_true(row$indexed)
expect_identical(row$filesize, file.size(file.path(path, "basn3p04.png")))
expect_identical(row$chunks, "gAMA,sBIT")
row <- info[basename(info$file) == "ctzn0g04.png",]
expect_identical(row$text, 6L)
expect_identical(row$chunks, "gAMA")
row <- info[basename(info$file) == "written.png",]
expect_identical(row$background, "#FF0000")
expect_equal(row$time, as.POSIXct("2024-01-02 03:04:05", tz="UTC"))
expect_identical(row$chunks, "")
expect_true(is.na(info$time[basename(info$file) == "basn3p04.png"]))
expect_true(is.na(info$xdpi[basename(info$file) == "basn3p04.png"]))
expect_equal(info$xdpi[basename(info$file) == "cdfn2c08.png"], NA_real_)

# Files can be given directly, and damaged files are dropped with a warning
info <- suppressWarnings(scanPng(file.path(path, c("basn0g01.png","xc1n0g08.png","xs1n0g01.png"))))
expect_identical(basename(info$file), "basn0g01.png")
expect_warning(scanPng(file.path(path, c("basn0g01.png","xc1n0g08.png"))), "could not be read")
expect_warning(scanPng(file.path(dir, "missing.png")), "do not exist")
expect_identical(nrow(suppressWarnings(scanPng(file.path(dir, "missing.png")))), 0L)
expect_identical(nrow(scanPng(file.path(dir, "notes.png"))), 0L)
expect_error(scanPng(NA_character_), "character vector")

# The chunks attribute of inspectPng() collapses runs, and metadata reading skips the image data
expect_identical(attr(inspectPng(file.path(path, "basn3p04.png")), "chunks"), c("IHDR","gAMA","sBIT","PLTE","IDAT","IEND"))
data <- writePng(matrix(1:400, 20, 20))
truncated <- tempfile()
writeBin(data[seq_len(length(data) - 30L)], truncated)
expect_error(inspectPng(truncated), "end of file")
expect_identical(attr(inspectPng(truncated, recover=TRUE), "chunks"), c("IHDR","IDAT"))

unlink(c(dir, truncated), recursive=TRUE)
