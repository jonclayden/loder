path <- system.file("extdata", "pngsuite", package="loder")
image <- readPng(file.path(path, "basn6a08.png"))
image <- structure(image, dpi=c(72,72), text=c(Title="Test"))

# Spatial subsets keep the class and metadata
part <- image[1:10, 5:20, ]
expect_inherits(part, "loder")
expect_identical(dim(part), c(10L,16L,4L))
expect_identical(attr(part,"range"), attr(image,"range"))
expect_identical(attr(part,"alpharange"), attr(image,"alpharange"))
expect_identical(attr(part,"dpi"), c(72,72))
expect_identical(attr(part,"text"), c(Title="Test"))
expect_identical(c(unclass(part)), c(unclass(image)[1:10,5:20,]))
expect_inherits(image[1:10, 5:20, 1:4], "loder")
expect_inherits(image[1:10, 5:20, c(TRUE,TRUE,TRUE,TRUE)], "loder")
expect_inherits(image[-1, , ], "loder")
expect_stdout(print(part), "10 x 16 pixels, RGB + alpha", fixed=TRUE)

# Subsetting or reordering channels, indexing elements or dropping rows or columns gives plain data
expect_false(inherits(image[, , 1:3], "loder"))
expect_null(attr(image[, , 1:3], "range"))
expect_false(inherits(image[, , 4:1], "loder"))
expect_false(inherits(image[, , 1], "loder"))
expect_false(inherits(image[1, , ], "loder"))
expect_identical(image[16, 16, ], c(32L,255L,4L,123L))
expect_null(attributes(image[1:5]))
expect_inherits(image[1, , , drop=FALSE], "loder")

# Single-channel images can drop their channel dimension
grey3 <- readPng(file.path(path, "basn0g08.png"))
grey <- structure(matrix(unclass(grey3), 32L, 32L), class=class(grey3), range=c(0L,255L))
expect_inherits(grey[1:5, 1:5], "loder")
expect_inherits(grey3[1:5, 1:5, ], "loder")
expect_identical(dim(grey3[1:5, 1:5, ]), c(5L,5L))
expect_identical(dim(grey3[1:5, 1:5, , drop=FALSE]), c(5L,5L,1L))
expect_false(inherits(grey3[1, 1:5, ], "loder"))

# Indexed images keep their palette, and can be written
indices <- readPng(file.path(path, "basn3p04.png"), to="indexed")
part <- indices[1:16, 1:16]
expect_true(isIndexed(part))
expect_identical(attr(part,"palette"), attr(indices,"palette"))
expect_identical(readPng(writePng(part), to="indexed")[], indices[1:16, 1:16][])

# Whole-object subsetting is unchanged
expect_identical(image[], image)
expect_identical(image[,,], image)

# Subassignment keeps metadata
image[1:2, 1:2, ] <- 0L
expect_inherits(image, "loder")
expect_identical(attr(image,"dpi"), c(72,72))
