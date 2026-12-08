path <- system.file("extdata", "pngsuite", package="loder")

# Indexed images can be created from indices and a palette, which is standardised
indices <- indexPng(matrix(c(1,2,2,3), 2, 2), palette=c("red","white","blue"))
expect_true(isIndexed(indices))
expect_identical(class(indices), c("indexed","loder"))
expect_identical(attr(indices,"palette"), c("#FF0000","#FFFFFF","#0000FF"))
expect_identical(c(unclass(indices)), c(1L,2L,2L,3L))
expect_identical(indexPng(indices), indices)
expect_error(indexPng(matrix(c(1,2,2,4), 2, 2), palette=c("red","white","blue")), "palette size")
expect_error(indexPng(matrix(c(1,2,2,1.5), 2, 2), palette=c("red","white","blue")), "whole numbers")
expect_error(indexPng(matrix(c(1,2,2,NA), 2, 2), palette=c("red","white","blue")), "whole numbers")
expect_error(indexPng(array(1, c(2,2,2)), palette="red"), "single channel")
expect_error(indexPng(matrix(1,2,2), palette=rep("red",257)), "256")
expect_error(indexPng(matrix(1,2,2), palette=c("red",NA)), "non-missing")
expect_error(indexPng(matrix(1,2,2), palette="notacolour"), "Invalid palette")

# Unindexing uses as few channels as the palette needs, and keeps other metadata
image <- unindexPng(structure(indices, dpi=c(72,72)))
expect_inherits(image, "loder")
expect_false(isIndexed(image))
expect_identical(dim(image), c(2L,2L,3L))
expect_identical(image[2,1,], c(255L,255L,255L))
expect_identical(attr(image,"range"), c(0L,255L))
expect_null(attr(image,"alpharange"))
expect_identical(attr(image,"dpi"), c(72,72))
expect_null(attr(image,"palette"))
expect_identical(dim(unindexPng(indexPng(matrix(1:2,1,2), palette=c("black","grey50")))), c(1L,2L,1L))
image <- unindexPng(indexPng(matrix(1:2,1,2), palette=c("red","#0000FF80")))
expect_identical(c(image[1,2,]), c(0L,0L,255L,128L))
expect_identical(attr(image,"alpharange"), c(0L,255L))
expect_error(unindexPng(matrix(1,2,2)), "not indexed")

# Indexing an image array finds its distinct colours, consistently with writePng(), and unindexing reverses it
image <- readPng(file.path(path, "basn3p04.png"))
indices <- indexPng(image)
expect_identical(length(attr(indices,"palette")), length(unique(as.vector(as.raster(image)))))
expect_identical(unclass(unindexPng(indices))[], unclass(image)[])
expect_identical(as.matrix(as.raster(indices)), as.matrix(as.raster(image)))
expect_null(attr(indices,"range"))
# Missing values become a transparent palette entry
indices <- indexPng(matrix(c(0,1,NA,1), 2, 2))
expect_identical(attr(indices,"palette"), c("#000000FF","#FFFFFFFF","#00000000"))
expect_identical(c(unclass(indices)), c(1L,2L,3L,2L))
# (A single channel can't have more than 256 levels after quantisation, but this has 300 distinct colours)
expect_error(indexPng(structure(array(c(rep(0:14*18, 20), rep(0:19*13, each=15), rep(0,300)), c(15,20,3)), range=c(0,255))), "256")
expect_error(indexPng(readPng(file.path(path, "basn6a08.png"), to="native")), "Native")

# The print method identifies indexed images
expect_stdout(print(indices), "indexed (palette of 3 colours)", fixed=TRUE)

# isIndexed() also works on file metadata, indicating whether the file stores a palette image
expect_true(isIndexed(inspectPng(file.path(path, "basn3p04.png"))))
expect_false(isIndexed(inspectPng(file.path(path, "basn2c08.png"))))
expect_true(isIndexed(inspectPng(writePng(indices))))
