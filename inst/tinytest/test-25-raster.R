# Conversion to raster objects respects the range and alpha range
path <- system.file("extdata", "pngsuite", package="loder")
image <- readPng(file.path(path, "basn6a08.png"))
raster <- as.raster(image)
expect_inherits(raster, "raster")
expect_identical(dim(raster), dim(image)[1:2])
# Raster objects store pixels row by row, so we convert back to a matrix for comparisons
expect_identical(as.matrix(raster)[3,7], do.call(rgb, c(as.list(image[3,7,]), list(maxColorValue=255))))
image16 <- readPng(file.path(path, "basn6a16.png"), bitdepth=16)
expect_identical(as.matrix(as.raster(image16))[3,7], do.call(rgb, c(as.list(image16[3,7,]), list(maxColorValue=65535))))

colours <- function (x) c(as.matrix(as.raster(x)))

# Grey images, other ranges and plain arrays, with the same defaults as writePng()
grey <- structure(matrix(c(0,50,100,NA), 2, 2), class="loder")
expect_identical(colours(grey), c("#000000","#808080","#FFFFFF",NA))
expect_identical(colours(structure(grey, range=c(0,50))), c("#000000","#FFFFFF","#FFFFFF",NA))
greyAlpha <- structure(array(c(0,50,100,100, 0,500,1000,1000), c(2,2,2)), class="loder", alpharange=c(0,1000))
expect_identical(colours(greyAlpha)[1:2], c("#00000000","#80808080"))
expect_identical(colours(structure(matrix(c(TRUE,FALSE),2,2), class="loder")), c("#FFFFFF","#000000","#FFFFFF","#000000"))

# The result matches what writePng() produces
image <- readPng(file.path(path, "basn2c08.png"))
expect_identical(colours(image), colours(readPng(writePng(image))))

# Pixels with a missing value in any channel, including alpha, are transparent (NA)
rgbImage <- structure(array(c(0,NA,100,100, 0,50,100,100, 0,50,100,NA), c(2,2,3)), class="loder")
expect_identical(colours(rgbImage), c("#000000",NA,"#FFFFFF",NA))
greyAlpha[2,1,2] <- NA
expect_identical(colours(greyAlpha)[1:2], c("#00000000",NA))
