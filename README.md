

[![CRAN version](http://www.r-pkg.org/badges/version/loder)](https://cran.r-project.org/package=loder) [![CI](https://github.com/jonclayden/loder/actions/workflows/ci.yaml/badge.svg)](https://github.com/jonclayden/loder/actions/workflows/ci.yaml) [![codecov](https://codecov.io/gh/jonclayden/loder/branch/master/graph/badge.svg)](https://app.codecov.io/gh/jonclayden/loder) [![status](https://tinyverse.netlify.app/badge/loder)](https://cran.r-project.org/package=loder)

# Simple, dependency-free access to PNG images

The `loder` package provides functions for easily reading from PNG image files and writing to them. It functions in a very similar way to Simon Urbanek's venerable [`png` package](https://github.com/s-u/png), but unlike that package it does not require external `libpng` and `zlib` libraries to be installed. Instead, `loder` includes Lode Vandevenne's compact LodePNG library, which provides self-contained PNG read and write functionality.

## Installation

The package may be installed from [CRAN](https://cran.r-project.org/package=loder) using the standard command


``` r
install.packages("loder")
```

Alternatively, the latest development version can be installed directly from GitHub using the `remotes` package, viz.


``` r
## install.packages("remotes")
remotes::install_github("jonclayden/loder")
```

## Reading and writing files

The `readPng` function is used to read PNG images. It returns an array of class `loder` with three dimensions representing rows, columns and channels. Greyscale images have one channel, grey/alpha images have two, red/green/blue (RGB) images have three, and red/green/blue/alpha images have four. Values are on an 8-bit scale, from 0 to 255, unless 16-bit precision is requested with the `bitdepth` argument.


``` r
library(loder)
path <- system.file("extdata", "pngsuite", "basn6a08.png", package="loder")
image <- readPng(path)
dim(image)
## [1] 32 32  4
```

Metadata including background colour, aspect ratio and pixel size or image resolution are available through attributes, if they are stored in the file.


``` r
path <- system.file("extdata", "pngsuite", "cdfn2c08.png", package="loder")
attributes(readPng(path))
## $dim
## [1] 32  8  3
## 
## $class
## [1] "loder" "array"
## 
## $range
## [1]   0 255
## 
## $bitdepth
## [1] 8
## 
## $sigbits
## [1] 4 4 4
## 
## $asp
## [1] 4
```

The `display` function from the [`mmand` package](https://github.com/jonclayden/mmand) respects these attributes, and can be used to view the image on an R graphics device.


``` r
## install.packages("mmand")
mmand::display(image)
```

![plot of chunk unnamed-chunk-6](tools/figures/unnamed-chunk-6-1.png)

Metadata alone may be read using the `inspectPng` function, which also gives information about the compression level achieved. This doesn't read the pixel data, so it is fast even for large files.


``` r
inspectPng(path)
## PNG file: /private/tmp/claude-501/s/890431795599/scratchpad/lib/loder/extdata/pngsuite/cdfn2c08.png
## - 32 x 8 pixels, RGB
## - 8-bit samples (uncompressed data size 768 B; file size is 404 B)
## - Aspect ratio is 4 : 1
## - Significant bits per channel: 4, 4, 4
```

To summarise many files at once, the `scanPng` function finds all PNG files among a set of files and directories, and returns a data frame with one row per file.


``` r
info <- scanPng(system.file("extdata", "pngsuite", package="loder"))
head(info[,c("width","height","channels","bitdepth","indexed","chunks")])
##   width height channels bitdepth indexed chunks
## 1    32     32        4        8   FALSE   gAMA
## 2    32     32        1        1   FALSE   gAMA
## 3    32     32        1        2   FALSE   gAMA
## 4    32     32        1        4   FALSE   gAMA
## 5    32     32        1        8   FALSE   gAMA
## 6    32     32        1       16   FALSE   gAMA
```

Image data can be written back to a file using the `writePng` function. The theoretical numerical range of the pixel intensities (i.e., the black and white points) can be set using the `range` attribute or an argument of the same name.


``` r
writePng(image, tempfile(), range=c(0,200))
```

This will rescale the image intensities, and clip any values outside the specified range to the appropriate extreme. Missing values are written as transparent.

## Other image forms

As well as standard arrays, `readPng` can return an image in two other forms, chosen with its `to` argument. Alternatively, `to="asis"` reads each file in the form closest to the way it is stored.

- **Indexed images** store a palette of up to 256 colours, and an index into it for each pixel, which is how many PNG files store their data. Reading these preserves the palette and indices exactly, and they can also be created from arrays, or converted back, using the `indexPng` and `unindexPng` functions.
- **Native rasters** are R's own internal format for bitmap images, which can be drawn efficiently using `rasterImage` or `grid.raster`.


``` r
path <- system.file("extdata", "pngsuite", "basn3p04.png", package="loder")
indices <- readPng(path, to="indexed")
indices
## PNG image array: 32 x 32 pixels, indexed (palette of 15 colours)
attr(indices, "palette")
##  [1] "#2200FF" "#00FFFF" "#8800FF" "#22FF00" "#0099FF" "#FF6600" "#DD00FF"
##  [8] "#77FF00" "#FF0000" "#00FF99" "#DDFF00" "#FF00BB" "#FFBB00" "#0044FF"
## [15] "#00FF44"
```

Both forms can be written back to file using `writePng`, and the `as.raster` method converts any of the package's images to a standard R raster object.

## Data in memory

PNG data can be read from a raw vector or a connection as well as a file, and `writePng` returns the encoded data as a raw vector if no file is given. The `pngDataUri` function goes one step further, encoding an image as a data URI that can be embedded directly into HTML or Markdown.


``` r
data <- writePng(image)
data[1:8]
## [1] 89 50 4e 47 0d 0a 1a 0a
substr(pngDataUri(data), 1, 40)
## [1] "data:image/png;base64,iVBORw0KGgoAAAANSU"
```
