This file documents the significant user-visible changes in each release of the `loder` R package.

## loder 1.0.0

This is a major update, which substantially extends the package's capabilities. A few changes to existing behaviour, listed separately below, may affect existing code.

### New features

- PNG data can now be read from and written to raw vectors and connections, as well as files. `writePng()` returns the encoded data as a raw vector if no `file` is given, which is now the default.
- The new `pngDataUri()` function encodes an image as a base64 data URI, for embedding in HTML, Markdown or SVG.
- Images can be read and written with 16-bit precision. The new `bitdepth` argument to `readPng()` and the attribute of the same name control this.
- The new `to` argument to `readPng()` chooses the form of the result: an array (the default), an indexed image, a native raster, or whichever of an indexed image or array is closest to the form stored in the file. Native rasters, including those from `dev.capture()`, can also be written.
- Indexed images, of class `"indexed"`, hold palette indices and a palette. They are read and written exactly, and can be created and converted with the new `indexPng()` and `unindexPng()` functions. `isIndexed()` tests for them, and also works on the result of `inspectPng()`.
- There is a new `as.raster()` method for images, which applies their intensity range and treats missing values as transparent.
- Subsetting an image spatially, as in `image[1:10,1:10,]`, now keeps its class and metadata.
- The new `scanPng()` function summarises the PNG files among any number of files and directories as a data frame.
- `inspectPng()` no longer reads the image data from files, which makes it much faster for large images. It also reports the chunks present in the file, and any transparent colour key.
- The new `alpharange` attribute sets the scale of the alpha channel independently of the `range` attribute, which sets the intensity window.
- Significant bits and modification times are now read and written, through the `sigbits` and `time` attributes.
- Greyscale and RGB images with a transparent colour key are now read with an alpha channel.
- `readPng()` and `inspectPng()` gain a `recover` argument, to attempt to read damaged files.
- `writePng()` gains `filter` and `compressText` arguments, to control the filter strategy and whether text chunks are compressed.
- Background colours can now be given in any form that R accepts, such as `"white"`.
- The LodePNG library has been updated to version 20261102.

### Changes to existing behaviour

- Palette images are now read with as few channels as their palette needs, rather than always as RGBA.
- Pixels with missing values are now written as fully transparent, with an alpha channel added if necessary, rather than as zero.
- Logical images are now written in black and white, i.e. with a default range of 0 to 1.
- An automatically chosen intensity range is now based on the colour channels only, and for images read by `readPng()`, the `range` attribute no longer affects the alpha channel.
- The modification time of an image is only written by `writePng()` if given explicitly, since the image may have changed since it was read.
- Invalid image dimensions, metadata values, text keywords and compression levels now produce errors, rather than being silently ignored or causing undefined behaviour.

### Bug fixes

- Memory is no longer leaked if an error occurs while reading or writing.
- Background colours are now read correctly from palette, low bit depth and 16-bit images, and black backgrounds are no longer dropped when writing.
- Text chunks are now read with their keywords as names, and stored with the encodings that the PNG standard requires, so non-ASCII text is handled correctly.
- Single `dpi` values, and integer `dpi` and `asp` values, are now handled correctly.
- Images with a flat intensity range or missing values are now written consistently, and file names containing non-ASCII characters are handled more reliably.
- `print()` methods now return their argument invisibly, and report uncompressed sizes correctly for palette and low bit depth images.

## loder 0.2.1

- The LodePNG library has been updated to version 20221108.
- The package no longer calls the `sprintf` C function, which produces a warning on some platforms.
- Other small warnings and notes have been addressed.

## loder 0.2.0

- The new `inspectPng` function can be used to obtain details of a PNG file without obtaining the pixel data.
- There is now a `print` method for objects of class "loder".
- The `writePng` function now supports writing interlaced files, and offers different compression levels.
- Text chunks are now read from and written to PNG files.
- The LodePNG library has been updated.

## loder 0.1.2

- The package should now compile against versions of R prior to 3.3.0.
- Some low-level memory protection and undefined behaviour warnings have been resolved.

## loder 0.1.1

- File arguments to `readPng` and `writePng` are now passed through `path.expand`, so that paths containing a tilde (`~`) will be handled properly.

## loder 0.1.0

- First public release.
