# The base64 encoder matches the RFC 4648 test vectors, including padding and the high-bit characters
encode <- function (string) .Call(loder:::C_base64_encode, charToRaw(string), "")
expect_equal(sapply(c("","f","fo","foo","foob","fooba","foobar"), encode, USE.NAMES=FALSE),
             c("","Zg==","Zm8=","Zm9v","Zm9vYg==","Zm9vYmE=","Zm9vYmFy"))
expect_equal(.Call(loder:::C_base64_encode, as.raw(c(0xfb,0xef,0xbe,0xff,0xff)), ""), "++++//8=")

# Data URIs can be created from images, raw PNG data and files, consistently
path <- system.file("extdata", "pngsuite", package="loder")
file <- file.path(path, "basn6a08.png")
data <- readBin(file, "raw", file.size(file))
uri <- pngDataUri(file)
expect_true(startsWith(uri, "data:image/png;base64,iVBORw0KGgo"))
expect_equal(nchar(uri), 22 + 4 * ceiling(length(data) / 3))
expect_identical(pngDataUri(data), uri)
image <- readPng(file)
expect_identical(pngDataUri(image, compression=6L), pngDataUri(writePng(image, compression=6L)))

# Non-PNG data and missing files are rejected
expect_error(pngDataUri(charToRaw("not a PNG file")), "PNG format")
expect_error(pngDataUri(file.path(tempdir(), "nosuchfile.png")), "does not exist")
