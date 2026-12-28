test_that("copyTif works", {
  dir <- withr::local_tempdir("copyTif")
  from <- system.file("ex/elev.tif", package = "terra")
  to <- file.path(dir, "elev.tif")
  expect_no_error(copyTif(from, to))
  expect_true(file.exists(to))
})

test_that("copyTif handles paths containing regex metacharacters", {
  # Regression test: copyTif() builds the destination paths for a TIFF's
  # sidecar files by gsub()-ing the source path's prefix for the
  # destination's, using the paths themselves as the gsub pattern and
  # replacement. Without fixed = TRUE any regex metacharacter in the path
  # (e.g. parentheses, or the double backslash of a UNC path) corrupts the
  # result instead of being treated as a literal character.
  dir <- withr::local_tempdir("copyTif (test)")
  from <- system.file("extdata/class_example.tif", package = "rasterPrep")
  to <- file.path(dir, "class_example.tif")
  aux.to <- paste0(to, ".aux.xml")

  expect_no_error(copyTif(from, to))
  expect_true(file.exists(to))
  expect_true(file.exists(aux.to))
})
