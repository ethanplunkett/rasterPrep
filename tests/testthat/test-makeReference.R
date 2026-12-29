test_that("makeReference works", {

  dir <- withr::local_tempdir("makeReference")
  shp <- system.file("ex/lux.shp", package = "terra")
  ref <- file.path(dir, "ref.tif")
  expect_no_error(makeReference(shp, destination = ref, cellsize = 0.009))
  expect_true(file.exists(ref))
  info <- sf::gdal_utils(source = ref, quiet = TRUE)

  r <- terra::rast(ref)
  # Compare rounded values directly rather than snapshotting the printed
  # extent: the raw extent can differ from GDAL version to GDAL version by
  # floating-point noise far below any meaningful precision, and round()
  # doesn't reliably land on the same bit pattern as a literal like 6.534,
  # so terra's full-precision print would still show the noise.
  expect_equal(round(as.vector(terra::ext(r)), 6),
               c(xmin = 5.742, xmax = 6.534, ymin = 49.446, ymax = 50.184))
  expect_equal(terra::xres(r), 0.009)
  expect_equal(terra::yres(r), 0.009)
  expect_equal(as.numeric(unique(terra::values(r))), c(NA, 1)) # only 1 and NA

  # This tests that the extent values are all integer multiples of the cellsize
  expect_equal(as.numeric(as.vector(terra::ext(r))) %% terra::xres(r),
               rep(0, 4))

  if (FALSE)
    terra::plot(r)
})
