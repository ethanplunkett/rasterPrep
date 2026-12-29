test_that("makeReference works", {

  dir <- withr::local_tempdir("makeReference")
  shp <- system.file("ex/lux.shp", package = "terra")
  ref <- file.path(dir, "ref.tif")
  expect_no_error(makeReference(shp, destination = ref, cellsize = 0.009))
  expect_true(file.exists(ref))
  info <- sf::gdal_utils(source = ref, quiet = TRUE)

  r <- terra::rast(ref)
  # Round before snapshotting: the raw extent can differ from GDAL version
  # to GDAL version by floating-point noise far below any meaningful
  # precision (e.g. 6.534 vs 6.5339999999999998).
  expect_snapshot(round(terra::ext(r), 6))
  expect_equal(terra::xres(r), 0.009)
  expect_equal(terra::yres(r), 0.009)
  expect_equal(as.numeric(unique(terra::values(r))), c(NA, 1)) # only 1 and NA

  # This tests that the extent values are all integer multiples of the cellsize
  expect_equal(as.numeric(as.vector(terra::ext(r))) %% terra::xres(r),
               rep(0, 4))

  if (FALSE)
    terra::plot(r)
})
