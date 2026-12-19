mk <- function(vals, nlyrs = 1) {
  terra::rast(nrows = 2, ncols = 2, nlyrs = nlyrs, vals = vals,
              crs = "EPSG:4326", ext = c(0, 1, 0, 1))
}

test_that("gfm_clean sets excluded pixels to NA", {
  f <- mk(c(1, 1, 0, 0)); ex <- mk(c(1, 0, 0, 0))
  out <- gfm_clean(f, exclusion = ex)
  expect_equal(as.vector(terra::values(out)), c(NA, 1, 0, 0))
})

test_that("gfm_clean removes reference water and low likelihood", {
  f <- mk(c(1, 1, 1, 0)); rw <- mk(c(1, 0, 0, 0)); lk <- mk(c(90, 90, 20, 90))
  out <- gfm_clean(f, reference_water = rw, likelihood = lk, min_likelihood = 50)
  expect_equal(as.vector(terra::values(out)), c(0, 1, 0, 0))
})

test_that("gfm_clean validates input", {
  expect_error(gfm_clean(1), "SpatRaster")
  expect_error(gfm_clean(mk(c(1, 0, 0, 0)), min_likelihood = 50), "likelihood")
})

test_that("gfm_flood_area reports not assessable share", {
  f <- mk(c(1, 0, NA, 1))
  a <- gfm_flood_area(f, unit = "ha")
  expect_equal(a$share_not_assessable, 0.25, tolerance = 1e-3)
  expect_equal(a$flooded / a$total, 0.5, tolerance = 1e-6)
  expect_equal(a$assessable + a$not_assessable, a$total)
})

test_that("gfm_frequency counts flooded and valid scenes", {
  # values fill layer by layer (4 cells per layer)
  s <- mk(c(1, 1, 0, NA,  1, 0, 0, NA,  1, 0, 0, NA), nlyrs = 3)
  fr <- gfm_frequency(s)
  expect_equal(names(fr), c("n_flooded", "n_valid", "frequency"))
  v <- terra::values(fr)
  expect_equal(unname(v[, "n_flooded"]), c(3, 1, 0, 0))
  expect_equal(unname(v[, "n_valid"]), c(3, 3, 3, 0))
  expect_equal(unname(v[, "frequency"]), c(1, 1/3, 0, NA))
})

test_that("gfm_read validates input", {
  expect_error(gfm_read("does_not_exist.tif"), "not found")
})
