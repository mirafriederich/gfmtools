mk <- function(vals, nlyrs = 1) {
  terra::rast(nrows = 2, ncols = 2, nlyrs = nlyrs, vals = vals,
              crs = "EPSG:4326", ext = c(0, 1, 0, 1))
}

test_that("gfm_clean sets excluded pixels to NA", {
  f <- mk(c(1, 1, 0, 0)); ex <- mk(c(1, 0, 0, 0))
  out <- gfm_clean(f, exclusion = ex)
  expect_equal(as.vector(terra::values(out)), c(NA, 1, 0, 0))
})

test_that("gfm_clean removes reference water and uncertain pixels", {
  f <- mk(c(1, 1, 1, 1)); rw <- mk(c(1, 0, 0, 2)); un <- mk(c(5, 10, 90, 5))
  out <- gfm_clean(f, reference_water = rw, uncertainty = un, max_uncertainty = 50)
  expect_equal(as.vector(terra::values(out)), c(0, 1, 0, 0))
})

test_that("gfm_clean validates input", {
  expect_error(gfm_clean(1), "SpatRaster")
  expect_error(gfm_clean(mk(c(1, 0, 0, 0)), max_uncertainty = 50), "uncertainty")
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

test_that("gfm_files parses layer, tile and date from file names", {
  d <- tempfile(); dir.create(d)
  nms <- c("EU_E045N015T3_ENSEMBLE_FLOOD_20261219T053329_VV_EU020M_E045N015T3_20261219.tif",
           "EU_E045N015T3_ENSEMBLE_EXCLAYER_20261219T053329_VV_EU020M_E045N015T3_20261219.tif",
           "EU_E045N015T3_ENSEMBLE_UNCERTAINTY_20261219T053329_VV_EU020M_E045N015T3_20261219.tif",
           "EU_E045N015T3_REFERENCE_WATER_OUT_S1-_IW_GRDH_1S-V_20171201T171510_20211230T055143_MONTH-_E045N015T3_EU020M_V02.tif")
  file.create(file.path(d, nms))
  f <- gfm_files(d)
  expect_equal(nrow(f), 4)
  expect_setequal(f$layer, c("flood", "exclusion", "uncertainty", "reference_water"))
  expect_true(all(f$tile == "E045N015T3"))
  expect_equal(format(f$date[f$layer == "flood"], "%Y-%m-%d %H:%M:%S"),
               "2026-12-19 05:33:29")
  expect_true(is.na(f$date[f$layer == "reference_water"]))
  expect_error(gfm_files("no_such_folder"), "not found")
})

test_that("gfm_mosaic merges tiles and crops to an aoi", {
  mkt <- function(xmin, file) {
    r <- terra::rast(nrows = 10, ncols = 10, vals = 1,
                     ext = c(xmin, xmin + 10, 0, 10), crs = "EPSG:3857")
    terra::writeRaster(r, file, overwrite = TRUE); file
  }
  d <- tempfile(); dir.create(d)
  fs <- c(mkt(0, file.path(d, "a.tif")), mkt(10, file.path(d, "b.tif")))
  m <- gfm_mosaic(fs)
  expect_equal(as.vector(terra::ext(m)), c(xmin = 0, xmax = 20, ymin = 0, ymax = 10))
  small <- gfm_mosaic(fs, aoi = terra::ext(12, 18, 2, 8))
  expect_lte(terra::ncell(small), 60)
  expect_error(gfm_mosaic(fs, aoi = terra::ext(100, 110, 100, 110)), "overlap")
  expect_error(gfm_mosaic(fs, aoi = "x"), "SpatVector")
})

test_that("gfm_clean resamples a reference water mask on a different grid", {
  f <- terra::rast(nrows = 4, ncols = 4, vals = 1,
                   ext = c(0, 1, 0, 1), crs = "EPSG:4326")
  rw <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 0, 0, 2),
                    ext = c(0, 1, 0, 1), crs = "EPSG:4326")
  expect_message(out <- gfm_clean(f, reference_water = rw), "Resampling")
  v <- as.vector(terra::values(out))
  expect_equal(sum(v == 0), 8)   # two of the four reference cells are water
  expect_equal(sum(v == 1), 8)
})
