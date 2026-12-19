reset_state <- function() {
  s <- gfmtools:::.gfm_state
  rm(list = ls(s), envir = s)
}

fake_api <- function(req) {
  url <- req$url
  if (grepl("/auth/login", url)) {
    return(httr2::response_json(body = list(
      access_token = "TOKEN123", expires_in = 3600, token_type = "Bearer",
      client_id = "USER42")))
  }
  if (grepl("/aoi/user/USER42", url)) {
    return(httr2::response_json(body = list(aois = list(
      list(aoi_id = "a1", aoi_name = "Wuerzburg"),
      list(aoi_id = "a2", aoi_name = "Bonn")))))
  }
  if (grepl("/aoi/a1/products", url)) {
    if (grepl("time=range", url)) {
      return(httr2::response_json(body = list(aoi_id = "a1", products = list(
        list(product_id = "p1", product_time = "2026-12-01T05:33:29"),
        list(product_id = "p2", product_time = "2026-12-07T05:33:29")))))
    }
    return(httr2::response_json(body = list(aoi_id = "a1", products = list(
      list(product_id = "p9", product_time = "2026-12-19T05:33:29")))))
  }
  if (grepl("/reporting/report_statistics/p1", url)) {
    return(httr2::response_json(body = list(
      product_id = "p1", affected_population = 13,
      affected_landcover = list(Cropland = 8000, `Urban / built up` = 4000))))
  }
  if (grepl("/reporting/report_statistics/p2", url)) {
    return(httr2::response_json(body = list(
      product_id = "p2", affected_population = 0, affected_landcover = list())))
  }
  if (grepl("/products/sentinel-1/p1", url)) {
    return(httr2::response_json(body = list(
      list(product_id = "p1", layer_id = 7,
           metadata = list(identifier = "S1D_TEST_SCENE")))))
  }
  if (grepl("/download/scene-file/S1D_TEST_SCENE/a1/", url)) {
    return(httr2::response_json(body = list(
      download_link = "https://example.org/share/abc/download")))
  }
  httr2::response_json(status_code = 404, body = list())
}

test_that("gfm_login stores a token and fails without credentials", {
  reset_state()
  expect_error(gfm_login(email = "", password = ""), "credentials")
  httr2::local_mocked_responses(fake_api)
  expect_true(gfm_login(email = "a@b.de", password = "x"))
  expect_equal(gfmtools:::.gfm_state$token, "TOKEN123")
})

test_that("gfm_login reports a failed login", {
  reset_state()
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(status_code = 401, body = list())
  })
  expect_error(gfm_login(email = "a@b.de", password = "wrong"), "HTTP 401")
})

test_that("gfm_aois returns ids and names", {
  reset_state()
  httr2::local_mocked_responses(fake_api)
  gfm_login(email = "a@b.de", password = "x")
  a <- gfm_aois()
  expect_equal(a$aoi_id, c("a1", "a2"))
  expect_equal(a$aoi_name, c("Wuerzburg", "Bonn"))
})

test_that("gfm_products handles latest and range queries", {
  reset_state()
  httr2::local_mocked_responses(fake_api)
  gfm_login(email = "a@b.de", password = "x")
  latest <- gfm_products("a1")
  expect_equal(latest$product_id, "p9")
  rng <- gfm_products("a1", start = "2026-12-01", end = "2026-12-19")
  expect_equal(rng$product_id, c("p1", "p2"))
  expect_s3_class(rng$product_time, "POSIXct")
  expect_error(gfm_products("a1", start = "2026-12-01"), "both")
})

test_that(".gfm_time formats dates for the API", {
  expect_equal(gfmtools:::.gfm_time("2026-12-01"), "2026-12-01T00:00:00")
  expect_equal(gfmtools:::.gfm_time("2026-12-19", end_of_day = TRUE),
               "2026-12-19T23:59:59")
  expect_equal(gfmtools:::.gfm_time("2026-12-19 08:30:00"), "2026-12-19T08:30:00")
})

test_that("gfm_find_floods keeps scenes with flooded area", {
  reset_state()
  httr2::local_mocked_responses(fake_api)
  gfm_login(email = "a@b.de", password = "x")
  f <- gfm_find_floods("a1", "2026-12-01", "2026-12-19")
  expect_equal(f$product_id, "p1")
  expect_equal(f$flooded_area_km2, 0.012)
  expect_equal(f$affected_population, 13)
  all_scenes <- gfm_find_floods("a1", "2026-12-01", "2026-12-19", only_floods = FALSE)
  expect_equal(all_scenes$flooded_area_km2, c(0.012, 0))
})

test_that("gfm_download fetches layers and returns a file table", {
  reset_state()
  httr2::local_mocked_responses(fake_api)
  testthat::local_mocked_bindings(
    .gfm_download_file = function(link, dest) { writeLines("x", dest); dest },
    .gfm_unpack = function(zip, dir) {
      f <- file.path(dir, "EU_E045N015T3_ENSEMBLE_FLOOD_20261122T170731_VV_EU020M_E045N015T3_20261122.tif")
      file.create(f)
      f
    }
  )
  gfm_login(email = "a@b.de", password = "x")
  d <- tempfile()
  out <- gfm_download("a1", "p1", layers = "flood", dir = d)
  expect_equal(out$layer, "flood")
  expect_equal(out$tile, "E045N015T3")
  expect_true(dir.exists(d))
  expect_error(gfm_download("a1", "p1", layers = "nonsense", dir = d), "should be one of")
})
