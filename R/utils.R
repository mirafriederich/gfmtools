#' @noRd
.check_raster <- function(x, arg) {
  if (!inherits(x, "SpatRaster")) {
    stop("`", arg, "` must be a terra SpatRaster.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @noRd
.check_same_grid <- function(x, y, arg) {
  .check_raster(y, arg)
  if (!terra::compareGeom(x, y, stopOnError = FALSE)) {
    stop("`", arg, "` must have the same extent, resolution and CRS as `flood`.",
         call. = FALSE)
  }
  invisible(TRUE)
}
