#' Flood frequency from several scenes
#'
#' Counts, per pixel, how often it was flooded among the scenes where it was
#' assessable. This turns single flood maps into a map of recurring versus
#' rare flooding.
#'
#' @param floods A multi-layer [terra::SpatRaster], one layer per scene, with
#'   `1` = flooded, `0` = not flooded, `NA` = not assessable.
#' @return A [terra::SpatRaster] with layers `n_flooded`, `n_valid` and
#'   `frequency` (`n_flooded / n_valid`, `NA` where `n_valid` is 0).
#' @details Frequency refers to the available scenes, not to calendar time.
#'   Sentinel-1 overpasses are irregular, so `n_valid` should always be
#'   reported alongside `frequency`.
#' @export
#' @examples
#' s <- terra::rast(nrows = 3, ncols = 3, nlyrs = 3,
#'                  vals = c(1, 0, NA, 1, 1, 0, 0, 0, 1, 1, NA, 0, 1, 0, 0, 1, 1, 1, 0, 0, NA))
#' gfm_frequency(s)
gfm_frequency <- function(floods) {
  .check_raster(floods, "floods")
  is_flooded <- terra::subst(floods == 1, NA, 0)
  n_flooded <- sum(is_flooded)
  n_valid <- sum(!is.na(floods))
  frequency <- terra::ifel(n_valid > 0, n_flooded / n_valid, NA)
  out <- c(n_flooded, n_valid, frequency)
  names(out) <- c("n_flooded", "n_valid", "frequency")
  out
}
