#' Apply GFM quality layers to a flood map
#'
#' Turns a raw flood map into a map that distinguishes three states:
#' flooded (`1`), not flooded (`0`) and **not assessable** (`NA`)
#' Pixels in the exclusion mask are set to `NA`, because the SAR data cannot
#' deliver a reliable flood/no-flood decision there.
#'
#' @param flood A [terra::SpatRaster] with `1` = flooded, `0` = not flooded.
#' @param exclusion Optional exclusion mask raster on the same grid.
#' @param exclusion_value Value that marks excluded pixels in `exclusion`.
#'   Check the GFM product definition document for the encoding of your data.
#' @param reference_water Optional reference water raster (`1` = water).
#'   Flooded pixels that are reference water are set to `0`.
#' @param likelihood Optional likelihood/uncertainty raster on the same grid.
#' @param min_likelihood Optional threshold. Flooded pixels with a
#'   `likelihood` value below it are set to `0`. Check the scale and
#'   direction of the layer in the GFM documentation before using this.
#' @return A [terra::SpatRaster] with values `1`, `0` and `NA`.
#' @export
#' @examples
#' f <- terra::rast(nrows = 4, ncols = 4, vals = rep(c(0, 1), 8))
#' ex <- terra::rast(nrows = 4, ncols = 4, vals = c(1, rep(0, 15)))
#' gfm_clean(f, exclusion = ex)
gfm_clean <- function(flood, exclusion = NULL, exclusion_value = 1,
                      reference_water = NULL, likelihood = NULL,
                      min_likelihood = NULL) {
  .check_raster(flood, "flood")
  out <- flood

  if (!is.null(reference_water)) {
    .check_same_grid(flood, reference_water, "reference_water")
    out <- terra::ifel(reference_water == 1, 0, out)
  }
  if (!is.null(min_likelihood)) {
    if (is.null(likelihood)) {
      stop("`min_likelihood` needs a `likelihood` raster.", call. = FALSE)
    }
    .check_same_grid(flood, likelihood, "likelihood")
    out <- terra::ifel(out == 1 & likelihood < min_likelihood, 0, out)
  }
  if (!is.null(exclusion)) {
    .check_same_grid(flood, exclusion, "exclusion")
    out <- terra::ifel(exclusion == exclusion_value, NA, out)
  }
  names(out) <- names(flood)
  out
}
