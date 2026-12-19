#' Apply GFM quality layers to a flood map
#'
#' Turns a raw flood map into a map that distinguishes three states:
#' flooded (`1`), not flooded (`0`) and **not assessable** (`NA`).
#' Pixels in the exclusion mask are set to `NA`, because the SAR data cannot
#' deliver a reliable flood/no-flood decision there.
#'
#' @param flood A [terra::SpatRaster] with `1` = flooded, `0` = not flooded.
#' @param exclusion Optional exclusion mask raster on the same grid.
#' @param exclusion_value Value that marks excluded pixels in `exclusion`.
#'   Check the GFM product definition document for the encoding of your data.
#' @param reference_water Optional reference water mask raster. Flooded
#'   pixels that are reference water are set to `0`. The GFM reference water
#'   mask can come on a slightly different grid than the flood layer; it is
#'   then resampled to the flood grid (nearest neighbour).
#' @param reference_values Values in `reference_water` that count as water.
#'   In the GFM download, `1` = permanent and `2` = seasonal water body.
#' @param uncertainty Optional "Likelihood Values" raster (file name part
#'   `ENSEMBLE_UNCERTAINTY`) on the same grid. In the GFM legend `1` means
#'   high flood extent confidence and `100` low confidence, so **higher values
#'   mean more uncertainty**.
#' @param max_uncertainty Optional threshold. Flooded pixels with an
#'   `uncertainty` value above it are set to `0`.
#' @return A [terra::SpatRaster] with values `1`, `0` and `NA`.
#' @export
#' @examples
#' f <- terra::rast(nrows = 4, ncols = 4, vals = rep(c(0, 1), 8))
#' ex <- terra::rast(nrows = 4, ncols = 4, vals = c(1, rep(0, 15)))
#' gfm_clean(f, exclusion = ex)
gfm_clean <- function(flood, exclusion = NULL, exclusion_value = 1,
                      reference_water = NULL, reference_values = c(1, 2),
                      uncertainty = NULL, max_uncertainty = NULL) {
  .check_raster(flood, "flood")
  out <- flood

  if (!is.null(reference_water)) {
    .check_raster(reference_water, "reference_water")
    if (!terra::compareGeom(flood, reference_water, stopOnError = FALSE)) {
      message("Resampling `reference_water` to the grid of `flood` ",
              "(nearest neighbour).")
      reference_water <- terra::resample(reference_water, flood, method = "near")
    }
    is_water <- Reduce(`|`, lapply(reference_values, function(v) reference_water == v))
    out <- terra::cover(terra::ifel(is_water, 0, NA), out)
  }
  if (!is.null(max_uncertainty)) {
    if (is.null(uncertainty)) {
      stop("`max_uncertainty` needs an `uncertainty` raster.", call. = FALSE)
    }
    .check_same_grid(flood, uncertainty, "uncertainty")
    out <- terra::ifel(out == 1 & uncertainty > max_uncertainty, 0, out)
  }
  if (!is.null(exclusion)) {
    .check_same_grid(flood, exclusion, "exclusion")
    out <- terra::ifel(exclusion == exclusion_value, NA, out)
  }
  names(out) <- names(flood)
  out
}
