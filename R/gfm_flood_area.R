#' Flooded area together with the area that could not be assessed
#'
#' Computes flooded area and reports how much of the region could not be
#' assessed (exclusion mask or `NA`). A flood number is only meaningful
#' together with the share of the region it actually covers.
#'
#' @param flood A [terra::SpatRaster] with `1` = flooded, `0` = not flooded,
#'   `NA` = not assessable (e.g. the output of [gfm_clean()]).
#' @param exclusion Optional exclusion mask raster; excluded pixels count as
#'   not assessable.
#' @param exclusion_value Value that marks excluded pixels in `exclusion`.
#' @param unit Area unit passed to [terra::cellSize()]: `"km"`, `"m"` or `"ha"`.
#' @return A data frame with one row per layer: flooded area, not assessable
#'   area, assessable area, total area (all in `unit`^2 or ha) and the share
#'   that was not assessable.
#' @export
#' @examples
#' f <- terra::rast(nrows = 4, ncols = 4, vals = c(rep(c(0, 1), 7), NA, NA))
#' gfm_flood_area(f)
gfm_flood_area <- function(flood, exclusion = NULL, exclusion_value = 1,
                           unit = c("km", "m", "ha")) {
  .check_raster(flood, "flood")
  unit <- match.arg(unit)
  cs <- terra::cellSize(flood[[1]], unit = unit)

  not_assessable <- is.na(flood)
  if (!is.null(exclusion)) {
    .check_same_grid(flood, exclusion, "exclusion")
    not_assessable <- not_assessable | (exclusion == exclusion_value)
  }
  flooded <- (flood == 1) & !not_assessable

  area_of <- function(mask) {
    as.numeric(terra::global(mask * cs, "sum", na.rm = TRUE)[[1]])
  }
  flooded_a <- area_of(flooded)
  na_a <- area_of(not_assessable)
  total_a <- as.numeric(terra::global(cs, "sum", na.rm = TRUE)[[1]])
  if (length(total_a) == 1) total_a <- rep(total_a, length(flooded_a))

  data.frame(
    layer = names(flood),
    flooded = flooded_a,
    not_assessable = na_a,
    assessable = total_a - na_a,
    total = total_a,
    share_not_assessable = na_a / total_a,
    unit = if (unit == "ha") "ha" else paste0(unit, "2"),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
