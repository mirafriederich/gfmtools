# Internal: report statistics of one product (affected population/land cover)
.gfm_report_stats <- function(product_id) {
  .gfm_get(c("reporting", "report_statistics", product_id))
}

#' Find scenes with flooding in an AOI
#'
#' Looks up all products of an AOI in a time range and asks the GFM report
#' statistics of each product whether flooded area was mapped. No raster data
#' is downloaded.
#'
#' @param aoi_id ID of the AOI, see [gfm_aois()].
#' @param start,end Time range, see [gfm_products()].
#' @param only_floods If `TRUE` (default) only scenes with flooded area
#'   greater than `min_area_km2` are returned.
#' @param min_area_km2 Minimum flooded area (km2) for a scene to count as a
#'   flood when `only_floods = TRUE`. The default of 0 keeps every scene with
#'   any mapped flooded area, which includes a lot of noise.
#' @return A data frame with `product_id`, `product_time`,
#'   `affected_population` and `flooded_area_km2`.
#' @details `flooded_area_km2` is the sum of the *affected land cover*
#'   values of the report statistics, which are assumed to be areas in square
#'   metres (the example values are multiples of 400, the area of one 20 m
#'   pixel). Flooded pixels without a land cover class are not counted, so the
#'   value can underestimate the flooded area. Scenes whose statistics cannot
#'   be retrieved get `NA` and a warning.
#' @export
#' @examples
#' \dontrun{
#' aois <- gfm_aois()
#' gfm_find_floods(aois$aoi_id[1], "2026-11-01", "2026-12-19", min_area_km2 = 1)
#' }
gfm_find_floods <- function(aoi_id, start, end, only_floods = TRUE,
                            min_area_km2 = 0) {
  prods <- gfm_products(aoi_id, start, end)
  n <- nrow(prods)
  pop <- rep(NA_real_, n)
  area <- rep(NA_real_, n)
  failed <- character(0)

  for (i in seq_len(n)) {
    s <- tryCatch(.gfm_report_stats(prods$product_id[i]),
                  error = function(e) NULL)
    if (is.null(s)) {
      failed <- c(failed, format(prods$product_time[i]))
      next
    }
    lc <- unlist(s$affected_landcover)
    area[i] <- if (length(lc) == 0) 0 else sum(lc) / 1e6
    pop[i] <- if (is.null(s$affected_population)) NA_real_ else
      as.numeric(s$affected_population)
  }
  if (length(failed) > 0) {
    warning("No statistics for ", length(failed), " scene(s): ",
            paste(failed, collapse = ", "), call. = FALSE)
  }

  out <- data.frame(product_id = prods$product_id,
                    product_time = prods$product_time,
                    affected_population = pop,
                    flooded_area_km2 = area,
                    stringsAsFactors = FALSE)
  if (only_floods) {
    out <- out[!is.na(out$flooded_area_km2) &
                 out$flooded_area_km2 > min_area_km2, , drop = FALSE]
  }
  rownames(out) <- NULL
  out
}
