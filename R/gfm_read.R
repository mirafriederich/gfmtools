#' Read GFM raster files
#'
#' Reads one or several GFM GeoTIFF/COG files into a [terra::SpatRaster].
#' Several files are stacked as layers and must share the same grid.
#'
#' @param files Character vector of file paths.
#' @param dates Optional vector of dates (same length as `files`) stored as
#'   layer times.
#' @return A [terra::SpatRaster].
#' @export
#' @examples
#' \dontrun{
#' flood <- gfm_read("observed_flood_extent.tif")
#' }
gfm_read <- function(files, dates = NULL) {
  if (!is.character(files) || length(files) == 0) {
    stop("`files` must be a character vector of file paths.", call. = FALSE)
  }
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop("File(s) not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  r <- terra::rast(files)
  names(r) <- tools::file_path_sans_ext(basename(files))
  if (!is.null(dates)) {
    if (length(dates) != terra::nlyr(r)) {
      stop("`dates` must have one entry per layer.", call. = FALSE)
    }
    terra::time(r) <- as.Date(dates)
  }
  r
}
