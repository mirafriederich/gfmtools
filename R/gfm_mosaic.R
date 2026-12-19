#' Combine GFM tiles of one layer into a single raster
#'
#' GFM products are delivered in tiles. This function reads the tiles of one
#' layer, optionally cuts each tile to an area of interest **before**
#' merging (strongly recommended: a tile has about 15,000 x 15,000 pixels),
#' and merges them.
#'
#' @param files Character vector of tile files of **one** layer, e.g.
#'   `files$file[files$layer == "flood"]` from [gfm_files()].
#' @param aoi Optional area of interest: a [terra::SpatVector] (any CRS) or a
#'   [terra::SpatExtent] given in the CRS of the tiles.
#' @return A [terra::SpatRaster]. Where tiles do not cover the area, the
#'   values are `NA`.
#' @export
#' @examples
#' \dontrun{
#' files <- gfm_files("data-gfm")
#' flood <- gfm_mosaic(files$file[files$layer == "flood"], aoi = my_aoi)
#' }
gfm_mosaic <- function(files, aoi = NULL) {
  if (!is.character(files) || length(files) == 0) {
    stop("`files` must be a character vector of file paths.", call. = FALSE)
  }
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop("File(s) not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  tiles <- lapply(files, terra::rast)

  if (!is.null(aoi)) {
    if (inherits(aoi, "SpatVector")) {
      aoi <- terra::ext(terra::project(aoi, terra::crs(tiles[[1]])))
    } else if (!inherits(aoi, "SpatExtent")) {
      stop("`aoi` must be a terra SpatVector or SpatExtent.", call. = FALSE)
    }
    cropped <- lapply(tiles, function(t) {
      overlap <- terra::intersect(terra::ext(t), aoi)
      if (is.null(overlap)) return(NULL)
      terra::crop(t, overlap)
    })
    tiles <- Filter(Negate(is.null), cropped)
    if (length(tiles) == 0) {
      stop("`aoi` does not overlap any of the tiles.", call. = FALSE)
    }
  }

  if (length(tiles) == 1) return(tiles[[1]])
  terra::merge(terra::sprc(tiles))
}
