# GFM layer ids used by the download endpoints
.gfm_layer_ids <- c(flood = 1, water = 2, reference_water = 3,
                    exclusion = 4, uncertainty = 5, advisory_flags = 6)

# Internal: Sentinel-1 scene identifier needed by the scene-file endpoint
.gfm_scene_id <- function(product_id) {
  m <- .gfm_get(c("products", "sentinel-1", product_id))
  ids <- vapply(m, function(x) {
    id <- x$metadata$identifier
    if (is.null(id)) NA_character_ else as.character(id)
  }, character(1))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) {
    stop("Could not find the Sentinel-1 scene identifier of this product.",
         call. = FALSE)
  }
  ids[1]
}

# Internal: download a file to `dest` (public link, no token needed)
.gfm_download_file <- function(link, dest) {
  resp <- httr2::request(link) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform(path = dest)
  if (httr2::resp_status(resp) != 200) {
    stop("Download failed (HTTP ", httr2::resp_status(resp), ").", call. = FALSE)
  }
  dest
}

# Internal: unzip into `dir`, return the paths of the extracted files
.gfm_unpack <- function(zip, dir) {
  utils::unzip(zip, exdir = dir)
}

#' Download GFM layers of one scene
#'
#' Downloads the chosen layers of one product (scene) through the GFM API,
#' unzips them and returns a table of the GeoTIFF files.
#'
#' @param aoi_id ID of the AOI, see [gfm_aois()].
#' @param product_id ID of the product (scene), see [gfm_products()] or
#'   [gfm_find_floods()].
#' @param layers Layers to download, any of `"flood"`, `"water"`,
#'   `"reference_water"`, `"exclusion"`, `"uncertainty"`, `"advisory_flags"`.
#' @param dir Folder to unzip the files into (created if necessary).
#' @return A data frame like [gfm_files()] for the downloaded files.
#' @details The files are the same tiles as in the GFM portal download.
#'   Cut them to your area with [gfm_mosaic()].
#' @export
#' @examples
#' \dontrun{
#' aois <- gfm_aois()
#' prods <- gfm_products(aois$aoi_id[1], "2026-11-22", "2026-11-22")
#' files <- gfm_download(aois$aoi_id[1], prods$product_id[1], dir = "gfm-data")
#' }
gfm_download <- function(aoi_id, product_id,
                         layers = c("flood", "exclusion", "uncertainty",
                                    "reference_water"),
                         dir = "gfm-data") {
  layers <- match.arg(layers, names(.gfm_layer_ids), several.ok = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  scene <- .gfm_scene_id(product_id)

  extracted <- character(0)
  for (ly in layers) {
    body <- .gfm_get(c("download", "scene-file", scene, aoi_id,
                       .gfm_layer_ids[[ly]]))
    link <- body$download_link
    if (is.null(link) || !grepl("^https?://", link)) {
      stop("No download link received for layer '", ly, "'.", call. = FALSE)
    }
    zip <- tempfile(fileext = ".zip")
    .gfm_download_file(link, zip)
    extracted <- c(extracted, .gfm_unpack(zip, dir))
    unlink(zip)
  }
  tifs <- extracted[grepl("\\.tif$", extracted, ignore.case = TRUE)]
  .gfm_describe(tifs)
}
