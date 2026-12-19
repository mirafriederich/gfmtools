#' List and describe downloaded GFM files
#'
#' Scans a folder for GFM GeoTIFF files and reads layer type, tile and
#' sensing date from the file names (GFM portal naming convention).
#'
#' @param dir Folder with the unzipped GFM downloads (searched recursively).
#' @return A data frame with columns `file`, `layer`, `tile`, `date`.
#'   `layer` is one of `"flood"`, `"water"`, `"reference_water"`,
#'   `"exclusion"`, `"uncertainty"`, `"advisory_flags"` or `NA` for files that
#'   are not recognised. `date` is the sensing date (UTC); it is `NA` for the
#'   reference water mask, whose file name holds a reference period instead.
#' @export
#' @examples
#' \dontrun{
#' files <- gfm_files("data-gfm")
#' table(files$layer, files$tile)
#' }
gfm_files <- function(dir) {
  if (!dir.exists(dir)) {
    stop("Folder not found: ", dir, call. = FALSE)
  }
  paths <- list.files(dir, pattern = "\\.tif$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
  .gfm_describe(paths)
}

# Internal: build the file table from a vector of file paths
.gfm_describe <- function(paths) {
  nm <- basename(paths)

  layer <- rep(NA_character_, length(nm))
  layer[grepl("_ENSEMBLE_FLOOD_", nm)]       <- "flood"
  layer[grepl("_ENSEMBLE_OBSWATER_", nm)]    <- "water"
  layer[grepl("_REFERENCE_WATER_OUT", nm)]   <- "reference_water"
  layer[grepl("_ENSEMBLE_EXCLAYER_", nm)]    <- "exclusion"
  layer[grepl("_ENSEMBLE_UNCERTAINTY_", nm)] <- "uncertainty"
  layer[grepl("_ADVFLAG_", nm)]              <- "advisory_flags"

  tile <- sub("^[A-Z]{2}_(E[0-9]{3}N[0-9]{3}T[0-9]).*$", "\\1", nm)
  tile[!grepl("^[A-Z]{2}_E[0-9]{3}N[0-9]{3}T[0-9]", nm)] <- NA_character_

  stamp <- sub("^.*?_([0-9]{8}T[0-9]{6})_.*$", "\\1", nm, perl = TRUE)
  stamp[!grepl("_[0-9]{8}T[0-9]{6}_", nm)] <- NA_character_
  stamp[layer %in% "reference_water"] <- NA_character_
  date <- as.POSIXct(stamp, format = "%Y%m%dT%H%M%S", tz = "UTC")

  data.frame(file = paths, layer = layer, tile = tile, date = date,
             stringsAsFactors = FALSE)
}
