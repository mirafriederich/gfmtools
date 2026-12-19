#' List your GFM areas of interest
#'
#' @return A data frame with `aoi_id` and `aoi_name`.
#' @details The user ID needed by the API is taken from the login response
#'   (`client_id`). If this call fails with HTTP 404 or 403, that assumption
#'   may not hold for your account.
#' @export
#' @examples
#' \dontrun{
#' gfm_aois()
#' }
gfm_aois <- function() {
  .gfm_token()
  body <- .gfm_get(c("aoi", "user", .gfm_state$user_id))
  if (is.null(body$aois)) {
    stop("Unexpected response: no `aois` field found.", call. = FALSE)
  }
  get_chr <- function(a, field) {
    v <- a[[field]]
    if (is.null(v)) NA_character_ else as.character(v)
  }
  data.frame(
    aoi_id = vapply(body$aois, get_chr, character(1), field = "aoi_id"),
    aoi_name = vapply(body$aois, get_chr, character(1), field = "aoi_name"),
    stringsAsFactors = FALSE
  )
}

#' List the products (scenes) of an AOI
#'
#' Without `start` and `end` only the latest product is returned. With both,
#' all products in the time range are returned.
#'
#' @param aoi_id ID of the AOI, see [gfm_aois()].
#' @param start,end Start and end of the time range as `"YYYY-MM-DD"` or
#'   `"YYYY-MM-DD HH:MM:SS"` (UTC). A date-only `end` includes the whole day.
#' @return A data frame with `product_id` and `product_time` (UTC).
#' @export
#' @examples
#' \dontrun{
#' aois <- gfm_aois()
#' gfm_products(aois$aoi_id[1], start = "2026-12-01", end = "2026-12-19")
#' }
gfm_products <- function(aoi_id, start = NULL, end = NULL) {
  if (!is.character(aoi_id) || length(aoi_id) != 1) {
    stop("`aoi_id` must be a single character string.", call. = FALSE)
  }
  if (xor(is.null(start), is.null(end))) {
    stop("Give both `start` and `end`, or neither for the latest product.",
         call. = FALSE)
  }
  query <- if (is.null(start)) {
    list(time = "latest")
  } else {
    list(time = "range",
         from = .gfm_time(start),
         to = .gfm_time(end, end_of_day = TRUE))
  }
  body <- .gfm_get(c("aoi", aoi_id, "products"), query)
  prods <- body$products
  if (length(prods) == 0) {
    return(data.frame(product_id = character(0),
                      product_time = as.POSIXct(character(0), tz = "UTC")))
  }
  data.frame(
    product_id = vapply(prods, function(p) as.character(p$product_id),
                        character(1)),
    product_time = as.POSIXct(
      vapply(prods, function(p) p$product_time, character(1)),
      format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"
    ),
    stringsAsFactors = FALSE
  )
}
