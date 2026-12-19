# Internal state: holds the access token between calls ------------------------
.gfm_state <- new.env(parent = emptyenv())

.gfm_base_url <- function() {
  getOption("gfmtools.base_url", "https://api.gfm.eodc.eu/v2")
}

#' Log in to the GFM API
#'
#' Requests an access token from the GFM REST API and keeps it for the
#' current R session. Other functions log in automatically when needed.
#'
#' Your credentials are read from the environment variables `GFM_EMAIL` and
#' `GFM_PASSWORD` (set them in `~/.Renviron`, see
#' `usethis::edit_r_environ()`). Never write them into scripts or commit them.
#'
#' @param email,password GFM account credentials.
#' @return A data frame with `product_id` (character) and `product_time` (UTC).
#' @export
#' @examples
#' \dontrun{
#' gfm_login()
#' }
gfm_login <- function(email = Sys.getenv("GFM_EMAIL"),
                      password = Sys.getenv("GFM_PASSWORD")) {
  if (!nzchar(email) || !nzchar(password)) {
    stop("No credentials found. Set GFM_EMAIL and GFM_PASSWORD in your ",
         ".Renviron (usethis::edit_r_environ()) and restart R.", call. = FALSE)
  }
  resp <- httr2::request(.gfm_base_url()) |>
    httr2::req_url_path_append("auth", "login") |>
    httr2::req_body_json(list(email = email, password = password)) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  if (status != 200) {
    stop("GFM login failed (HTTP ", status, "). Check e-mail, password and ",
         "whether your account is activated.", call. = FALSE)
  }
  body <- httr2::resp_body_json(resp)
  if (is.null(body$access_token)) {
    stop("Unexpected login response: no access_token found.", call. = FALSE)
  }
  lifetime <- if (is.null(body$expires_in)) 3000 else as.numeric(body$expires_in)
  .gfm_state$token <- body$access_token
  .gfm_state$expires_at <- Sys.time() + lifetime
  .gfm_state$user_id <- body$client_id
  invisible(TRUE)
}

# Return a valid token, logging in again if necessary
.gfm_token <- function() {
  if (is.null(.gfm_state$token) ||
      Sys.time() > .gfm_state$expires_at - 60) {
    gfm_login()
  }
  .gfm_state$token
}

# GET helper: path parts + query list -> parsed JSON
.gfm_get <- function(path, query = list()) {
  req <- httr2::request(.gfm_base_url())
  req <- do.call(httr2::req_url_path_append, c(list(req), as.list(path)))
  if (length(query) > 0) {
    req <- do.call(httr2::req_url_query, c(list(req), query))
  }
  resp <- req |>
    httr2::req_auth_bearer_token(.gfm_token()) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  status <- httr2::resp_status(resp)
  if (status == 401) {
    .gfm_state$token <- NULL
    stop("GFM request not authorised (HTTP 401). Try again or run gfm_login().",
         call. = FALSE)
  }
  if (status != 200) {
    stop("GFM request failed (HTTP ", status, ") for /",
         paste(path, collapse = "/"), call. = FALSE)
  }
  httr2::resp_body_json(resp)
}

# Convert a date or date-time to the API format YYYY-MM-DDTHH:MM:SS
.gfm_time <- function(x, end_of_day = FALSE) {
  x <- as.character(x)
  if (nchar(x) == 10) {
    return(paste0(x, if (end_of_day) "T23:59:59" else "T00:00:00"))
  }
  sub(" ", "T", substr(x, 1, 19))
}
