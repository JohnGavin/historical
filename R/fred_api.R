# FRED observations via the documented API (#1227).
#
# fred.stlouisfed.org/graph/fredgraph.csv began returning 403 Forbidden to
# GitHub Actions on 2026-12-19. The documented endpoint below takes the
# FRED_API_KEY secret that data-poll.yml already passes to the fetch step.
#
# Sourced by scripts/fetch_macro.R and by tests/testthat/test-fred-api.R; it is
# not sourced by docs/_targets.R. Keep this file free of side effects.

fred_api_url <- "https://api.stlouisfed.org/fred/series/observations"

#' Remove an API key from a message before it reaches cli or a log.
#'
#' Returns `msg` unchanged when `api_key` is empty (nothing to remove). Also
#' removes the URL-encoded form of the key.
#' @noRd
fred_redact <- function(msg, api_key) {
  if (length(api_key) != 1L || is.na(api_key) || !nzchar(api_key)) return(msg)
  msg <- gsub(api_key, "<redacted>", msg, fixed = TRUE)
  enc <- utils::URLencode(api_key, reserved = TRUE)
  if (!identical(enc, api_key)) msg <- gsub(enc, "<redacted>", msg, fixed = TRUE)
  msg
}

#' Build (not perform) the observations request for one series.
#' @noRd
fred_obs_request <- function(series_id, api_key) {
  httr2::request(fred_api_url) |>
    httr2::req_url_query(
      series_id = series_id,
      api_key = api_key,
      file_type = "json"
    ) |>
    httr2::req_user_agent("historical-data-poll") |>
    httr2::req_timeout(60) |>
    httr2::req_retry(
      max_tries = 3,
      is_transient = function(r) httr2::resp_status(r) %in% c(429L, 500L, 502L, 503L, 504L)
    ) |>
    httr2::req_error(is_error = function(r) FALSE)
}

#' Parse one FRED observations JSON response.
#'
#' Pure function. Same columns and types as data/raw/fred_macro.parquet:
#' date (Date), value (double; FRED's "." becomes NA), series_id, source.
#' @noRd
fred_parse_observations <- function(json_text, series_id) {
  parsed <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  if (!is.null(parsed$error_code) || !is.null(parsed$error_message)) {
    cli::cli_abort(c(
      "x" = "FRED API error for {.val {series_id}}.",
      "i" = "Code {.val {parsed$error_code}}: {parsed$error_message}"
    ))
  }
  if (is.null(parsed$observations)) {
    cli::cli_abort(c(
      "x" = "FRED response for {.val {series_id}} has no {.field observations} field."
    ))
  }
  obs <- parsed$observations
  raw_value <- vapply(obs, function(o) as.character(o$value), character(1))
  raw_value[raw_value == "."] <- NA_character_  # FRED's missing marker
  tibble::tibble(
    date = as.Date(vapply(obs, function(o) as.character(o$date), character(1))),
    value = as.numeric(raw_value),
    series_id = rep(series_id, length(obs)),
    source = rep("fred", length(obs))
  )
}

#' Fetch one series through the API. Aborts with a redacted message on failure.
#' @noRd
fred_fetch_series <- function(series_id, api_key) {
  resp <- httr2::req_perform(fred_obs_request(series_id, api_key))
  body <- httr2::resp_body_string(resp)
  status <- httr2::resp_status(resp)
  if (status >= 400L) {
    # The body of a FRED error is a JSON error object; parse it for its text,
    # and fall back to the status code.
    msg <- tryCatch(
      conditionMessage(tryCatch(fred_parse_observations(body, series_id),
                                error = function(e) e)),
      error = function(e) ""
    )
    cli::cli_abort(c(
      "x" = "FRED API returned HTTP {status} for {.val {series_id}}.",
      "i" = "{fred_redact(msg, api_key)}"
    ))
  }
  fred_parse_observations(body, series_id)
}
