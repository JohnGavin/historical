#' Fetch Guardian Open Platform articles
#'
#' Queries the Guardian Content API for articles matching a keyword
#' in the business/money sections.
#'
#' @param query Search query string
#' @param section Guardian section ("business", "money", etc.)
#' @param from Start date (character "YYYY-MM-DD" or Date)
#' @param to End date (character or Date)
#' @param api_key API key. Default: "test" (limited to 1 call/sec, no body text)
#' @param page_size Results per page (max 200)
#' @param max_pages Maximum pages to fetch (rate limit protection). The Guardian
#'   API rate-limits at 1 req/sec for the "test" key, so `max_pages = 50` takes
#'   approximately 50 seconds per call. Default is 10 (≈ 10 seconds).
#' @return Tibble with columns: date, headline, section, wordcount, url.
#'   A real "no articles" answer from the API (HTTP 200, status "ok", no
#'   results) gives a zero-row tibble with those five typed columns.
#' @section Errors:
#' A request that fails is never returned as an empty table. The function
#' aborts, naming the reason, and no partial result is returned (a failure on
#' any page aborts the whole call):
#' \describe{
#'   \item{`hd_guardian_http_error`}{the API answered with a status other than
#'     200 (401 and 403 mean the key was refused, 429 a rate limit).}
#'   \item{`hd_guardian_bad_response`}{status 200 but the body is not JSON, has
#'     no `response`, or its `status` is not "ok".}
#'   \item{`hd_guardian_transport_error`}{the request did not complete (no
#'     network, timeout). The message carries the cause with the API key
#'     removed.}
#' }
#' The API key is never written into any message.
#' @section Warnings:
#' When the API reports more pages than `max_pages`, a warning of class
#' `hd_guardian_truncated` names both numbers: the result then holds only the
#' first `max_pages` pages.
#' @family data-access
#' @export
#' @examplesIf interactive()
#' hd_guardian("recession", from = "2024-01-01")
hd_guardian <- function(query, section = "business",
                        from = "2020-01-01", to = NULL,
                        api_key = Sys.getenv("GUARDIAN_API_KEY", "test"),
                        page_size = 200L, max_pages = 10L) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg httr2} required for Guardian data.")
  }
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg jsonlite} required for parsing Guardian API responses.")
  }

  if (max_pages > 10L) {
    sleep_per_page <- if (api_key == "test") 1 else 0.1
    cli::cli_inform(c(
      "i" = "Fetching up to {max_pages} pages at {sleep_per_page} sec/req",
      " " = "Expected wait: ~{max_pages * sleep_per_page} seconds."
    ))
  }

  all_results <- list()
  page <- 1L

  repeat {
    req <- httr2::request("https://content.guardianapis.com/search") |>
      httr2::req_url_query(
        q = query,
        section = section,
        `from-date` = as.character(from),
        `page-size` = page_size,
        page = page,
        `api-key` = api_key,
        `show-fields` = "headline,wordcount"
      )

    if (!is.null(to)) {
      req <- req |> httr2::req_url_query(`to-date` = as.character(to))
    }

    resp <- guardian_perform(req, api_key = api_key, query = query, page = page)
    status <- httr2::resp_status(resp)

    if (status != 200L) {
      guardian_abort_status(status, api_key = api_key, query = query, page = page)
    }

    data <- guardian_parse(resp, query = query, page = page)
    guardian_check_body(data, query = query, page = page)

    pages_reported <- data$response$pages
    results <- data$response$results
    n_results <- if (is.null(results)) 0L else if (is.data.frame(results)) nrow(results) else length(results)

    if (n_results == 0L) {
      if (page == 1L) {
        # A real "no articles" answer: status 200, status "ok", no results and
        # no pages claimed. A reply that claims pages but gives no results is
        # not a credible zero.
        if (is.null(pages_reported) || identical(as.numeric(pages_reported), 0)) {
          return(guardian_empty())
        }
        cli::cli_abort(
          c(
            "x" = "Guardian reply for {.val {query}} page 1 had no results, but the API reported {pages_reported} page{?s}.",
            "i" = "No partial result is returned."
          ),
          class = "hd_guardian_bad_response"
        )
      }
      if (is.numeric(pages_reported) && page <= pages_reported) {
        cli::cli_abort(
          c(
            "x" = "Guardian reply for {.val {query}} page {page} had no results, but the API reported {pages_reported} page{?s}.",
            "i" = "No partial result is returned."
          ),
          class = "hd_guardian_bad_response"
        )
      }
      break
    }
    # jsonlite may return a data.frame or a list depending on response structure;
    # n_results above handles both.

    # Defensive headline extraction: results$fields may be a data.frame or a
    # list-of-lists (or missing entirely) depending on the API response shape.
    extract_field <- function(results, field) {
      vapply(seq_len(n_results), function(i) {
        r <- if (is.data.frame(results)) results[i, , drop = FALSE] else results[[i]]
        flds <- if (is.data.frame(results)) r$fields else r[["fields"]]
        if (is.null(flds)) return(NA_character_)
        val <- if (is.data.frame(flds)) flds[[field]] else flds[[field]]
        if (is.null(val) || length(val) == 0L) NA_character_ else as.character(val[[1L]])
      }, character(1L))
    }

    null_chr <- function(x) if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x[[1L]])
    webPublicationDate <- if (is.data.frame(results)) results$webPublicationDate else
      vapply(results, function(r) null_chr(r$webPublicationDate), character(1L))
    sectionName <- if (is.data.frame(results)) results$sectionName else
      vapply(results, function(r) null_chr(r$sectionName), character(1L))
    webUrl <- if (is.data.frame(results)) results$webUrl else
      vapply(results, function(r) null_chr(r$webUrl), character(1L))

    all_results[[page]] <- tibble::tibble(
      date      = as.Date(webPublicationDate),
      headline  = extract_field(results, "headline"),
      section   = sectionName,
      wordcount = {
        wc_raw <- extract_field(results, "wordcount")
        # NA values from missing fields produce coercion NAs intentionally;
        # non-numeric strings are unexpected so we track them.
        wc_int <- as.integer(wc_raw)
        n_coerce_fail <- sum(!is.na(wc_raw) & is.na(wc_int))
        if (n_coerce_fail > 0L) {
          cli::cli_warn("{n_coerce_fail} wordcount value(s) could not be parsed as integer.")
        }
        wc_int
      },
      url       = webUrl
    )

    if (!is.numeric(pages_reported) || page >= pages_reported || page >= max_pages) break
    page <- page + 1L
    Sys.sleep(if (api_key == "test") 1 else 0.1)
  }

  if (is.numeric(pages_reported) && pages_reported > max_pages) {
    cli::cli_warn(
      c(
        "!" = "Guardian reports {pages_reported} pages for {.val {query}} but max_pages is {max_pages}: the result holds only the first {max_pages}.",
        "i" = "Counts built from it are truncated."
      ),
      class = "hd_guardian_truncated"
    )
  }

  dplyr::bind_rows(all_results)
}

# Zero-row result with the five typed columns hd_guardian() always returns.
guardian_empty <- function() {
  tibble::tibble(
    date      = as.Date(character()),
    headline  = character(),
    section   = character(),
    wordcount = integer(),
    url       = character()
  )
}

# Remove the API key from text that may carry it: the key's own value, and any
# `api-key=...` query text.
guardian_scrub <- function(x, api_key) {
  if (is.character(api_key) && length(api_key) == 1L && !is.na(api_key) && nzchar(api_key)) {
    x <- gsub(api_key, "[key removed]", x, fixed = TRUE)
  }
  gsub("api-key=[^&[:space:]\"']*", "api-key=[removed]", x)
}

# Perform one request. An HTTP status is not an error here (the caller reads
# it); a transport failure is re-raised with the key scrubbed from its text.
guardian_perform <- function(req, api_key, query, page) {
  req <- httr2::req_error(req, is_error = function(r) FALSE)
  tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      inner <- e
      while (!is.null(inner$parent)) inner <- inner$parent
      parent_class <- class(e)[[1L]]
      msg <- guardian_scrub(conditionMessage(inner), api_key)
      cli::cli_abort(
        c(
          "x" = "Guardian request for {.val {query}} page {page} did not complete ({parent_class}).",
          "i" = "Host: content.guardianapis.com.",
          "i" = "Cause: {msg}"
        ),
        class = "hd_guardian_transport_error"
      )
    }
  )
}

# Parse a 200 body as JSON; a body that is not JSON is a bad response.
guardian_parse <- function(resp, query, page) {
  tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE),
    error = function(e) {
      cli::cli_abort(
        c(
          "x" = "Guardian reply for {.val {query}} page {page} is not valid JSON.",
          "i" = "No partial result is returned."
        ),
        class = "hd_guardian_bad_response"
      )
    }
  )
}

# Abort for a non-200 status. Names the status, never the URL or the key.
guardian_abort_status <- function(status, api_key, query, page) {
  reason <- if (status %in% c(401L, 403L)) {
    "the API key was refused"
  } else if (status == 429L) {
    "rate limit reached"
  } else {
    "the API did not return results"
  }
  # "no key" means unset (empty) or the default "test"; a refused non-empty
  # developer key is not "no key".
  no_key <- !nzchar(api_key) || identical(api_key, "test")
  cli::cli_abort(
    c(
      "x" = "Guardian API returned HTTP status {status} for {.val {query}} page {page}: {reason}.",
      "i" = if (no_key && status %in% c(401L, 403L)) {
        "No GUARDIAN_API_KEY is set (or it is empty); the default test key was refused."
      },
      "i" = "No partial result is returned."
    ),
    class = "hd_guardian_http_error"
  )
}

# A 200 reply must be a JSON object with response$status == "ok".
guardian_check_body <- function(data, query, page) {
  ok <- is.list(data) && is.list(data$response) &&
    identical(data$response$status, "ok")
  if (!ok) {
    cli::cli_abort(
      c(
        "x" = "Guardian reply for {.val {query}} page {page} is not a valid answer: no `response` with status \"ok\".",
        "i" = "No partial result is returned."
      ),
      class = "hd_guardian_bad_response"
    )
  }
  invisible(TRUE)
}

#' Count Guardian articles by month for a keyword
#'
#' Fetches monthly article counts from the Guardian for a given keyword.
#' Useful for building news sentiment time series.
#'
#' @param query Search query
#' @param section Guardian section
#' @param from Start date
#' @param to End date
#' @param api_key API key
#' @param max_pages Maximum pages to fetch. The Guardian API rate-limits at
#'   1 req/sec for the "test" key, so `max_pages = 50` takes ~50 seconds.
#'   Default is 5 (≈ 5 seconds, 1000 articles max — sufficient for most queries).
#' @return Tibble with columns: year_month, keyword, n_articles
#' @family data-access
#' @export
hd_guardian_monthly <- function(query, section = "business",
                                from = "2020-01-01", to = NULL,
                                api_key = Sys.getenv("GUARDIAN_API_KEY", "test"),
                                max_pages = 5L) {
  articles <- hd_guardian(
    query = query, section = section,
    from = from, to = to, api_key = api_key,
    page_size = 200L, max_pages = max_pages
  )

  if (nrow(articles) == 0L) {
    return(tibble::tibble(
      year_month = character(), keyword = character(), n_articles = integer()
    ))
  }

  articles |>
    dplyr::mutate(year_month = format(date, "%Y-%m")) |>
    dplyr::count(year_month, name = "n_articles") |>
    dplyr::mutate(keyword = query) |>
    dplyr::select(year_month, keyword, n_articles) |>
    dplyr::arrange(year_month)
}
