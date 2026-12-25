# Tests for hd_guardian() and hd_guardian_monthly()
# Covers: F3 (rate-limit docs, max_pages default) and F4 (malformed fields)

test_that("hd_guardian returns tibble from well-formed response", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  body_json <- jsonlite::toJSON(list(
    response = list(
      status = "ok",
      pages  = 1L,
      results = data.frame(
        webPublicationDate = "2024-06-01T10:00:00Z",
        sectionName        = "Business",
        webUrl             = "https://www.theguardian.com/business/2024/jun/01/test",
        fields = I(list(list(headline = "Test headline", wordcount = "123"))),
        stringsAsFactors   = FALSE
      )
    )
  ), auto_unbox = TRUE)

  fake <- function(req) {
    httr2::response(
      status_code = 200L,
      headers     = list(`Content-Type` = "application/json"),
      body        = charToRaw(body_json)
    )
  }

  result <- httr2::with_mocked_responses(fake, {
    hd_guardian("test", from = "2024-01-01", max_pages = 1L)
  })

  expect_s3_class(result, "tbl_df")
  expect_true("headline" %in% names(result))
  expect_true("wordcount" %in% names(result))
  expect_true("date" %in% names(result))
})

test_that("hd_guardian survives malformed fields (F4: missing fields entirely)", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  # A row where 'fields' key is absent — simulates partial API response
  body_json <- jsonlite::toJSON(list(
    response = list(
      status = "ok",
      pages  = 1L,
      results = list(
        list(
          webPublicationDate = "2024-06-01T10:00:00Z",
          sectionName        = "Business",
          webUrl             = "https://www.theguardian.com/business/test",
          fields             = list(headline = "Present headline", wordcount = "42")
        ),
        list(
          # fields key absent entirely
          webPublicationDate = "2024-06-02T10:00:00Z",
          sectionName        = "Business",
          webUrl             = "https://www.theguardian.com/business/test2"
        )
      )
    )
  ), auto_unbox = TRUE)

  fake <- function(req) {
    httr2::response(
      status_code = 200L,
      headers     = list(`Content-Type` = "application/json"),
      body        = charToRaw(body_json)
    )
  }

  # Must not error — missing fields become NA
  result <- httr2::with_mocked_responses(fake, {
    hd_guardian("test", from = "2024-01-01", max_pages = 1L)
  })

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 2L)
  # Second row has no fields: headline and wordcount should be NA
  expect_true(is.na(result$headline[[2L]]))
  expect_true(is.na(result$wordcount[[2L]]))
})

test_that("hd_guardian handles empty results without error", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  body_json <- jsonlite::toJSON(list(
    response = list(
      status  = "ok",
      pages   = 0L,
      results = list()
    )
  ), auto_unbox = TRUE)

  fake <- function(req) {
    httr2::response(
      status_code = 200L,
      headers     = list(`Content-Type` = "application/json"),
      body        = charToRaw(body_json)
    )
  }

  result <- httr2::with_mocked_responses(fake, {
    hd_guardian("nothing", from = "2024-01-01", max_pages = 1L)
  })

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0L)
})

test_that("hd_guardian_monthly has max_pages parameter and defaults to 5", {
  # Verify the function signature changed (F3: was hardcoded to 50)
  expect_equal(formals(hd_guardian_monthly)$max_pages, 5L)
})

test_that("hd_guardian returns NULL-headline as NA not error (F4 defensive extraction)", {
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  body_json <- jsonlite::toJSON(list(
    response = list(
      status = "ok",
      pages  = 1L,
      results = list(
        list(
          webPublicationDate = "2024-06-01T10:00:00Z",
          sectionName        = "Business",
          webUrl             = "https://www.theguardian.com/test",
          fields             = list(wordcount = "99")  # headline key absent
        )
      )
    )
  ), auto_unbox = TRUE)

  fake <- function(req) {
    httr2::response(
      status_code = 200L,
      headers     = list(`Content-Type` = "application/json"),
      body        = charToRaw(body_json)
    )
  }

  result <- httr2::with_mocked_responses(fake, {
    hd_guardian("test", from = "2024-01-01", max_pages = 1L)
  })

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 1L)
  expect_true(is.na(result$headline[[1L]]))
  expect_equal(result$wordcount[[1L]], 99L)
})

# ── Three outcomes (#1242): rows, a real "no articles", or an abort ────────────
# Every test passes an explicit sentinel key (no 1 s sleep, no network) and
# asserts the key never reaches a message.

.gdn_key <- "SENTINELKEY123"

.gdn_resp <- function(status = 200L, body = "{}") {
  httr2::response(
    status_code = status,
    headers     = list(`Content-Type` = "application/json"),
    body        = charToRaw(body)
  )
}

.gdn_page_json <- function(pages = 1L, n = 1L, status = "ok") {
  results <- lapply(seq_len(n), function(i) {
    list(
      webPublicationDate = "2024-06-01T10:00:00Z",
      sectionName        = "Business",
      webUrl             = paste0("https://www.theguardian.com/business/", i),
      fields             = list(headline = paste("H", i), wordcount = "10")
    )
  })
  as.character(jsonlite::toJSON(
    list(response = list(status = status, pages = pages, results = results)),
    auto_unbox = TRUE
  ))
}

test_that("a 403 on page 1 aborts with the status, not the key", {
  skip_if_not_installed("httr2")
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(403L, "{}"),
    expect_error(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L),
      class = "hd_guardian_http_error"
    )
  )
  expect_match(conditionMessage(err), "403", fixed = TRUE)
  expect_match(conditionMessage(err), "refused", fixed = TRUE)
  expect_false(grepl(.gdn_key, conditionMessage(err), fixed = TRUE))
  expect_false(grepl("errored", conditionMessage(err), fixed = TRUE))
})

test_that("a refused default key says no key is set", {
  skip_if_not_installed("httr2")
  # the default key is the literal word "test", which is not a secret; the 1 s
  # sleep only runs between pages, and this call stops at page 1
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(401L, "{}"),
    expect_error(hd_guardian("recession", api_key = "test"), class = "hd_guardian_http_error")
  )
  expect_match(conditionMessage(err), "No GUARDIAN_API_KEY is set", fixed = TRUE)
})

test_that("a 429 aborts with the same class and says rate limit", {
  skip_if_not_installed("httr2")
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(429L, "{}"),
    expect_error(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L),
      class = "hd_guardian_http_error"
    )
  )
  expect_match(conditionMessage(err), "rate limit", fixed = TRUE)
  expect_false(grepl(.gdn_key, conditionMessage(err), fixed = TRUE))
})

test_that("a 200 with a body that is not JSON is a bad response", {
  skip_if_not_installed("httr2")
  expect_error(
    httr2::with_mocked_responses(
      function(req) .gdn_resp(200L, "<html>maintenance</html>"),
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L)
    ),
    class = "hd_guardian_bad_response"
  )
})

test_that("a 200 whose status is not ok, or has no response, is a bad response", {
  skip_if_not_installed("httr2")
  expect_error(
    httr2::with_mocked_responses(
      function(req) .gdn_resp(200L, .gdn_page_json(status = "error")),
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L)
    ),
    class = "hd_guardian_bad_response"
  )
  expect_error(
    httr2::with_mocked_responses(
      function(req) .gdn_resp(200L, "{\"other\": 1}"),
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L)
    ),
    class = "hd_guardian_bad_response"
  )
})

test_that("a real no-articles answer is zero rows with the five typed columns", {
  skip_if_not_installed("httr2")
  body <- "{\"response\":{\"status\":\"ok\",\"total\":0,\"pages\":0,\"results\":[]}}"
  res <- httr2::with_mocked_responses(
    function(req) .gdn_resp(200L, body),
    hd_guardian("nothing", api_key = .gdn_key, max_pages = 1L)
  )
  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 0L)
  expect_identical(names(res), c("date", "headline", "section", "wordcount", "url"))
  expect_s3_class(res$date, "Date")
  expect_type(res$wordcount, "integer")
})

test_that("a failure on page 2 aborts instead of returning page 1's rows", {
  skip_if_not_installed("httr2")
  calls <- 0L
  fake <- function(req) {
    calls <<- calls + 1L
    if (calls == 1L) .gdn_resp(200L, .gdn_page_json(pages = 3L, n = 2L)) else .gdn_resp(500L, "{}")
  }
  expect_error(
    httr2::with_mocked_responses(
      fake,
      hd_guardian("recession", api_key = .gdn_key, max_pages = 3L)
    ),
    class = "hd_guardian_http_error"
  )
  expect_identical(calls, 2L)
})

test_that("more pages reported than max_pages warns with both numbers", {
  skip_if_not_installed("httr2")
  fake <- function(req) .gdn_resp(200L, .gdn_page_json(pages = 9L, n = 1L))
  w <- httr2::with_mocked_responses(
    fake,
    expect_warning(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 2L),
      class = "hd_guardian_truncated"
    )
  )
  expect_match(conditionMessage(w), "9", fixed = TRUE)
  expect_match(conditionMessage(w), "max_pages is 2", fixed = TRUE)
})

test_that("a transport error is re-raised without the key", {
  skip_if_not_installed("httr2")
  fake <- function(req) {
    stop(
      "Failed to perform HTTP request. Could not resolve host: ",
      "https://content.guardianapis.com/search?q=x&api-key=", .gdn_key,
      call. = FALSE
    )
  }
  err <- httr2::with_mocked_responses(
    fake,
    expect_error(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L),
      class = "hd_guardian_transport_error"
    )
  )
  msg <- conditionMessage(err)
  expect_false(grepl(.gdn_key, msg, fixed = TRUE))
  expect_match(msg, "content.guardianapis.com", fixed = TRUE)
  expect_match(msg, "recession", fixed = TRUE)
  expect_match(msg, "page 1", fixed = TRUE)
})

test_that("hd_guardian_monthly lets an abort through", {
  skip_if_not_installed("httr2")
  expect_error(
    httr2::with_mocked_responses(
      function(req) .gdn_resp(403L, "{}"),
      hd_guardian_monthly("recession", api_key = .gdn_key, max_pages = 1L)
    ),
    class = "hd_guardian_http_error"
  )
})

# ── Review fixes (#1242): the "no key" hint and a page-1 reply that claims pages ──

test_that("an empty key refused with 401 gets the no-key hint", {
  skip_if_not_installed("httr2")
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(401L, "{}"),
    expect_error(
      hd_guardian("recession", api_key = "", max_pages = 1L),
      class = "hd_guardian_http_error"
    )
  )
  expect_match(conditionMessage(err), "No GUARDIAN_API_KEY is set", fixed = TRUE)
})

test_that("a refused non-empty key gets no no-key hint and is never printed", {
  skip_if_not_installed("httr2")
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(401L, "{}"),
    expect_error(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L),
      class = "hd_guardian_http_error"
    )
  )
  expect_false(grepl("No GUARDIAN_API_KEY is set", conditionMessage(err), fixed = TRUE))
  expect_false(grepl(.gdn_key, conditionMessage(err), fixed = TRUE))
})

test_that("page 1 with no results but pages claimed is a bad response", {
  skip_if_not_installed("httr2")
  body <- "{\"response\":{\"status\":\"ok\",\"total\":0,\"pages\":3,\"results\":[]}}"
  err <- httr2::with_mocked_responses(
    function(req) .gdn_resp(200L, body),
    expect_error(
      hd_guardian("recession", api_key = .gdn_key, max_pages = 1L),
      class = "hd_guardian_bad_response"
    )
  )
  expect_false(grepl(.gdn_key, conditionMessage(err), fixed = TRUE))
})

test_that("a genuine zero (pages 0, empty results) is still the typed empty table", {
  skip_if_not_installed("httr2")
  body <- "{\"response\":{\"status\":\"ok\",\"total\":0,\"pages\":0,\"results\":[]}}"
  res <- httr2::with_mocked_responses(
    function(req) .gdn_resp(200L, body),
    hd_guardian("nothing", api_key = .gdn_key, max_pages = 1L)
  )
  expect_identical(nrow(res), 0L)
  expect_identical(names(res), c("date", "headline", "section", "wordcount", "url"))
})
