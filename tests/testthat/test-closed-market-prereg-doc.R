testthat::local_edition(3)
# docs/prereg/closed-market-hourly-1080.md (#1080, #1090): every derived figure and
# constant in the document is generated from committed inputs, and the frozen
# population is pinned by hash. COUNTS and labels only: no premium or return value.

source(here::here("R/hl_closed_market.R"))

.cm_doc <- function() here::here("docs", "prereg", "closed-market-hourly-1080.md")
.cm_pop <- function() here::here("data", "hl_xyz_us_markets.csv")
.cm_cnt <- function() here::here("data", "hl_closed_market_counts.csv")

.cm_figs <- function() {
  pop <- utils::read.csv(.cm_pop(), stringsAsFactors = FALSE)
  cnt <- utils::read.csv(.cm_cnt(), stringsAsFactors = FALSE, colClasses = "character")
  cm_doc_figures(pop, cnt, .cm_pop())
}

test_that("every figure and constant in the document equals its generated value", {
  testthat::skip_if_not_installed("digest")
  bad <- cm_check_doc_figures(readLines(.cm_doc(), warn = FALSE), .cm_figs())
  expect_equal(nrow(bad), 0L, info = paste(capture.output(print(bad)), collapse = "\n"))
})

test_that("the checker goes red on a hand-edited, removed or invented figure [PLANTED]", {
  testthat::skip_if_not_installed("digest")
  fig <- .cm_figs()
  doc <- readLines(.cm_doc(), warn = FALSE)
  # a hand edit of a generated number
  k <- "n_eff"
  edited <- sub(sprintf("<!--fig:%s-->[^<]*<!--/fig-->", k),
                sprintf("<!--fig:%s-->%s<!--/fig-->", k, "999"), doc)
  expect_false(identical(edited, doc))
  r <- cm_check_doc_figures(edited, fig)
  expect_true(any(r$key == k & r$problem == "differs"))
  # a figure that disappeared from the document
  gone <- gsub(sprintf("<!--fig:%s-->[^<]*<!--/fig-->", "mde"), "0.151", doc)
  expect_true(any(cm_check_doc_figures(gone, fig)$problem == "not in document"))
  # a span with a key nothing generates
  odd <- c(doc, "<!--fig:no_such_figure-->1<!--/fig-->")
  expect_true(any(cm_check_doc_figures(odd, fig)$problem == "unknown key"))
})

test_that("the document's population hash equals the committed file's sha256", {
  testthat::skip_if_not_installed("digest")
  doc <- paste(readLines(.cm_doc(), warn = FALSE), collapse = "\n")
  m <- regmatches(doc, regexec("<!--fig:population_sha256-->([0-9a-f]{64})<!--/fig-->", doc))[[1]]
  expect_length(m, 2L)
  expect_identical(m[[2]], digest::digest(file = .cm_pop(), algo = "sha256"))
  # [PLANTED] one changed byte in a copy gives a different hash, so a changed list fails
  tmp <- tempfile(fileext = ".csv")
  txt <- readLines(.cm_pop(), warn = FALSE)
  txt[2] <- sub("xyz:", "xyz;", txt[2], fixed = TRUE)
  writeLines(txt, tmp)
  expect_false(identical(m[[2]], digest::digest(file = tmp, algo = "sha256")))
})

test_that("the survivorship statement matches the committed list", {
  pop <- utils::read.csv(.cm_pop(), stringsAsFactors = FALSE)
  # every delisted market is unclassified and so outside the population
  expect_true(all(is.na(pop$in_scope[pop$is_delisted %in% TRUE])))
  expect_equal(sum(pop$is_delisted %in% TRUE & pop$in_scope %in% TRUE), 0L)
  expect_true(sum(pop$is_delisted %in% TRUE) > 0L)
  # in-scope markets are the only population
  expect_true(all(pop$source[is.na(pop$in_scope)] == "# MANUAL: no source"))
})

test_that("the document states the refutation branch and the survivor caveat", {
  doc <- paste(readLines(.cm_doc(), warn = FALSE), collapse = "\n")
  expect_match(doc, "wrong\\s+sign")
  expect_match(doc, "survivor_only_population")
  expect_match(doc, "FAIL is reachable only through rule 5")
})
