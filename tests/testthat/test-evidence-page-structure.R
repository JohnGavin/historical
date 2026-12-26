testthat::local_edition(3)
# Structure of the Evidence page source. The page keeps its tabs (the owner
# asked for tabs in PR #792), opens on the key finding, keeps the
# #historical-evidence address that jst-dashboard.qmd redirects to, drops the
# duplicate font and theme buttons (vignette-shared.js provides them), and
# types no numbers of its own.

.src <- function() {
  readLines(here::here("docs", "evidence.qmd"), warn = FALSE)
}

testthat::test_that("the page keeps its tabs and opens on the key finding", {
  src <- .src()
  testthat::expect_true(any(grepl("{.panel-tabset}", src, fixed = TRUE)))
  tabs <- grep("^## ", src, value = TRUE)
  testthat::expect_match(tabs[1], "Key finding")
  testthat::expect_false(any(grepl("Negative Results", tabs, fixed = TRUE)))
})

testthat::test_that("the #historical-evidence address still exists in the source", {
  testthat::expect_true(any(grepl("{#historical-evidence}", .src(), fixed = TRUE)))
})

testthat::test_that("the page adds no font or theme buttons of its own", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("ui-controls", src, fixed = TRUE))
  testthat::expect_false(grepl("font-up", src, fixed = TRUE))
  testthat::expect_false(grepl("theme-toggle", src, fixed = TRUE))
})

testthat::test_that("the page reads its numbers from targets and silences nothing", {
  src <- paste(.src(), collapse = "\n")
  for (nm in c("jst_country_table", "jst_germany_hyperinflation", "jst_equity_premium", "jst_summary")) {
    testthat::expect_true(grepl(paste0('safe_tar_read("', nm, '")'), src, fixed = TRUE), info = nm)
  }
  testthat::expect_false(grepl("suppressWarnings", src, fixed = TRUE))
  # Germany's t-statistics are derived, never typed on the page.
  testthat::expect_false(grepl("1.57", src, fixed = TRUE))
  testthat::expect_false(grepl("3.68", src, fixed = TRUE))
})

testthat::test_that("table text is body text and the shared stylesheet's rules are not repeated", {
  src <- paste(.src(), collapse = "\n")
  # No smaller table type, no second overflow rule (vignette-shared.css has it).
  testthat::expect_false(grepl("table.dataTable { font-size", src, fixed = TRUE))
  testthat::expect_false(grepl("dataTables_wrapper { overflow-x", src, fixed = TRUE))
})

testthat::test_that("countries are shown by name, from the data, never by three-letter code", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_true(grepl("Country = country", src, fixed = TRUE))
  testthat::expect_false(grepl("Country = iso", src, fixed = TRUE))
  testthat::expect_true(grepl("y = country", src, fixed = TRUE))
  testthat::expect_false(grepl("y = iso", src, fixed = TRUE))
  testthat::expect_false(grepl("capped$iso", src, fixed = TRUE))
})

testthat::test_that("the hyperinflation years are derived, not typed as '1922-23' or 'two years'", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("1922-23", src, fixed = TRUE))
  testthat::expect_false(grepl("two years", src, fixed = TRUE))
  testthat::expect_false(grepl("1923", src, fixed = TRUE))
})

testthat::test_that("the heatmap's capped-cell list appears once (the caption), not also in the text", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("`r capped_txt`", src, fixed = TRUE))
  testthat::expect_equal(lengths(regmatches(src, gregexpr("capped_txt", src, fixed = TRUE))), 2L)
  # one definition and one use (the figure caption)
})

testthat::test_that("the portal card and the dashboard table describe the page as it is", {
  card <- readLines(here::here("docs", "index.qmd"), warn = FALSE)
  card <- paste(card[grepl("equity premium", card, ignore.case = TRUE)], collapse = "\n")
  testthat::expect_false(grepl("crisis timeline", card, ignore.case = TRUE))
  dash <- paste(readLines(here::here("docs", "DASHBOARDS.md"), warn = FALSE), collapse = "\n")
  row <- regmatches(dash, regexpr("\\| `evidence\\.qmd`[^\n]*", dash))
  testthat::expect_false(grepl("crisis timeline|crisis-frequency|Negative Results", row))
})

testthat::test_that("the page makes no claim about what happened after 1922 (the data shows a larger 1923 return and +4% in 1924)", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("fell back", src, fixed = TRUE))
})

testthat::test_that("year_list() has one home (R/plan_jst.R) and failing_names is gone", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("year_list <- function", src, fixed = TRUE))
  testthat::expect_true(grepl("jst_year_list(", src, fixed = TRUE))
  testthat::expect_false(grepl("failing_names", src, fixed = TRUE))
})

testthat::test_that("the Notes link to plan_jst.R is derived from the file, not a typed line number", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_true(grepl("R/plan_jst.R#L`r plan_jst_line`", src, fixed = TRUE))
  testthat::expect_false(grepl("plan_jst.R#L[0-9]", src))
  lines <- readLines(here::here("R", "plan_jst.R"), warn = FALSE)
  testthat::expect_length(grep("^plan_jst <- function", lines), 1L)
})

testthat::test_that("the toggle offset and the A-/A+ placement live in the shared stylesheet, not in the page", {
  css <- paste(readLines(here::here("docs", "vignette-shared.css"), warn = FALSE), collapse = "\n")
  testthat::expect_true(grepl(".quarto-color-scheme-toggle.top-right { top: 52px; }", css, fixed = TRUE))
  testthat::expect_true(grepl(".quarto-color-scheme-toggle.top-right + .hd-font-controls", css, fixed = TRUE))
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("hd-font-controls", src, fixed = TRUE))
  testthat::expect_false(grepl("top-right", src, fixed = TRUE))
})

testthat::test_that("vignette-shared.js waits for a toggle that Quarto adds after DOMContentLoaded", {
  js <- paste(readLines(here::here("docs", "vignette-shared.js"), warn = FALSE), collapse = "\n")
  testthat::expect_true(grepl("MutationObserver", js, fixed = TRUE))
  # the observer is bounded
  testthat::expect_true(grepl("obs.disconnect()", js, fixed = TRUE))
  testthat::expect_true(grepl("setTimeout", js, fixed = TRUE))
})
