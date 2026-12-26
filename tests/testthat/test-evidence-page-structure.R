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
