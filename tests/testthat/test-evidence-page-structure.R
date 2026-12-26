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
