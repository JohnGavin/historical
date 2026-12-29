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

# ---- Non-US Share Index tab (Refs #1178) ------------------------------------

.exus_tab <- function() {
  src <- .src()
  start <- grep("^## Non-US Share Index", src)
  end <- grep("^## Notes", src)
  testthat::expect_length(start, 1L)
  src[start:(end - 1L)]
}

testthat::test_that("the Non-US Share Index tab sits between the heatmap and the notes", {
  tabs <- grep("^## ", .src(), value = TRUE)[1:4]
  testthat::expect_equal(
    tabs, c("## Key finding", "## Equity Premium Heatmap", "## Non-US Share Index", "## Notes")
  )
})

testthat::test_that("the tab reads its numbers from the jst_exus targets", {
  src <- paste(.src(), collapse = "\n")
  for (nm in c("jst_exus_index", "jst_exus_check", "jst_exus_summary")) {
    testthat::expect_true(grepl(paste0('safe_tar_read("', nm, '")'), src, fixed = TRUE), info = nm)
  }
})

testthat::test_that("the tab's prose types no number: every figure is inline R from a target", {
  tab <- .exus_tab()
  # drop code chunks, then inline R, then look for digits
  in_chunk <- cumsum(grepl("^```\\{r", tab)) - cumsum(grepl("^```$", tab)) > 0
  prose <- tab[!in_chunk & !grepl("^```", tab)]
  prose <- gsub("`r [^`]*`", "", prose)
  testthat::expect_false(any(grepl("[0-9]", prose)), info = paste(prose[grepl("[0-9]", prose)], collapse = " | "))
})

testthat::test_that("the tab names countries, not codes, draws no pie and has a caption and alt text", {
  tab <- paste(.exus_tab(), collapse = "\n")
  testthat::expect_false(grepl("coord_polar|geom_bar|geom_col", tab))
  testthat::expect_true(grepl("fig-cap:", tab, fixed = TRUE))
  testthat::expect_true(grepl("fig-alt:", tab, fixed = TRUE))
  testthat::expect_true(grepl("Country = country", tab, fixed = TRUE))
  testthat::expect_false(grepl("Country = iso", tab, fixed = TRUE))
  testthat::expect_true(grepl("scale_y_log10", tab, fixed = TRUE))
  # same dark panel as the heatmap, so the chart reads in light and dark mode
  testthat::expect_true(grepl("#1a1a1a", tab, fixed = TRUE))
})

testthat::test_that("the licence notice and both citations are on the page, the data sources file and the hd_jst help", {
  page <- paste(.src(), collapse = "\n")
  ds <- paste(readLines(here::here("docs", "DATA_SOURCES.md"), warn = FALSE), collapse = "\n")
  help <- paste(readLines(here::here("packages", "historicaldata", "R", "jst.R"), warn = FALSE), collapse = "\n")
  rd <- paste(readLines(here::here("packages", "historicaldata", "man", "hd_jst.Rd"), warn = FALSE), collapse = "\n")
  for (txt in list(page, ds, help, rd)) {
    testthat::expect_true(grepl("CC BY-NC-SA 4.0", txt, fixed = TRUE))
    testthat::expect_true(grepl("Rate of Return on Everything", txt, fixed = TRUE))
    testthat::expect_true(grepl("Macrofinancial History and the New Business Cycle Facts", txt, fixed = TRUE))
  }
})

testthat::test_that("the Notes link the non-US code by a derived line number", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_true(grepl("R/plan_jst_exus.R#L`r plan_jst_exus_line`", src, fixed = TRUE))
})

testthat::test_that("the Non-US tab opens with the result, from the targets, before any explanation", {
  tab <- .exus_tab()
  first <- tab[nzchar(trimws(tab))][2]  # the line after the "## " heading
  testthat::expect_true(grepl('cagr(V[["rule"]], "equal", "whole")', first, fixed = TRUE))
  testthat::expect_true(grepl('cagr(V[["rule"]], "gdp", "whole")', first, fixed = TRUE))
  testthat::expect_true(grepl("before inflation and costs", first, fixed = TRUE))
  testthat::expect_true(grepl("research series, not a strategy", first, fixed = TRUE))
})

testthat::test_that("the version labels are plain words, defined once, and the table names each once", {
  src <- paste(.src(), collapse = "\n")
  tab <- paste(.exus_tab(), collapse = "\n")
  # the old jargon label is gone from the page and from the code that makes it
  testthat::expect_false(grepl("with the rule", src, fixed = TRUE))
  testthat::expect_false(grepl("main version", tab, fixed = TRUE))
  plan <- paste(readLines(here::here("R", "plan_jst_exus.R"), warn = FALSE), collapse = "\n")
  testthat::expect_false(grepl("with the rule", plan, fixed = TRUE))
  # each version label is defined once, as a bold list item
  for (key in c("rule", "booked", "left_out")) {
    pat <- paste0('- **`r V[["', key, '"]]`**', collapse = "")
    testthat::expect_equal(sum(grepl(pat, .exus_tab(), fixed = TRUE)), 1L, info = key)
  }
  # the versions table shows a version's name on its first row only
  testthat::expect_true(grepl('Version = c(v, rep("", length(exus_periods) - 1L))', tab, fixed = TRUE))
})

testthat::test_that("the named-years caption agrees with the reasons (no exchange rate in 1945)", {
  tab <- paste(.exus_tab(), collapse = "\n")
  testthat::expect_false(grepl("although the database has numbers", tab, fixed = TRUE))
  testthat::expect_true(grepl("Where the database has no exchange rate the year is unknown anyway", tab, fixed = TRUE))
})

testthat::test_that("every caption in the Non-US tab starts with a capital letter", {
  tab <- .exus_tab()
  caps <- tab[grepl("^#\\| (fig|tbl)-cap:", tab)]
  testthat::expect_gte(length(caps), 5L)
  first_char <- sub("^#\\| (fig|tbl)-cap: !expr 'paste0\\(\"(.).*$", "\\2", caps)
  testthat::expect_true(all(grepl("^[A-Z]$", first_char)), info = paste(caps, collapse = "\n"))
})

testthat::test_that("the licence note claims no consultation date, only the release and the build date", {
  src <- paste(.src(), collapse = "\n")
  testthat::expect_false(grepl("Consulted", src, fixed = TRUE))
  testthat::expect_true(grepl("Release 6 of the database and was built on", src, fixed = TRUE))
})

testthat::test_that("the country-count sentence does not repeat itself when the milestone count equals the final count", {
  tab <- paste(.exus_tab(), collapse = "\n")
  testthat::expect_true(grepl('ex$n_by_milestone == ex$n_countries', tab, fixed = TRUE))
  testthat::expect_true(grepl('paste0("all ", ex$n_countries, " by ", ex$milestone_year)', tab, fixed = TRUE))
  testthat::expect_true(grepl("the earliest decades rest on a handful of markets", tab, fixed = TRUE))
})

testthat::test_that("the chart subtitle starts with the version name, without a 'Version:' prefix", {
  tab <- paste(.exus_tab(), collapse = "\n")
  testthat::expect_false(grepl('paste0("Version: "', tab, fixed = TRUE))
  testthat::expect_true(grepl('subtitle = paste0(V[["rule"]], "; end of "', tab, fixed = TRUE))
})
