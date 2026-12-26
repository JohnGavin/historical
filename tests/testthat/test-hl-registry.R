testthat::local_edition(3)

# The Hyperliquid tables in hd_datasets() follow HL_HIST_TABLES, their one home
# (scripts/hl_history_guard.R) (#863, #870). Names and date columns are derived
# from that table here, so a new table or a changed `when` fails this test.

source(here::here("scripts", "hl_history_guard.R"))

.reg <- function() {
  skip_if_not_installed("pkgload")
  suppressPackageStartupMessages(
    pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  )
  hd_datasets()
}

# The two stated exceptions to "date_column is the `when` of HL_HIST_TABLES".
.hl_date_exceptions <- c(
  # `when` is time_ms (epoch milliseconds); `time` is the timestamp of the same instant.
  hl_perp_funding = "time",
  # `when` is NA only because the table's minimum may move; fetched_at is rewritten every run.
  hl_perp_dexs = "fetched_at"
)

test_that("the registry holds exactly the HL_HIST_TABLES tables as hl_<table>", {
  reg <- .reg()
  hl <- grep("^hl_", names(reg), value = TRUE)
  expect_setequal(hl, paste0("hl_", HL_HIST_TABLES$table))
  expect_equal(length(hl), 14L)
})

test_that("each hl_ date_column is the `when` column, except the two stated exceptions", {
  reg <- .reg()
  for (i in seq_len(nrow(HL_HIST_TABLES))) {
    nm <- paste0("hl_", HL_HIST_TABLES$table[i])
    want <- if (nm %in% names(.hl_date_exceptions)) .hl_date_exceptions[[nm]] else HL_HIST_TABLES$when[i]
    got <- reg[[nm]]$date_column
    expect_identical(got, as.character(want), info = nm)
  }
  # hl_perp_markets has only a carried-forward timestamp, so it stays NA.
  expect_true(is.na(reg$hl_perp_markets$date_column))
})

test_that("each hl_ entry is weekly, in the schema, and addressed through hd_base_url()", {
  reg <- .reg()
  for (nm in grep("^hl_", names(reg), value = TRUE)) {
    e <- reg[[nm]]
    expect_identical(e$expected_update_days, 7L, info = nm)
    expect_match(e$url, sprintf("^hf://datasets/.+/hyperliquid/%s\\.parquet$",
                                sub("^hl_", "", nm)), info = nm)
    if (!is.na(e$date_column)) expect_true(e$date_column %in% e$schema, info = nm)
  }
  withr::with_envvar(c(HD_HF_REPO = "someone/else"), {
    expect_match(hd_datasets()$hl_perp_daily$url, "^hf://datasets/someone/else/hyperliquid/")
  })
})

test_that("perpetual descriptions say synthetic exposure with funding, not ownership", {
  reg <- .reg()
  for (nm in grep("^hl_perp_", names(reg), value = TRUE)) {
    expect_match(reg[[nm]]$description, "synthetic exposure", info = nm)
    expect_match(reg[[nm]]$description, "not ownership", info = nm)
  }
})
