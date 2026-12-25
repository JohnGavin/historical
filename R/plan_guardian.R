# Plan: Guardian Open Platform news sentiment (#89, #1242)
#
# Reads the Guardian business-article counts that the weekly GitHub job
# (.github/workflows/data-poll.yml, scripts/fetch_guardian.R) fetches with a
# real key and commits as data/raw/guardian_monthly.parquet. The pipeline makes
# no Guardian API call and needs no key.
#
# Known limits (#1253): the file only changes when a new month first appears,
# each month is frozen at the count from the week it first appeared (the first
# month is partial), and each weekly fetch is capped at 1,000 articles per
# keyword, so these are capped samples, not true article counts.
#
# Upstream: data/raw/guardian_monthly.parquet (weekly job)
# Downstream: compare with plan_nyt_sentiment, correlate with SPY/STOXX
#
# Naming convention: gdn_*
# Total targets: 6

plan_guardian <- function() {
  list(

    # ── Parameters ──────────────────────────────────────────────────────
    # keywords and from-date are the same as the weekly fetch uses.
    targets::tar_target(gdn_params, {
      list(
        keywords = c("recession", "inflation", "interest rate",
                     "stock market", "central bank", "trade war"),
        from     = "2020-01-01"
      )
    }),

    # ── Committed weekly file ───────────────────────────────────────────
    targets::tar_target(gdn_file, here::here("data", "raw", "guardian_monthly.parquet"),
                        format = "file"),

    # ── Monthly keyword counts ──────────────────────────────────────────
    targets::tar_target(gdn_monthly_counts, {

      if (!file.exists(gdn_file)) {
        cli::cli_abort(c(
          "x" = "Guardian counts file not found at {gdn_file}.",
          "i" = "The weekly data-poll job writes it."
        ))
      }

      raw <- arrow::read_parquet(gdn_file)

      needed <- c("year_month", "keyword", "n_articles")
      missing_cols <- setdiff(needed, names(raw))
      if (length(missing_cols) > 0L) {
        cli::cli_abort(c(
          "x" = "Guardian counts file lacks column{?s}: {missing_cols}.",
          "i" = "Expected year_month, keyword and n_articles."
        ))
      }

      bad_month <- is.na(raw$year_month) | !grepl("^[0-9]{4}-[0-9]{2}$", raw$year_month)
      if (any(bad_month)) {
        cli::cli_abort(c(
          "x" = "{sum(bad_month)} row{?s} of the Guardian counts file ha{?s/ve} a year_month that is not YYYY-MM.",
          "i" = "First bad value: {.val {raw$year_month[bad_month][[1L]]}}."
        ))
      }

      counts <- raw[, needed] |>
        dplyr::filter(
          keyword %in% gdn_params$keywords,
          year_month >= substr(gdn_params$from, 1, 7)
        ) |>
        dplyr::arrange(keyword, year_month) |>
        tibble::as_tibble()

      if (nrow(counts) == 0L) {
        cli::cli_abort(c(
          "x" = "No Guardian counts for any of {length(gdn_params$keywords)} keywords since {gdn_params$from}.",
          "i" = "The counts file has {nrow(raw)} row{?s}, none of them in range."
        ))
      }

      counts
    }),

    # ── Summary by keyword ──────────────────────────────────────────────
    targets::tar_target(gdn_summary, {
      if (is.null(gdn_monthly_counts) || nrow(gdn_monthly_counts) == 0L) {
        cli::cli_abort(
          "No stored Guardian counts (gdn_monthly_counts is empty); nothing to summarise."
        )
      }

      gdn_monthly_counts |>
        dplyr::group_by(keyword) |>
        dplyr::summarise(
          n_months       = dplyr::n(),
          total_articles = sum(n_articles),
          mean_per_month = round(mean(n_articles), 1),
          max_month      = year_month[which.max(n_articles)],
          max_count      = max(n_articles),
          .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(total_articles))
    }),

    # ── Correlation with SPY returns ────────────────────────────────────
    targets::tar_target(gdn_vs_spy, {
      if (is.null(gdn_monthly_counts) || nrow(gdn_monthly_counts) == 0L) {
        cli::cli_abort(
          "No stored Guardian counts (gdn_monthly_counts is empty); no correlation to compute."
        )
      }

      # Get SPY monthly returns. A failed read fails this target.
      spy <- hd_ohlcv("SPY", from = gdn_params$from, collect = TRUE) |>
        dplyr::mutate(
          year_month = format(as.Date(date), "%Y-%m")
        ) |>
        dplyr::group_by(year_month) |>
        dplyr::summarise(
          spy_return = (dplyr::last(adjusted_close) / dplyr::first(adjusted_close) - 1) * 100,
          .groups = "drop"
        )

      # Pivot keyword counts wide, join with SPY
      wide <- gdn_monthly_counts |>
        tidyr::pivot_wider(
          names_from = keyword,
          values_from = n_articles,
          values_fill = 0L
        )

      merged <- dplyr::inner_join(wide, spy, by = "year_month")

      # Compute correlations for each keyword
      kw_cols <- setdiff(names(merged), c("year_month", "spy_return"))
      cors <- vapply(kw_cols, function(kw) {
        stats::cor(merged[[kw]], merged$spy_return,
                   use = "complete.obs", method = "spearman")
      }, numeric(1))

      tibble::tibble(
        keyword     = names(cors),
        spearman_r  = round(cors, 3),
        n_months    = nrow(merged),
        signal      = dplyr::case_when(
          abs(cors) >= 0.3 ~ "moderate",
          abs(cors) >= 0.15 ~ "weak",
          TRUE ~ "none"
        )
      ) |>
        dplyr::arrange(dplyr::desc(abs(spearman_r)))
    }),

    # ── Caption ─────────────────────────────────────────────────────────
    targets::tar_target(gdn_caption, {
      if (is.null(gdn_summary) || nrow(gdn_summary) == 0L) {
        cli::cli_abort(
          "No Guardian summary (gdn_summary is empty); no caption to write."
        )
      }

      n_kw <- nrow(gdn_summary)
      total <- sum(gdn_summary$total_articles)

      paste0(
        n_kw, " keywords tracked, ", format(total, big.mark = ","),
        " sampled Guardian business articles (capped weekly fetches, ",
        "not a full article count; see #1253). ",
        "Source: Guardian Open Platform API (content.guardianapis.com), ",
        "read from the committed weekly file. ",
        "UK/international focus complements NYT (US-centric)."
      )
    })
  )
}
