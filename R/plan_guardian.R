# Plan: Guardian Open Platform news sentiment (#89)
#
# Fetches UK/international financial news from the Guardian Content API.
# Free tier: 12 calls/sec (with key), 1 call/sec (test key).
# Full article text available (unlike NYT which gives snippets only).
#
# Upstream: none (independent data source)
# Downstream: compare with plan_nyt_sentiment, correlate with SPY/STOXX
#
# Naming convention: gdn_*
# Total targets: 5 (none when no GUARDIAN_API_KEY is set; see #1242)

# "set" when GUARDIAN_API_KEY has a value, else "absent". The value is never
# read into a message.
gdn_key_state <- function() {
  if (nzchar(Sys.getenv("GUARDIAN_API_KEY", ""))) "set" else "absent"
}

plan_guardian <- function() {
  # The default key "test" is now refused by the API (HTTP 401), and a fetch
  # that fails keeps the build red. With no key the targets are not defined.
  if (gdn_key_state() == "absent") {
    cli::cli_inform(
      "INDETERMINATE: no GUARDIAN_API_KEY, Guardian targets not defined"
    )
    return(list())
  }

  list(

    # ── Parameters ──────────────────────────────────────────────────────
    targets::tar_target(gdn_params, {
      list(
        keywords = c("recession", "inflation", "interest rate",
                     "stock market", "central bank", "trade war"),
        section  = "business",
        from     = "2020-01-01",
        to       = NULL  # up to today
      )
    }),

    # ── Monthly keyword counts ──────────────────────────────────────────
    targets::tar_target(gdn_monthly_counts, {

      results <- lapply(gdn_params$keywords, function(kw) {
        cli::cli_inform("Fetching Guardian: {kw}")
        hd_guardian_monthly(
          query   = kw,
          section = gdn_params$section,
          from    = gdn_params$from,
          to      = gdn_params$to
        )
      })

      counts <- dplyr::bind_rows(results)

      if (nrow(counts) == 0L) {
        cli::cli_abort(c(
          "x" = "No Guardian articles for any of {length(gdn_params$keywords)} keywords since {gdn_params$from}.",
          "i" = "That answer is not credible; it is treated as a failed fetch."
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
        " total Guardian business articles. ",
        "Source: Guardian Open Platform API (content.guardianapis.com). ",
        "UK/international focus complements NYT (US-centric). ",
        "Free tier: 12 calls/sec with developer key."
      )
    })
  )
}
