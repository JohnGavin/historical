# Plan: JST Macrohistory Database Analysis (#98 Phase 2)
#
# Analyzes 155-year global asset returns from the Jordà-Schularick-Taylor
# database: equity premium by country/decade, comparison with FF factors,
# cross-geography pervasiveness tests.
#
# Upstream: none (hd_jst() fetches from macrohistory.net)
# Downstream: vignettes, cross-geography-pervasiveness rule validation
#
# Naming convention: jst_*
# Total targets: 8

# Units: JST returns and rates are fractions (0.06 = 6%). Every premium in the
# targets below is in PERCENT (fraction x 100), and rounding is the LAST step:
# the pervasiveness test and the Sharpe ratio are computed from unrounded
# values (rounding first turned a 0.4% premium into 0 and a Sharpe into 0/0).

# Germany's 1922-23 hyperinflation years. Only a year with BOTH an equity return
# and a bill rate enters the premium, so which of these is in the sample is
# worked out from the data (1923 has no bill rate: only 1922 is in the sample).
JST_HYPERINFLATION_YEARS <- c(1922L, 1923L)

# "1922", "1922 and 1923", "1922, 1923 and 1924".
jst_year_list <- function(years) {
  years <- as.character(sort(years))
  n <- length(years)
  if (n <= 1L) return(years)
  paste0(paste(years[-n], collapse = ", "), " and ", years[n])
}

# Country name for every code, taken from the database's own `country` column.
# A code with no name, or with more than one, is an error rather than a guess.
jst_country_names <- function(jst_raw) {
  if (!"country" %in% names(jst_raw)) {
    cli::cli_abort(c(
      "x" = "The JST data has no {.field country} column.",
      "i" = "Country names are read from it; codes alone are not shown."
    ))
  }
  by_iso <- split(jst_raw$country, jst_raw$iso)
  n_names <- vapply(by_iso, function(x) length(unique(x[!is.na(x) & nzchar(x)])), integer(1))
  bad <- names(by_iso)[n_names != 1L]
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "x" = "Each country code needs exactly one name; these do not have one: {.val {bad}}.",
      "i" = "Names come from the {.field country} column of the JST data."
    ))
  }
  out <- vapply(by_iso, function(x) unique(x[!is.na(x) & nzchar(x)]), character(1))
  out[sort(names(out))]
}

# Add a `country` column (name) right after `iso`.
jst_add_country <- function(x, jst_raw) {
  nm <- jst_country_names(jst_raw)
  x$country <- unname(nm[x$iso])
  dplyr::relocate(x, country, .after = iso)
}

# Stops when the equity return or the bill rate looks like a percentage instead
# of a fraction (JST stores 0.06 for 6%). On the real data the median absolute
# values are about 0.12 and 0.04; in percent they would be about 12 and 4.
jst_check_units <- function(jst_raw) {
  med <- vapply(
    c("eq_tr", "bill_rate"),
    function(col) {
      v <- jst_raw[[col]]
      if (is.null(v) || all(is.na(v))) return(NA_real_)
      stats::median(abs(v), na.rm = TRUE)
    },
    numeric(1)
  )
  empty <- names(med)[is.na(med)]
  if (length(empty) > 0L) {
    cli::cli_abort(c(
      "x" = "JST data: cannot check units: no values in {.field {empty}}.",
      "i" = "JST returns and rates are fractions (0.06 = 6%); the check needs at least one value."
    ))
  }
  big <- names(med)[med > 1]
  if (length(big) > 0L) {
    cli::cli_abort(c(
      "x" = "{.field {big}} look like percentages: median absolute value {.val {signif(med[big], 3)}}.",
      "i" = "JST returns and rates must be fractions (0.06 = 6%); do not divide or multiply them."
    ))
  }
  invisible(jst_raw)
}

# Equity premium in percent for every country-year with both inputs present.
jst_premium_years <- function(jst_raw) {
  jst_check_units(jst_raw)
  jst_raw |>
    dplyr::filter(!is.na(eq_tr), !is.na(bill_rate)) |>
    dplyr::mutate(equity_premium = 100 * (eq_tr - bill_rate))
}

# Full-sample statistics per group. `d` needs columns grp, year, equity_premium
# (percent, unrounded). The pass test uses unrounded statistics; rounding is
# applied only to what is shown.
jst_premium_stats <- function(d) {
  d |>
    dplyr::group_by(grp) |>
    dplyr::summarise(
      from_year = min(year),
      to_year = max(year),
      n_years = dplyr::n(),
      mean_premium = mean(equity_premium),
      sd_premium = stats::sd(equity_premium),
      t_stat = mean_premium / (sd_premium / sqrt(n_years)),
      pct_positive = 100 * mean(equity_premium > 0),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      # Pervasive = positive mean premium, t > 2, majority positive years.
      # A group with too few years to give a t-statistic does not pass.
      pervasive = dplyr::coalesce(
        mean_premium > 0 & t_stat > 2 & pct_positive > 50, FALSE
      ),
      mean_premium = round(mean_premium, 2),
      sd_premium = round(sd_premium, 2),
      t_stat = round(t_stat, 2),
      pct_positive = round(pct_positive, 1)
    )
}

plan_jst <- function() {
  list(

    # ── Load JST data ─────────────────────────────────────────────────────
    targets::tar_target(jst_raw, {
      hd_jst(cache = TRUE)
    }),

    # ── Equity premium by country and decade (percent) ────────────────────
    # Key metric: eq_tr - bill_rate (equity total return minus short rate)
    targets::tar_target(jst_equity_premium, {
      jst_premium_years(jst_raw) |>
        dplyr::mutate(decade = floor(year / 10) * 10) |>
        dplyr::group_by(iso, decade) |>
        dplyr::summarise(
          n_years = dplyr::n(),
          mean_raw = mean(equity_premium),
          sd_raw = stats::sd(equity_premium),
          min_raw = min(equity_premium),
          max_raw = max(equity_premium),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          # Sharpe (return per unit of risk) from the unrounded mean and sd
          sharpe = round(mean_raw / sd_raw, 2),
          mean_premium = round(mean_raw, 2),
          sd_premium = round(sd_raw, 2),
          min_premium = round(min_raw, 2),
          max_premium = round(max_raw, 2)
        ) |>
        dplyr::select(
          iso, decade, n_years, mean_premium, sd_premium,
          min_premium, max_premium, sharpe
        ) |>
        dplyr::arrange(iso, decade) |>
        jst_add_country(jst_raw)
    }),

    # ── Cross-geography pervasiveness: is equity premium positive everywhere? ──
    targets::tar_target(jst_pervasiveness, {
      # Full-sample equity premium by country, in percent
      jst_premium_years(jst_raw) |>
        dplyr::mutate(grp = iso) |>
        jst_premium_stats() |>
        dplyr::rename(iso = grp) |>
        dplyr::arrange(dplyr::desc(mean_premium)) |>
        jst_add_country(jst_raw)
    }),

    # ── Germany with and without the hyperinflation year in the sample ─────
    # Germany is the failing country whose result flips without the 1922
    # hyperinflation year (other countries fail too; this target does not test
    # them). 1923 has no bill rate, so it was never in the calculation. Both rows are computed with the same function; with no
    # hyperinflation year in the sample there is one row.
    targets::tar_target(jst_germany_hyperinflation, {
      deu <- jst_premium_years(jst_raw) |>
        dplyr::filter(iso == "DEU")
      removed <- sort(intersect(JST_HYPERINFLATION_YEARS, deu$year))
      excl_label <- paste0("Excluding ", jst_year_list(removed))
      groups <- dplyr::mutate(deu, grp = "All years")
      if (length(removed) > 0L) {
        groups <- dplyr::bind_rows(
          groups,
          deu |>
            dplyr::filter(!year %in% removed) |>
            dplyr::mutate(grp = excl_label)
        )
      }
      groups |>
        jst_premium_stats() |>
        dplyr::rename(sample = grp) |>
        dplyr::mutate(
          sample = factor(sample, levels = c("All years", excl_label))
        ) |>
        dplyr::arrange(sample) |>
        dplyr::mutate(sample = as.character(sample))
    }),

    # ── Financial crisis detection (crisisJST indicator) ──────────────────
    targets::tar_target(jst_crises, {
      jst_raw |>
        dplyr::filter(crisisJST == 1) |>
        dplyr::select(iso, year) |>
        dplyr::arrange(iso, year) |>
        dplyr::group_by(iso) |>
        dplyr::summarise(
          n_crises = dplyr::n(),
          crisis_years = paste(year, collapse = ", "),
          .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(n_crises))
    }),

    # ── One row per country: premium statistics plus crisis count and years ──
    # Countries with no crisis year get 0 and an empty string.
    targets::tar_target(jst_country_table, {
      jst_pervasiveness |>
        dplyr::left_join(jst_crises, by = "iso") |>
        dplyr::mutate(
          n_crises = dplyr::coalesce(n_crises, 0L),
          crisis_years = dplyr::coalesce(crisis_years, "")
        ) |>
        dplyr::arrange(dplyr::desc(mean_premium))
    }),

    # ── Summary for dashboard caption ─────────────────────────────────────
    targets::tar_target(jst_summary, {
      n_countries <- length(unique(jst_raw$iso))
      year_range <- range(jst_raw$year, na.rm = TRUE)
      n_obs <- nrow(jst_raw)

      pervasive_countries <- sum(jst_pervasiveness$pervasive, na.rm = TRUE)
      total_countries <- nrow(jst_pervasiveness)

      # Which of Germany's hyperinflation years are in the premium sample, which
      # are left out because there is no bill rate, and the nominal share return
      # (percent) of the ones in the sample.
      deu_tested <- jst_premium_years(jst_raw) |>
        dplyr::filter(iso == "DEU")
      deu_raw <- jst_raw |>
        dplyr::filter(iso == "DEU", year %in% JST_HYPERINFLATION_YEARS)
      in_sample <- sort(intersect(JST_HYPERINFLATION_YEARS, deu_tested$year))
      no_bill <- sort(deu_raw$year[is.na(deu_raw$bill_rate)])
      ret <- deu_tested[deu_tested$year %in% in_sample, ]

      list(
        n_countries = n_countries,
        year_range = year_range,
        n_obs = n_obs,
        pervasive_count = pervasive_countries,
        pervasive_total = total_countries,
        # Countries that fail the test, and countries in the data with no
        # equity return or no bill rate (so they cannot be tested).
        failing = sort(jst_pervasiveness$iso[!jst_pervasiveness$pervasive]),
        untested = sort(setdiff(unique(jst_raw$iso), jst_pervasiveness$iso)),
        country_names = jst_country_names(jst_raw),
        hyperinflation_in_sample = as.integer(in_sample),
        hyperinflation_no_bill_rate = as.integer(no_bill),
        hyperinflation_return = stats::setNames(100 * ret$eq_tr, ret$year)
      )
    })
  )
}
