# Plan: yearly US-dollar index of shares outside the US, 1871 on (#1178)
#
# Built from the JST Macrohistory Database (Release 6), which hd_jst() already
# reads: yearly share total returns in local currency and exchange rates. A
# research series only: no strategy, no leaderboard row, no trading signal.
#
# Units: JST returns are fractions (0.06 = 6%). The country-year table
# (`jst_exus_returns`) keeps fractions, like the database; everything that is
# shown (index returns, the overlap check, the summary) is in PERCENT.
#
# Conversion to dollars. `xrusd` is local currency per dollar, so
#   dollar return = (1 + local return) * xrusd[t-1] / xrusd[t] - 1.
# A rising rate is a falling currency. The previous year's rate is used (not an
# average) because the rate is a year-end one in the years checked (UK 2008,
# 2016) and a year-average rate would mix two years.
#
# Gaps. A country-year is "unknown" when its share return or its exchange rate
# is missing, or when it is on the short named list below. The return from the
# last known year to the next known year is booked ONCE, in that next year; years
# with no local return inside the window count as 0%. The country is left out of
# the index and of the country count in its unknown years. Dropping Japan over
# 1946-47 and letting it back in 1948 would hide a loss of nearly everything in
# dollars (6.9 yen to the dollar in 1945, 238 in 1947), so the loss is booked.
# A country's first known year has a return too when the year before it has an
# exchange rate: the share return of year t covers the end of t-1 to the end of
# t, so one year is booked, weighted by the GDP of t-1. Without that rate (or
# for the first row of the data) it has none.
#
# Weights: equal, or the PRIOR year's real GDP (rgdpmad * pop, real GDP per head
# times population, one unit in every country). No look-ahead.
#
# Naming: jst_exus_*
# Total targets: 4

# The home market is not a constituent. Canada and Ireland have no share
# returns, so they drop out by themselves.
JST_EXUS_HOME <- "USA"

# Country-years treated as unknown although the database has numbers for them.
# The reasons are shown on the page and carry no figures (every figure on the
# page comes from a target).
JST_EXUS_NAMED_UNKNOWN <- data.frame(
  iso = "DEU",
  year = c(1923L, 1945L, 1946L, 1948L),
  reason = c(
    "the exchange rate is out of step with share prices in the currency-reform year",
    "the database has no exchange rate",
    "the exchange rate is out of step with share prices in the years around the currency reform",
    "the exchange rate is out of step with share prices in the currency-reform year"
  ),
  stringsAsFactors = FALSE
)

# The three versions of the series. `rule` is the main one. The labels are shown
# as they are in the chart, the tables and the captions; the page defines each
# once in plain words.
JST_EXUS_VERSIONS <- c(
  rule     = "Main version",
  booked   = "Germany's reform years not adjusted",
  left_out = "Japan left out over the gap"
)
JST_EXUS_MAIN_VERSION <- JST_EXUS_VERSIONS[["rule"]]
# Left out of the index over its gap, then re-entered with the one-year step: an
# upper bound for the gap, as the booked version is the lower bound.
JST_EXUS_LEFT_OUT <- "JPN"

# A dollar return above +150% or below -60% in one year is listed for a reader
# to judge; the limits themselves are not extreme.
JST_EXUS_EXTREME <- c(low = -0.6, high = 1.5)
# Index level at the end of the year before the first return.
JST_EXUS_BASE_LEVEL <- 100
# Subperiods of the compound-return table: the index is shown whole, before and
# from this year.
JST_EXUS_SPLIT_YEAR <- 1970L
# The year by which the number of countries with a return is reported.
JST_EXUS_MILESTONE_YEAR <- 1900L
# An example of a market the database cannot hold because it closed.
JST_EXUS_LOST_MARKET <- "Russia after 1917"
# Overlap comparison: the fund must be within this many percentage points a year
# of the GDP-weighted index, or market-size weights are proposed next.
JST_EXUS_GAP_POINTS <- 2
JST_EXUS_MIN_OVERLAP <- 3L

# Stops when the input cannot support the index: a missing column, returns that
# look like percentages, a country-year given twice, or a hole in the years of
# a country. A hole would silently turn a one-year step into a two-year one.
jst_exus_check_input <- function(jst_raw) {
  need <- c("iso", "year", "eq_tr", "eq_tr_interp", "xrusd", "rgdpmad", "pop")
  missing_cols <- setdiff(need, names(jst_raw))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "The JST data lacks {.field {missing_cols}}.",
      "i" = "The non-US share index needs {.field {need}}."
    ))
  }
  vals <- abs(jst_raw$eq_tr[!is.na(jst_raw$eq_tr)])
  if (length(vals) == 0L) {
    cli::cli_abort(c("x" = "The JST data has no values in {.field eq_tr}."))
  }
  med <- stats::median(vals)
  if (med > 1) {
    cli::cli_abort(c(
      "x" = "{.field eq_tr} looks like percent: median absolute value {.val {signif(med, 3)}}.",
      "i" = "JST returns are fractions (0.06 = 6%); the index does not rescale them."
    ))
  }
  if (anyDuplicated(jst_raw[c("iso", "year")]) > 0L) {
    cli::cli_abort(c("x" = "Each country and year must appear once in the JST data."))
  }
  holes <- vapply(
    split(jst_raw$year, jst_raw$iso),
    function(y) any(diff(sort(y)) != 1L),
    logical(1)
  )
  if (any(holes)) {
    cli::cli_abort(c(
      "x" = "The years of {names(holes)[holes]} are not consecutive.",
      "i" = "A missing year would turn a one-year step into a two-year one."
    ))
  }
  invisible(jst_raw)
}

# One row per country-year from the country's first known year on. Columns:
#   usd_return      dollar return (fraction), booked in the year it is known;
#                   NA in an unknown year, and in the first known year only when
#                   the year before has no exchange rate
#   n_years_booked  years the return covers (1 normally, more after a gap)
#   gdp_prior       real GDP (rgdpmad * pop) of the year before, the weight
#   gdp_start       real GDP of the last known year, the alternative weight (in
#                   the first known year, the year before it)
#   interpolated    TRUE when the database interpolated a share return inside
#                   the window the return covers
# `left_out` countries book only the last year's local return and the previous
# year's rate over a gap (the upper-bound version).
jst_exus_dollar_returns <- function(jst_raw,
                                    named_unknown = JST_EXUS_NAMED_UNKNOWN,
                                    left_out = character()) {
  jst_exus_check_input(jst_raw)
  named_keys <- paste(named_unknown$iso, named_unknown$year)

  rows <- jst_raw |>
    dplyr::filter(.data$iso != JST_EXUS_HOME) |>
    dplyr::arrange(.data$iso, .data$year) |>
    dplyr::mutate(
      known = !is.na(.data$eq_tr) & !is.na(.data$xrusd) &
        !(paste(.data$iso, .data$year) %in% named_keys),
      growth_year = 1 + dplyr::coalesce(.data$eq_tr, 0),
      gdp = .data$rgdpmad * .data$pop,
      interp = dplyr::coalesce(.data$eq_tr_interp == 1, FALSE)
    ) |>
    dplyr::group_by(.data$iso) |>
    dplyr::mutate(
      # A window is the run of years after one known year up to the next known
      # year; every year in it belongs to the return booked at the end.
      window = cumsum(dplyr::lag(.data$known, default = FALSE)),
      gdp_prior = dplyr::lag(.data$gdp),
      xrusd_prior = dplyr::lag(.data$xrusd)
    ) |>
    dplyr::ungroup()

  booked <- rows |>
    dplyr::summarise(
      year = max(.data$year),
      end_known = dplyr::last(.data$known),
      n_years_booked = dplyr::n(),
      growth = prod(.data$growth_year),
      growth_last = dplyr::last(.data$growth_year),
      xrusd_end = dplyr::last(.data$xrusd),
      xrusd_prior_end = dplyr::last(.data$xrusd_prior),
      gdp_prior = dplyr::last(.data$gdp_prior),
      gdp_end = dplyr::last(.data$gdp),
      interpolated = any(.data$interp),
      interp_last = dplyr::last(.data$interp),
      .by = c("iso", "window")
    ) |>
    dplyr::arrange(.data$iso, .data$window) |>
    dplyr::mutate(
      # The first window of a country is the years up to and including its
      # first known year. The share return of that year covers the end of the
      # year before to its own end, so it is a valid dollar return when the
      # year before has an exchange rate: one year, weighted by that year's GDP.
      # Without a rate the year before, it has none. The years before it are
      # not a gap (nothing is known to begin with) and are never booked.
      first_window = .data$window == min(.data$window),
      n_years_booked = dplyr::if_else(.data$first_window, 1L, .data$n_years_booked),
      growth = dplyr::if_else(.data$first_window, .data$growth_last, .data$growth),
      interpolated = dplyr::if_else(.data$first_window, .data$interp_last, .data$interpolated),
      xrusd_start = dplyr::if_else(.data$first_window, .data$xrusd_prior_end, dplyr::lag(.data$xrusd_end)),
      gdp_start = dplyr::if_else(.data$first_window, .data$gdp_prior, dplyr::lag(.data$gdp_end)),
      .by = "iso"
    ) |>
    dplyr::mutate(
      # Only over a real gap, never in the first window (one year already).
      one_step = .data$iso %in% left_out & .data$n_years_booked > 1L &
        !is.na(.data$xrusd_start),
      usd_return = dplyr::if_else(
        .data$end_known,
        dplyr::if_else(.data$one_step, .data$growth_last, .data$growth) *
          dplyr::if_else(.data$one_step, .data$xrusd_prior_end, .data$xrusd_start) /
          .data$xrusd_end - 1,
        NA_real_
      )
    ) |>
    dplyr::filter(.data$end_known) |>
    # What a return covers is only defined where there is a return.
    dplyr::mutate(dplyr::across(
      c("n_years_booked", "gdp_prior", "gdp_start", "interpolated"),
      \(x) dplyr::if_else(is.na(.data$usd_return), NA, x)
    )) |>
    dplyr::select("iso", "year", "usd_return", "n_years_booked", "gdp_prior", "gdp_start", "interpolated")

  rows |>
    dplyr::filter(cumsum(.data$known) > 0L, .by = "iso") |>
    dplyr::select("iso", "year", "known") |>
    dplyr::left_join(booked, by = c("iso", "year"))
}

# The three versions stacked, with country names.
jst_exus_returns_all <- function(jst_raw) {
  no_names <- JST_EXUS_NAMED_UNKNOWN[0L, ]
  one <- function(label, named, left_out) {
    jst_exus_dollar_returns(jst_raw, named_unknown = named, left_out = left_out) |>
      dplyr::mutate(version = label)
  }
  dplyr::bind_rows(
    one(JST_EXUS_VERSIONS[["rule"]], JST_EXUS_NAMED_UNKNOWN, character()),
    one(JST_EXUS_VERSIONS[["booked"]], no_names, character()),
    one(JST_EXUS_VERSIONS[["left_out"]], JST_EXUS_NAMED_UNKNOWN, JST_EXUS_LEFT_OUT)
  ) |>
    jst_add_country(jst_raw) |>
    dplyr::select(
      "version", "iso", "country", "year", "known", "usd_return", "n_years_booked",
      "gdp_prior", "gdp_start", "interpolated"
    )
}

# Yearly index for every version in `returns` (needs a `version` column).
# weighting: "equal"; "gdp" (real GDP of the year before the return year);
# "gdp_start" (real GDP of the last known year, shown once as a sensitivity).
# Index level: 100 at the end of the year before the first return, then
# compounded. A weight that is missing or not positive stops the build: a
# silently dropped country would change the index without a trace.
jst_exus_index_from <- function(returns, weighting = c("equal", "gdp", "gdp_start")) {
  weighting <- match.arg(weighting)
  d <- returns |>
    dplyr::filter(!is.na(.data$usd_return))
  w <- switch(weighting,
    equal = rep(1, nrow(d)),
    gdp = d$gdp_prior,
    gdp_start = d$gdp_start
  )
  bad <- is.na(w) | w <= 0
  if (any(bad)) {
    cli::cli_abort(c(
      "x" = "{sum(bad)} country-year{?s} {?has/have} no usable {weighting} weight.",
      "i" = "A country with a missing weight would be dropped without a trace."
    ))
  }
  out <- d |>
    dplyr::mutate(w = w) |>
    dplyr::summarise(
      ret = stats::weighted.mean(.data$usd_return, .data$w),
      n_countries = dplyr::n(),
      n_interpolated = sum(.data$interpolated),
      .by = c("version", "year")
    ) |>
    dplyr::arrange(.data$version, .data$year)
  holes <- out |>
    dplyr::summarise(
      missing = list(setdiff(seq(min(.data$year), max(.data$year)), .data$year)),
      .by = "version"
    )
  holes <- sort(unique(unlist(holes$missing)))
  if (length(holes) > 0L) {
    cli::cli_abort(c(
      "x" = "The index has no country with a return in {holes}.",
      "i" = "A year with no constituent would leave a hole in the index."
    ))
  }
  out |>
    dplyr::mutate(
      weighting = weighting,
      return_pct = 100 * .data$ret,
      index_level = JST_EXUS_BASE_LEVEL * cumprod(1 + .data$ret),
      .by = "version"
    ) |>
    dplyr::select(
      "year", "version", "weighting", "return_pct", "index_level", "n_countries", "n_interpolated"
    )
}

# Geometric mean yearly return in percent of yearly returns (fractions).
jst_exus_compound_pct <- function(r) {
  if (length(r) == 0L) return(NA_real_)
  100 * (prod(1 + r)^(1 / length(r)) - 1)
}

# Country-years of one version with a dollar return above +150% or below -60%,
# as percent, for the reader to judge. Not removed from the index.
jst_exus_extreme_years <- function(returns, version) {
  returns |>
    dplyr::filter(
      .data$version == .env$version,
      !is.na(.data$usd_return),
      .data$usd_return > JST_EXUS_EXTREME[["high"]] | .data$usd_return < JST_EXUS_EXTREME[["low"]]
    ) |>
    dplyr::mutate(return_pct = 100 * .data$usd_return) |>
    dplyr::arrange(.data$year, .data$iso) |>
    dplyr::select("iso", "country", "year", "return_pct", "n_years_booked")
}

# Calendar-year returns (fractions) of a fund from daily adjusted closes: the
# last trading day of the year against the last trading day of the year before.
# A year counts only when its last close is in December, so a part-year at the
# end of the data is never a return. A missing close stops the build.
jst_exus_year_end_returns <- function(daily) {
  if (!all(c("date", "adjusted_close") %in% names(daily))) {
    cli::cli_abort(c("x" = "The fund prices need {.field date} and {.field adjusted_close}."))
  }
  if (anyNA(daily$adjusted_close)) {
    cli::cli_abort(c("x" = "The fund has {sum(is.na(daily$adjusted_close))} missing adjusted close{?s}."))
  }
  daily |>
    dplyr::mutate(
      date = as.Date(.data$date),
      year = as.integer(format(.data$date, "%Y"))
    ) |>
    dplyr::arrange(.data$date) |>
    dplyr::slice_tail(n = 1L, by = "year") |>
    dplyr::filter(format(.data$date, "%m") == "12") |>
    dplyr::arrange(.data$year) |>
    dplyr::mutate(
      return = .data$adjusted_close / dplyr::lag(.data$adjusted_close) - 1,
      consecutive = .data$year - dplyr::lag(.data$year) == 1L
    ) |>
    dplyr::filter(!is.na(.data$return), .data$consecutive) |>
    dplyr::select("year", "return")
}

# Comparison of a yearly index (columns year, weighting, return_pct) with a
# fund, over the years both have. A description of the overlap, not a pass/fail
# test: correlation of the yearly returns, tracking error (the standard
# deviation of the yearly difference), and the gap in compound yearly return.
jst_exus_overlap <- function(index, daily, min_years = JST_EXUS_MIN_OVERLAP) {
  fund <- jst_exus_year_end_returns(daily)
  rows <- lapply(unique(index$weighting), function(wt) {
    ix <- index[index$weighting == wt, ]
    years <- sort(intersect(ix$year, fund$year))
    if (length(years) < min_years) {
      cli::cli_abort(c(
        "x" = "The {wt} index and the fund share only {length(years)} year{?s}.",
        "i" = "The comparison needs at least {min_years}."
      ))
    }
    x <- ix$return_pct[match(years, ix$year)] / 100
    f <- fund$return[match(years, fund$year)]
    data.frame(
      weighting = wt,
      n_years = length(years),
      first_year = min(years),
      last_year = max(years),
      correlation = stats::cor(x, f),
      tracking_error_pct = 100 * stats::sd(x - f),
      index_cagr_pct = jst_exus_compound_pct(x),
      fund_cagr_pct = jst_exus_compound_pct(f),
      stringsAsFactors = FALSE
    )
  })
  dplyr::bind_rows(rows) |>
    dplyr::mutate(gap_points = .data$index_cagr_pct - .data$fund_cagr_pct)
}

# Facts the page needs for its text and tables, all derived, none typed there.
#   compound   compound yearly return (percent) per version, weighting and period
#   (whole period, before the split year, from the split year)
jst_exus_summarise <- function(jst_raw, returns, index, check) {
  main <- JST_EXUS_MAIN_VERSION
  nm <- jst_country_names(jst_raw)
  ret_main <- returns[returns$version == main & !is.na(returns$usd_return), ]
  years <- range(index$year)
  periods <- data.frame(
    period = c("whole", "before", "since"),
    from = c(years[1], years[1], JST_EXUS_SPLIT_YEAR),
    to = c(years[2], JST_EXUS_SPLIT_YEAR - 1L, years[2]),
    stringsAsFactors = FALSE
  )
  compound <- dplyr::cross_join(index, periods) |>
    dplyr::filter(.data$year >= .data$from, .data$year <= .data$to) |>
    dplyr::summarise(
      n_years = dplyr::n(),
      cagr_pct = jst_exus_compound_pct(.data$return_pct / 100),
      .by = c("version", "weighting", "period", "from", "to")
    )

  # Same index with the weights of the last known year instead of the year
  # before: how much the choice of weight date matters for the gap years.
  start_weights <- jst_exus_index_from(returns, "gdp_start") |>
    dplyr::filter(.data$version == main)

  interpolated <- jst_raw |>
    dplyr::filter(.data$iso != JST_EXUS_HOME, .data$eq_tr_interp %in% 1) |>
    dplyr::arrange(.data$iso, .data$year) |>
    dplyr::transmute(iso = .data$iso, country = unname(nm[.data$iso]), year = .data$year)

  gdp_gap <- check$gap_points[check$weighting == "gdp"]

  # The gap of the country that has a left-out version: the years with no share
  # return, the exchange rates on either side, and what the two versions book.
  gap <- ret_main[ret_main$iso == JST_EXUS_LEFT_OUT & ret_main$n_years_booked > 1L, ]
  left_out_gap <- NULL
  if (nrow(gap) > 0L) {
    gap <- gap[1L, ]
    raw <- jst_raw[jst_raw$iso == JST_EXUS_LEFT_OUT, ]
    start <- gap$year - gap$n_years_booked
    left_out_gap <- list(
      country = unname(nm[JST_EXUS_LEFT_OUT]),
      start_year = start,
      end_year = gap$year,
      gap_years = seq(start + 1L, gap$year - 1L),
      rate_start = raw$xrusd[raw$year == start],
      rate_end = raw$xrusd[raw$year == gap$year],
      booked_pct = 100 * gap$usd_return,
      left_out_pct = 100 * returns$usd_return[
        returns$version == JST_EXUS_VERSIONS[["left_out"]] &
          returns$iso == JST_EXUS_LEFT_OUT & returns$year == gap$year
      ]
    )
  }

  list(
    year_range = years,
    base_year = years[1] - 1L,
    split_year = JST_EXUS_SPLIT_YEAR,
    milestone_year = JST_EXUS_MILESTONE_YEAR,
    n_countries = dplyr::n_distinct(ret_main$iso),
    n_first_year = index$n_countries[index$version == main & index$weighting == "equal" &
      index$year == years[1]],
    n_by_milestone = dplyr::n_distinct(ret_main$iso[ret_main$year <= JST_EXUS_MILESTONE_YEAR]),
    countries = sort(unique(ret_main$country)),
    no_share_returns = sort(unname(nm[setdiff(names(nm), c(JST_EXUS_HOME, unique(ret_main$iso)))])),
    compound = compound,
    gdp_start_cagr_pct = jst_exus_compound_pct(
      start_weights$return_pct[start_weights$year >= years[1] & start_weights$year <= years[2]] / 100
    ),
    extreme = jst_exus_extreme_years(returns, main),
    extreme_limits_pct = 100 * JST_EXUS_EXTREME,
    named = data.frame(
      country = unname(nm[JST_EXUS_NAMED_UNKNOWN$iso]),
      year = JST_EXUS_NAMED_UNKNOWN$year,
      reason = JST_EXUS_NAMED_UNKNOWN$reason,
      stringsAsFactors = FALSE
    ),
    left_out_gap = left_out_gap,
    interpolated = interpolated,
    lost_market = JST_EXUS_LOST_MARKET,
    gap_threshold_points = JST_EXUS_GAP_POINTS,
    gdp_gap_points = gdp_gap,
    market_size_proposed = abs(gdp_gap) > JST_EXUS_GAP_POINTS
  )
}

plan_jst_exus <- function() {
  list(

    # ── Dollar return for every country-year, three versions ────────────────
    targets::tar_target(jst_exus_returns, {
      jst_exus_returns_all(jst_raw)
    }),

    # ── The index: year, version, weighting, return, level, counts ───────────
    targets::tar_target(jst_exus_index, {
      dplyr::bind_rows(
        jst_exus_index_from(jst_exus_returns, "equal"),
        jst_exus_index_from(jst_exus_returns, "gdp")
      )
    }),

    # ── Overlap with EFA (developed markets outside the US and Canada) ───────
    # Yearly, dividends included (adjusted closes), from the prices already
    # held; no new fetch and no table is committed.
    targets::tar_target(jst_exus_check, {
      jst_exus_overlap(
        jst_exus_index[jst_exus_index$version == JST_EXUS_MAIN_VERSION, ],
        hd_ohlcv("EFA", collect = TRUE)
      )
    }),

    # ── Facts for the page text, so the page types no number ─────────────────
    targets::tar_target(jst_exus_summary, {
      jst_exus_summarise(jst_raw, jst_exus_returns, jst_exus_index, jst_exus_check)
    })
  )
}
