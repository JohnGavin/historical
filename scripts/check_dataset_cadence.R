#!/usr/bin/env Rscript
# Per-dataset age check against each dataset's declared update cadence (#863,
# slices 1-2). Standalone: not wired into build.sh, verify.sh or any workflow,
# and unrelated to scripts/check_dashboard_freshness.R (that compares a page's
# render time with a target's build time; this reads the newest observation
# date in the data itself).
#
# For every entry of historicaldata::hd_datasets() it reads `expected_update_days`
# and `date_column` and prints one verdict:
#   WITHIN-CADENCE      newest date is no older than the cadence (plus a
#                       one-day grace, see CDC_GRACE_DAYS)
#   OLDER-THAN-CADENCE  newest date is older than the cadence. The cause is
#                       NOT known: the source may be slow, or the fetch broken.
#                       Telling those apart needs a last-checked timestamp
#                       (#863 slice 3, not built); this script never says
#                       "fetch broke".
#   ARCHIVED            registry says "archived": no refresh by decision; not
#                       judged
#   COULD-NOT-DECIDE    no date column, no declared cadence, the data could
#                       not be read, or the newest value is not a date or lies
#                       in the future (UTC); the reason is printed
#
# Usage: Rscript scripts/check_dataset_cadence.R [--today=YYYY-MM-DD]
#                                                [--datasets=a,b]
# Exit status: 0 every dataset within cadence or archived
#              1 at least one OLDER-THAN-CADENCE
#              2 usage error
#              3 none older, but at least one COULD-NOT-DECIDE
# Test seam: HD_USE_SAMPLE_DATA=1 reads the bundled sample fixtures
# (hd_dataset_source()).

# Days of slack on top of the declared cadence: a bar dated D is published
# after D ends, so a healthy daily dataset legitimately shows a newest date
# one day behind the check.
CDC_GRACE_DAYS <- 1L

# One value as a Date, or NA when it is not a date. Accepted: a Date, a
# timestamp (read as UTC) and a string that starts with an ISO date. A bare
# number (for example epoch milliseconds) is NOT converted: no unit is guessed.
cdc_as_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  if (is.character(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)) {
    return(as.Date(substr(x, 1L, 10L), optional = TRUE))
  }
  as.Date(NA)
}

# Verdict for one dataset. `entry` is one element of hd_datasets();
# `read_newest(dataset, date_column)` returns the newest observation date (a
# Date, a timestamp or an ISO date string; see cdc_as_date()) and may signal an
# error; `today` is a Date (UTC). A newest value of another type, or later than
# `today`, is COULD-NOT-DECIDE.
# Returns list(verdict, newest, age_days, reason).
cdc_judge <- function(name, entry, read_newest, today) {
  res <- function(verdict, newest = as.Date(NA), age = NA_real_, reason = "") {
    list(dataset = name, verdict = verdict, newest = newest,
         age_days = age, reason = reason)
  }
  cadence <- entry$expected_update_days
  if (is.null(cadence) || length(cadence) != 1L) {
    return(res("COULD-NOT-DECIDE", reason = "registry entry has no expected_update_days"))
  }
  if (identical(cadence, "archived")) {
    return(res("ARCHIVED", reason = "registry marks it archived (not judged)"))
  }
  if (is.na(cadence)) {
    return(res("COULD-NOT-DECIDE", reason = "no update cadence declared (NA)"))
  }
  if (!is.numeric(cadence) || cadence < 0) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("expected_update_days is not a non-negative number: ",
                               format(cadence))))
  }
  col <- entry$date_column
  if (is.null(col) || length(col) != 1L || is.na(col)) {
    return(res("COULD-NOT-DECIDE", reason = "no date column (date_column is NA)"))
  }
  raw <- tryCatch(
    read_newest(name, col),
    error = function(e) structure(conditionMessage(e), class = "cdc_read_error")
  )
  if (inherits(raw, "cdc_read_error")) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("could not read: ", gsub("\\s+", " ", raw))))
  }
  if (length(raw) != 1L || is.na(raw)) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("no usable value in column '", col, "'")))
  }
  newest <- cdc_as_date(raw)
  if (is.na(newest)) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("newest value in column '", col,
                               "' is not a date, a timestamp or an ISO date string (",
                               class(raw)[1], ": ", substr(format(raw), 1L, 30L), ")")))
  }
  if (newest > today) {
    return(res("COULD-NOT-DECIDE", newest = newest,
               reason = paste0("newest value in column '", col, "' (", format(newest),
                               ") is later than today (", format(today), ", UTC)")))
  }
  age <- as.numeric(today - newest)
  if (age <= cadence + CDC_GRACE_DAYS) {
    res("WITHIN-CADENCE", newest, age,
        sprintf("cadence %d d (+%d d grace)", as.integer(cadence), CDC_GRACE_DAYS))
  } else {
    res("OLDER-THAN-CADENCE", newest, age,
        sprintf("cadence %d d (+%d d grace); cause unknown", as.integer(cadence),
                CDC_GRACE_DAYS))
  }
}

# Exit status from a list of verdict records.
cdc_status <- function(results) {
  v <- vapply(results, function(r) r$verdict, character(1))
  if (any(v == "OLDER-THAN-CADENCE")) return(1L)
  if (any(v == "COULD-NOT-DECIDE")) return(3L)
  0L
}

# Default reader: the package's own read path (hd_dataset_source(), so the
# HD_USE_SAMPLE_DATA seam and the hf:// URL both work), newest value only.
cdc_read_newest_pkg <- function(dataset, date_column) {
  path <- historicaldata:::hd_dataset_source(dataset)
  if (length(path) != 1L || is.na(path)) {
    stop("no file source (API-only dataset)", call. = FALSE)
  }
  cdc_newest_from_path(path, date_column)
}

# Newest value of one column of a Parquet file or URL. Separate from the
# registry lookup so a test can point it at a local file.
cdc_newest_from_path <- function(path, date_column) {
  col <- rlang::sym(date_column)
  src <- duckplyr::read_parquet_duckdb(path)
  newest <- (src |>
    dplyr::summarise(newest = max(!!col, na.rm = TRUE)) |>
    dplyr::collect())$newest[[1]]
  if (is.character(newest)) {
    # DuckDB 1.5.1 answers max() of a text column from truncated Parquet
    # statistics (23-character values come back as 8). Do not trust it: take
    # the maximum of the distinct values in R. Date and timestamp columns keep
    # the fast path (perp_funding has millions of rows).
    vals <- (src |>
      dplyr::distinct(value = !!col) |>
      dplyr::collect())$value
    vals <- vals[!is.na(vals)]
    newest <- if (length(vals)) sort(vals, method = "radix", decreasing = TRUE)[[1]] else NA_character_
  }
  newest
}

cdc_run <- function(registry, read_newest, today, datasets = names(registry)) {
  unknown <- setdiff(datasets, names(registry))
  if (length(unknown)) {
    cat("Unknown dataset(s): ", paste(unknown, collapse = ", "), "\n", sep = "")
    return(2L)
  }
  results <- lapply(datasets, function(nm) cdc_judge(nm, registry[[nm]], read_newest, today))
  for (r in results) {
    cat(sprintf("%-22s %-19s newest=%-10s age=%-5s %s\n",
                r$dataset, r$verdict,
                if (is.na(r$newest)) "-" else format(r$newest),
                if (is.na(r$age_days)) "-" else format(r$age_days),
                r$reason))
  }
  status <- cdc_status(results)
  cat(switch(as.character(status),
             "0" = "CADENCE OK: every dataset within cadence or archived\n",
             "1" = "CADENCE EXCEEDED: at least one dataset is older than its cadence (cause unknown)\n",
             "3" = "CADENCE INDETERMINATE: none older, but at least one could not be decided\n"))
  status
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  known <- grepl("^--(today|datasets)=", args)
  if (any(!known)) {
    cat("Usage: Rscript scripts/check_dataset_cadence.R [--today=YYYY-MM-DD] [--datasets=a,b]\n")
    quit(save = "no", status = 2L)
  }
  get_arg <- function(name) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit) == 0L) NULL else sub(paste0("^--", name, "="), "", hit[1])
  }
  today_arg <- get_arg("today")
  today <- if (is.null(today_arg)) as.Date(Sys.time(), tz = "UTC") else as.Date(today_arg, optional = TRUE)
  if (is.na(today)) {
    cat("Usage: --today must be YYYY-MM-DD\n")
    quit(save = "no", status = 2L)
  }
  suppressPackageStartupMessages(
    pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  )
  reg <- hd_datasets()
  ds_arg <- get_arg("datasets")
  sel <- if (is.null(ds_arg)) names(reg) else strsplit(ds_arg, ",", fixed = TRUE)[[1]]
  quit(save = "no", status = cdc_run(reg, cdc_read_newest_pkg, today, sel))
}
