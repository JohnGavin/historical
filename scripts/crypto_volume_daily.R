#!/usr/bin/env Rscript
# Daily traded volume of 16 Solana ecosystem tokens, refreshed on Hugging Face (#871)
#
# WHAT THIS IS
#   The public dataset JohnGavin/finance-data gets a second crypto file, crypto_volume_daily.parquet
#   (columns date, ticker, volume_usd, volume_type, source, updated_at; key (ticker, date)). It is NOT
#   new rows in crypto_daily.parquet, whose schema is fixed by its own guard (scripts/crypto_daily.R,
#   which stays unchanged and from which this script reuses helpers by source()). No price column:
#   the price's home is crypto_daily.
#
#   SOURCE: CoinGecko keyless  coins/{id}/market_chart?vs_currency=usd&days=N&interval=daily
#   (total_volumes). Keyless history is capped at 365 days (days=366 is HTTP 401, error 10012).
#   The volume is AGGREGATED over every exchange and chain CoinGecko tracks, so for USDC, USDT, SOL,
#   RENDER and similar it is global volume, not Solana activity: volume_type = "aggregated". It is
#   not interchangeable with Yahoo volume.
#
#   DATE RULE: a point stamped 00:00 UTC on day D is the trailing 24-hour volume, stored as day D-1
#   (CoinGecko documents the field as "24hrs volume": https://docs.coingecko.com/reference/coins-id-market-chart,
#   read 2026-12-26; measured: at 2026-12-26 00:07:30 UTC the live JUP figure was 33130155 against
#   32999419 at the midnight point). A point not at 00:00 UTC (the live point) is dropped.
#   CoinGecko says the last completed UTC day is available after 00:35 UTC the next day, and that
#   values for the last 2 days are updated as later data arrives. So the run starts well after
#   00:35 UTC and re-requests 7 days of overlap.
#
#   download   crypto_volume_daily.parquet from the public dataset into --out. HTTP 404 is the only
#              "no published file" signal; every other error is exit 3. A 404 is exit 3 too, unless
#              --seed is given: then nothing is written, "seeding" is printed and the exit is 0.
#              --seed with a file already published is refused (exit 2): a seed can never rebuild
#              the table and drop history older than 365 days.
#   fetch      per token of data/solana_volume_tokens.csv (the one token list), the window is the
#              days since that token's newest stored day plus 7, at most 365; a token with no stored
#              rows gets 365 (so a token skipped at seeding is backfilled by the next ordinary run).
#              One request per token, 10 s apart, stalest first (tokens with no rows, then the oldest
#              newest-stored day), so tokens a rate limit left untried rotate to the front. Merge on
#              (ticker, date): an unchanged row keeps its old updated_at; a changed value replaces
#              the stored one, except that a zero never replaces a positive one. A null volume point
#              is a missing day. A token whose request fails (3 tries; waits of 60 s then 120 s after a
#              429) is skipped and named, its rows are kept, the others are written, exit 3. After 3
#              consecutive tokens fail with 429 the run stops asking, names the tokens not tried and
#              exits 3, so it always reaches its verdict inside the job timeout.
#              ZERO GATE: if the 7 or more consecutive days ending at a token's newest fetched day
#              are all exactly zero (judged on stored plus fetched days), that token's NEW rows are
#              withheld, it is named, and the exit is 1 after the others are written. Once a positive
#              day arrives all its rows are written, so the gate releases by itself. An old zero run
#              inside the history never withholds (the coverage print names it); missing days never
#              trigger it.
#              FROZEN: a token fetched without error whose newest day available from the source in
#              this run (judged on the fetched rows, not the stored table) is missing (an empty reply,
#              or only null or live points) or is more than 2 days before today (normal is yesterday)
#              is named with that day, returned as `frozen`, printed in the coverage lines, and makes
#              the exit 3 (unless a withheld token already makes it 1). Other tokens and any rows it did
#              bring are still written.
#              Without --published (or with no file there) fetch is exit 3, unless --seed.
#              The coverage print lists every token with fewer than 365 stored days, a gap, or a
#              zero run of 7 days or more, by name and dates: never silent.
#   guard      --old=published --new=merged: no ticker lost, no stored key lost, no duplicate key,
#              volume non-negative and not NA, same columns and types. With no old file it checks the
#              new table's own rules, and only when --seed is given (else exit 3).
#
# Usage:
#   Rscript scripts/crypto_volume_daily.R download [--seed] --out=FILE
#   Rscript scripts/crypto_volume_daily.R fetch [--seed] [--published=FILE] --out=FILE [--tokens=FILE]
#   Rscript scripts/crypto_volume_daily.R guard [--seed] [--old=FILE] --new=FILE
#
# Exit status: 0 PASS | 1 FAIL (guard violation, or a zero week withheld) | 2 usage (or a refused
#   seed) | 3 INDETERMINATE (cannot download or read a file, a token failed or is frozen, nothing
#   fetched).
#   1 outranks 3. 3 is never 0. `fetch` writes --out only when it holds a change and at least one
#   token was fetched; the workflow publishes only when the file exists and the GUARD passes.
#   Checks are plain R guards as in crypto_daily.R, not pointblank, so the job needs no extra package.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.cv_find <- function(name) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)), name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here("scripts", name))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}", "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
# The reused helpers (.cd_day, .cd_as_col, .cd_stamp, .cd_same, .cd_schema_sig, .cd_write,
# crypto_fetch_retry's sibling pieces, hl_drain_hf_client): one copy, in the price script.
source(.cv_find("crypto_daily.R"))

CV_HF_PATH <- "crypto_volume_daily.parquet"
CV_MAX_DAYS <- 365L          # keyless CoinGecko history cap
CV_OVERLAP_DAYS <- 7L        # overlap, so a late or restated value is refetched
CV_ZERO_DAYS <- 7L           # a trailing run of this many exact zeros withholds a token
CV_FROZEN_DAYS <- 2L         # a fetched token whose newest day is more than this many days old is frozen
CV_MAX_ATTEMPTS <- 3L
CV_WAIT_429 <- c(60, 120)    # seconds before try 2 and 3 after a rate limit
CV_WAIT_OTHER <- c(10, 20)
CV_STOP_AFTER_429 <- 3L      # consecutive tokens ending in 429 before the run stops asking
CV_VOLUME_TYPE <- "aggregated"
CV_SOURCE <- "coingecko"
CV_COLS <- c("date", "ticker", "volume_usd", "volume_type", "source", "updated_at")

# The schema is a constant here, not read from a file (the one home of the columns and types).
CV_SCHEMA <- arrow::schema(date = arrow::date32(), ticker = arrow::utf8(), volume_usd = arrow::float64(),
                           volume_type = arrow::utf8(), source = arrow::utf8(),
                           updated_at = arrow::timestamp("us", timezone = "UTC"))

# An empty table with the published columns and classes (the seed's "published" table).
cv_empty <- function() {
  data.frame(date = as.Date(character()), ticker = character(), volume_usd = numeric(),
             volume_type = character(), source = character(),
             updated_at = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
}

# ── Read ────────────────────────────────────────────────────────────
# list(df, schema). Aborts (class cv_bad_table) when the file is unreadable or lacks a column.
cv_read <- function(path) {
  tbl <- tryCatch(arrow::read_parquet(path, as_data_frame = FALSE), error = function(e) {
    cli::cli_abort(c("x" = "{.file {path}} cannot be read", "i" = conditionMessage(e)),
                   class = "cv_bad_table")
  })
  df <- as.data.frame(tbl)
  miss <- setdiff(CV_COLS, names(df))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}} lacks column{?s} {.field {miss}}"), class = "cv_bad_table")
  }
  list(df = df, schema = tbl$schema)
}

# The token list: data.frame(ticker, coingecko_id), no duplicates, not empty.
cv_read_tokens <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c("x" = "{.file {path}} does not exist"), class = "cv_bad_tokens")
  }
  tk <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character"),
                 error = function(e) {
                   cli::cli_abort(c("x" = "{.file {path}} cannot be read", "i" = conditionMessage(e)),
                                  class = "cv_bad_tokens")
                 })
  if (!all(c("ticker", "coingecko_id") %in% names(tk)) || nrow(tk) == 0L ||
        anyNA(tk$ticker) || anyNA(tk$coingecko_id) || any(!nzchar(tk$ticker)) ||
        any(!nzchar(tk$coingecko_id)) || anyDuplicated(tk$ticker) > 0L || anyDuplicated(tk$coingecko_id) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}} must have columns ticker, coingecko_id, at least one row, no empty or duplicate value"),
                   class = "cv_bad_tokens")
  }
  tk[, c("ticker", "coingecko_id")]
}

.cv_default_tokens <- function() {
  .cv_find("../data/solana_volume_tokens.csv")
}

# ── CoinGecko ───────────────────────────────────────────────────────
# One reply (the parsed JSON) -> data.frame(ts, volume): ts POSIXct UTC, volume numeric, NA for a
# JSON null (kept in place). A reply without total_volumes aborts (class cv_bad_reply).
cv_parse_volumes <- function(body) {
  tv <- body$total_volumes
  if (is.null(tv)) {
    cli::cli_abort(c("x" = "CoinGecko reply has no {.field total_volumes}"), class = "cv_bad_reply")
  }
  if (length(tv) == 0L) return(data.frame(ts = as.POSIXct(character(), tz = "UTC"), volume = numeric()))
  ms <- vapply(tv, function(p) as.numeric(p[[1]]), numeric(1))
  vol <- vapply(tv, function(p) if (length(p) < 2L || is.null(p[[2]])) NA_real_ else as.numeric(p[[2]]), numeric(1))
  data.frame(ts = as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC"), volume = vol)
}

.cv_http_abort <- function(id, status) {
  cli::cli_abort(c("x" = "CoinGecko request for {id} failed (HTTP {status})"),
                 class = "cv_http_error", status = status)
}

# One request: `days` of daily points for coin `id`. Any HTTP status other than 200 aborts with
# the status as a field.
cv_coingecko_fetch <- function(id, days) {
  resp <- httr2::request(sprintf("https://api.coingecko.com/api/v3/coins/%s/market_chart",
                                 utils::URLencode(id, reserved = TRUE))) |>
    httr2::req_url_query(vs_currency = "usd", days = days, interval = "daily") |>
    httr2::req_headers(Accept = "application/json") |>
    httr2::req_timeout(60) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  st <- httr2::resp_status(resp)
  if (st != 200L) .cv_http_abort(id, st)
  cv_parse_volumes(httr2::resp_body_json(resp))
}

# fetch_fn(id, days) with up to `attempts` tries; a 429 waits longer than other errors. Returns
# list(ok, data, error, status): a failure is reported, never swallowed.
cv_fetch_retry <- function(fetch_fn, id, days, attempts = CV_MAX_ATTEMPTS, sleep_fn = Sys.sleep) {
  err <- NULL
  status <- NA_integer_
  for (i in seq_len(attempts)) {
    got <- tryCatch(fetch_fn(id, days), error = function(e) e)
    if (!inherits(got, "error")) return(list(ok = TRUE, data = got, error = NULL, status = NA_integer_))
    err <- conditionMessage(got)
    status <- if (!is.null(got$status)) as.integer(got$status) else NA_integer_
    if (i < attempts) {
      waits <- if (!is.na(status) && status == 429L) CV_WAIT_429 else CV_WAIT_OTHER
      sleep_fn(waits[min(i, length(waits))])
    }
  }
  list(ok = FALSE, data = NULL, error = err, status = status)
}

# ── Rows ────────────────────────────────────────────────────────────
# Raw points -> data.frame(date, volume_usd): only points at exactly 00:00 UTC (the live point is
# dropped), stored one day earlier (the trailing 24 h of the stamp's day belongs to the day before);
# a null volume is a missing day; one row per date.
cv_rows <- function(points, today) {
  out <- data.frame(date = as.Date(character()), volume_usd = numeric())
  if (nrow(points) == 0L) return(out)
  secs <- as.numeric(points$ts)
  keep <- !is.na(secs) & (secs %% 86400 == 0) & !is.na(points$volume)
  if (!any(keep)) return(out)
  out <- data.frame(date = as.Date(points$ts[keep], tz = "UTC") - 1L, volume_usd = points$volume[keep])
  out <- out[out$date < today, , drop = FALSE]
  out[!duplicated(out$date, fromLast = TRUE), , drop = FALSE]
}

# ── Merge ───────────────────────────────────────────────────────────
# `pub` = the stored table, `fresh` = named list ticker -> data.frame(date, volume_usd).
# Returns list(table, n_new, n_restated, n_kept (a zero over a positive, not taken)).
cv_merge <- function(pub, fresh, now = Sys.time()) {
  pub_key <- paste(pub$ticker, format(.cd_day(pub$date)))
  drop <- integer()
  added <- list()
  n_new <- n_restated <- n_kept <- 0L
  like_date <- as.Date(NA)
  like_ts <- as.POSIXct(NA, tz = "UTC")
  for (tk in names(fresh)) {
    f <- fresh[[tk]]
    if (nrow(f) == 0L) next
    hit <- match(paste(tk, format(f$date)), pub_key)
    old <- !is.na(hit)
    oldv <- rep(NA_real_, nrow(f))
    oldv[old] <- pub$volume_usd[hit[old]]
    same <- old & .cd_same(oldv, f$volume_usd)
    zeroed <- old & !is.na(oldv) & oldv > 0 & f$volume_usd == 0
    take <- !old | (!same & !zeroed)
    n_new <- n_new + sum(!old)
    n_restated <- n_restated + sum(old & !same & !zeroed)
    n_kept <- n_kept + sum(zeroed)
    drop <- c(drop, hit[old & !same & !zeroed])
    if (any(take)) {
      added[[tk]] <- data.frame(date = .cd_as_col(f$date[take], like_date), ticker = tk,
                                volume_usd = f$volume_usd[take], volume_type = CV_VOLUME_TYPE,
                                source = CV_SOURCE, updated_at = .cd_stamp(now, like_ts),
                                stringsAsFactors = FALSE)
    }
  }
  kept <- if (length(drop) > 0L) pub[-drop, , drop = FALSE] else pub
  out <- do.call(dplyr::bind_rows, c(list(kept), unname(added)))[CV_COLS]
  out <- out[order(out$ticker, .cd_day(out$date)), , drop = FALSE]
  rownames(out) <- NULL
  list(table = out, n_new = n_new, n_restated = n_restated, n_kept = n_kept)
}

# The tokens whose NEW rows are withheld: for each fetched token, the CV_ZERO_DAYS calendar days
# ending at its newest fetched day are all present in `table` and all exactly zero. A missing day
# breaks the run; a run that ends before the newest fetched day does not count.
cv_zero_gate <- function(table, fresh) {
  days <- .cd_day(table$date)
  hit <- character()
  for (tk in names(fresh)) {
    f <- fresh[[tk]]
    if (nrow(f) == 0L) next
    newest <- max(f$date)
    want <- newest - (CV_ZERO_DAYS - 1L):0L
    v <- table$volume_usd[table$ticker == tk][match(format(want), format(days[table$ticker == tk]))]
    if (!anyNA(v) && all(v == 0)) hit <- c(hit, tk)
  }
  sort(hit)
}

# The fetched tokens whose newest fetched day is missing or more than CV_FROZEN_DAYS days before
# `today`. Returns a named Date vector (names = tickers, sorted; NA = nothing fetched).
cv_frozen <- function(fresh, today) {
  newest <- vapply(fresh, function(f) if (nrow(f) == 0L) NA_real_ else as.numeric(max(f$date)), numeric(1))
  hit <- is.na(newest) | newest < as.numeric(today) - CV_FROZEN_DAYS
  out <- as.Date(newest[hit], origin = "1970-01-01")
  names(out) <- names(newest)[hit]
  out[order(names(out))]
}

# Coverage lines (printed, never silent): a token with fewer than 365 stored days, a gap, or an
# old zero run of CV_ZERO_DAYS or more.
cv_coverage <- function(table, tokens) {
  lines <- character()
  days <- .cd_day(table$date)
  for (tk in tokens) {
    d <- sort(unique(days[table$ticker == tk]))
    if (length(d) == 0L) {
      lines <- c(lines, sprintf("%s: no stored rows", tk))
      next
    }
    why <- character()
    if (length(d) < CV_MAX_DAYS) why <- c(why, sprintf("%d stored days (%s to %s)", length(d), min(d), max(d)))
    full <- seq(min(d), max(d), by = "day")
    gone <- full[!full %in% d]
    if (length(gone) > 0L) {
      br <- cumsum(c(1L, diff(as.numeric(gone)) != 1L))
      runs <- vapply(split(gone, br), function(g) if (length(g) == 1L) format(g) else paste(format(min(g)), "to", format(max(g))), "")
      why <- c(why, sprintf("gap: %s", paste(runs, collapse = ", ")))
    }
    v <- table$volume_usd[table$ticker == tk][order(days[table$ticker == tk])]
    z <- rle(v == 0 & !is.na(v))
    ends <- cumsum(z$lengths)
    long <- which(z$values & z$lengths >= CV_ZERO_DAYS)
    if (length(long) > 0L) {
      dz <- sort(days[table$ticker == tk])
      zr <- vapply(long, function(i) {
        s <- ends[i] - z$lengths[i] + 1L
        sprintf("%s to %s (%d days)", format(dz[s]), format(dz[ends[i]]), z$lengths[i])
      }, "")
      why <- c(why, sprintf("zero run: %s", paste(zr, collapse = ", ")))
    }
    if (length(why) > 0L) lines <- c(lines, sprintf("%s: %s", tk, paste(why, collapse = "; ")))
  }
  lines
}

# ── Guard ───────────────────────────────────────────────────────────
# `old` may be NULL (a seed). Returns list(status, why). 1 = a rule is broken.
cv_guard <- function(old, new) {
  why <- character()
  nd <- format(.cd_day(new$date))
  key_new <- paste(new$ticker, nd)
  if (anyDuplicated(key_new) > 0L) {
    why <- c(why, sprintf("%d duplicate (ticker, date) key(s)", sum(duplicated(key_new))))
  }
  if (anyNA(new$volume_usd)) why <- c(why, sprintf("%d missing volume value(s)", sum(is.na(new$volume_usd))))
  if (any(new$volume_usd < 0, na.rm = TRUE)) why <- c(why, sprintf("%d negative volume value(s)", sum(new$volume_usd < 0, na.rm = TRUE)))
  if (!is.null(old) && nrow(old) > 0L) {
    lost_tk <- setdiff(unique(old$ticker), unique(new$ticker))
    if (length(lost_tk) > 0L) why <- c(why, sprintf("ticker(s) lost: %s", paste(sort(lost_tk), collapse = ", ")))
    key_old <- paste(old$ticker, format(.cd_day(old$date)))
    lost_key <- setdiff(key_old, key_new)
    if (length(lost_key) > 0L) why <- c(why, sprintf("%d stored (ticker, date) key(s) lost", length(lost_key)))
  }
  list(status = if (length(why) > 0L) 1L else 0L, why = paste(why, collapse = "; "))
}

# Both files plus the columns-and-types check. `old_path` NULL or absent = a seed (only with seed).
# status 0 | 1 | 3 (a file cannot be read, or there is no old file and no --seed).
cv_guard_files <- function(old_path, new_path, seed = FALSE) {
  has_old <- !is.null(old_path) && file.exists(old_path)
  if (!has_old && !seed) {
    return(list(status = 3L, why = "there is no published file to compare with, and --seed was not given"))
  }
  if (has_old && seed) {
    return(list(status = 2L, why = "--seed was given but a published file exists: a seed never replaces history"))
  }
  old <- NULL
  if (has_old) {
    old <- tryCatch(cv_read(old_path), error = function(e) e)
    if (inherits(old, "error")) return(list(status = 3L, why = conditionMessage(old)))
  }
  new <- tryCatch(cv_read(new_path), error = function(e) e)
  if (inherits(new, "error")) return(list(status = 3L, why = conditionMessage(new)))
  res <- cv_guard(if (is.null(old)) NULL else old$df, new$df)
  b <- .cd_schema_sig(new$schema)
  a <- if (is.null(old)) .cd_schema_sig(CV_SCHEMA) else .cd_schema_sig(old$schema)
  if (!identical(a, b)) {
    res$status <- 1L
    res$why <- paste(c(res$why[nzchar(res$why)], sprintf("the columns or types changed: expected (%s) vs new (%s)", a, b)),
                     collapse = "; ")
  }
  res
}

# ── The run ─────────────────────────────────────────────────────────
# Order of requests: tokens with no stored rows first, then the oldest newest-stored day; ties in
# token-list order. Returns the ticker vector.
cv_order <- function(tokens, pub) {
  days <- .cd_day(pub$date)
  newest <- vapply(tokens$ticker, function(tk) {
    d <- days[pub$ticker == tk]
    if (length(d) == 0L) -Inf else as.numeric(max(d))
  }, numeric(1))
  tokens$ticker[order(newest, seq_along(newest))]
}

# fetch_fn / sleep_fn / pace / now are test seams. `published_path` may be NULL or absent only
# with seed = TRUE. Returns list(status, failed, untried, withheld, n_new, n_restated, wrote, why,
# coverage).
cv_run <- function(published_path, out_path, tokens, seed = FALSE, fetch_fn = cv_coingecko_fetch,
                   sleep_fn = Sys.sleep, pace = 10, now = Sys.time(), today = as.Date(now, tz = "UTC")) {
  res <- function(status, why = "", failed = character(), untried = character(), withheld = character(),
                  n_new = 0L, n_restated = 0L, n_kept = 0L, wrote = FALSE, coverage = character(),
                  frozen = character()) {
    list(status = status, failed = failed, untried = untried, withheld = withheld, frozen = frozen, n_new = n_new,
         n_restated = n_restated, n_kept = n_kept, wrote = wrote, why = why, coverage = coverage)
  }
  has_pub <- !is.null(published_path) && file.exists(published_path)
  if (has_pub && seed) return(res(2L, "--seed was given but a published file exists: a seed never replaces history"))
  if (!has_pub && !seed) {
    return(res(3L, "there is no published file to merge into, and --seed was not given"))
  }
  pub <- cv_empty()
  if (has_pub) {
    got <- tryCatch(cv_read(published_path), error = function(e) e)
    if (inherits(got, "error")) return(res(3L, conditionMessage(got)))
    if (!identical(.cd_schema_sig(got$schema), .cd_schema_sig(CV_SCHEMA))) {
      return(res(3L, sprintf("the published columns or types are not the expected ones: (%s)", .cd_schema_sig(got$schema))))
    }
    pub <- got$df
  }

  order <- cv_order(tokens, pub)
  days <- .cd_day(pub$date)
  fresh <- list()
  failed <- character()
  untried <- character()
  streak <- 0L
  for (i in seq_along(order)) {
    tk <- order[i]
    mine <- days[pub$ticker == tk]
    n_days <- if (length(mine) == 0L) CV_MAX_DAYS else
      min(CV_MAX_DAYS, as.integer(today - max(mine)) + CV_OVERLAP_DAYS)
    n_days <- max(n_days, 1L)
    id <- tokens$coingecko_id[tokens$ticker == tk]
    got <- cv_fetch_retry(fetch_fn, id, n_days, sleep_fn = sleep_fn)
    if (got$ok) {
      fresh[[tk]] <- cv_rows(got$data, today)
      streak <- 0L
    } else {
      failed <- c(failed, tk)
      cli::cli_alert_danger("{tk}: SKIPPED after {CV_MAX_ATTEMPTS} tries ({got$error}); its stored rows are unchanged")
      streak <- if (!is.na(got$status) && got$status == 429L) streak + 1L else 0L
      if (streak >= CV_STOP_AFTER_429) {
        untried <- if (i < length(order)) order[(i + 1L):length(order)] else character()
        cli::cli_alert_danger("{streak} tokens in a row hit HTTP 429: stopping; not tried: {if (length(untried)) paste(untried, collapse = ', ') else 'none'}")
        break
      }
    }
    if (i < length(order) && pace > 0) sleep_fn(pace)
  }
  if (length(fresh) == 0L) {
    return(res(3L, "no token could be fetched: nothing to publish", failed = failed, untried = untried))
  }

  merged <- cv_merge(pub, fresh, now = now)
  withheld <- cv_zero_gate(merged$table, fresh)
  fz <- cv_frozen(fresh[setdiff(names(fresh), withheld)], today)
  frozen <- names(fz)
  if (length(withheld) > 0L) {
    merged <- cv_merge(pub, fresh[setdiff(names(fresh), withheld)], now = now)
    for (tk in withheld) {
      cli::cli_alert_danger("{tk}: the {CV_ZERO_DAYS} days to {format(max(fresh[[tk]]$date))} are all exactly zero; its new rows are withheld")
    }
  }
  changed <- merged$n_new > 0L || merged$n_restated > 0L
  cov <- cv_coverage(merged$table, tokens$ticker)
  cov <- c(cov, vapply(seq_along(fz), function(i) {
    sprintf("%s: frozen, %s", frozen[i], if (is.na(fz[i])) "no points fetched" else paste("newest fetched day", format(fz[i])))
  }, ""))
  if (changed) {
    wrote <- .cd_write(merged$table, CV_SCHEMA, out_path)
    if (!wrote$ok) {
      return(res(3L, wrote$why, failed = failed, untried = untried, withheld = withheld,
                 n_new = merged$n_new, n_restated = merged$n_restated, coverage = cov, frozen = frozen))
    }
  }
  why <- character()
  if (length(failed) > 0L) why <- c(why, sprintf("SKIPPED %d token(s): %s", length(failed), paste(failed, collapse = ", ")))
  if (length(untried) > 0L) why <- c(why, sprintf("not tried after repeated HTTP 429: %s", paste(untried, collapse = ", ")))
  if (length(withheld) > 0L) {
    why <- c(why, sprintf("WITHHELD %d token(s), %d days or more of exact zeros: %s", length(withheld),
                          CV_ZERO_DAYS, paste(withheld, collapse = ", ")))
  }
  if (length(frozen) > 0L) {
    why <- c(why, sprintf("FROZEN %d token(s), newest day more than %d days before today: %s", length(frozen),
                          CV_FROZEN_DAYS, paste(sprintf("%s (%s)", frozen,
                                                        ifelse(is.na(fz), "no points fetched", paste("newest", format(fz)))),
                                                collapse = ", ")))
  }
  if (merged$n_kept > 0L) {
    why <- c(why, sprintf("kept %d stored row(s): the new value was a zero over a positive one", merged$n_kept))
  }
  if (!changed && length(why) == 0L) why <- "nothing new: every fetched value is already stored"
  status <- if (length(withheld) > 0L) 1L else
    if (length(failed) > 0L || length(untried) > 0L || length(frozen) > 0L) 3L else 0L
  res(status, paste(why, collapse = "; "), failed = failed, untried = untried, withheld = withheld,
      n_new = merged$n_new, n_restated = merged$n_restated, n_kept = merged$n_kept, wrote = changed,
      coverage = cov, frozen = frozen)
}

# ── Download ────────────────────────────────────────────────────────
cv_download <- function(out_path, seed = FALSE, client = NULL) {
  if (is.null(client)) client <- hl_drain_hf_client()
  got <- tryCatch(client$hf_download(CV_HF_PATH, out_path), error = function(e) e)
  if (!inherits(got, "error")) {
    if (seed) {
      message("REFUSED: --seed was given but ", CV_HF_PATH, " is already published; a seed never replaces history")
      return(2L)
    }
    chk <- tryCatch(cv_read(out_path), error = function(e) e)
    if (inherits(chk, "error")) {
      message("INDETERMINATE: ", conditionMessage(chk))
      return(3L)
    }
    cat(sprintf("downloaded %s: %d rows, %d tickers, newest %s\n", CV_HF_PATH, nrow(chk$df),
                length(unique(chk$df$ticker)), format(max(.cd_day(chk$df$date), na.rm = TRUE))))
    return(0L)
  }
  # HTTP 404 is the only "no published file" signal; any other error cannot be decided.
  not_found <- inherits(got, "hl_drain_http_error") && identical(as.integer(got$status), 404L)
  if (not_found && seed) {
    cat("seeding: ", CV_HF_PATH, " is not published yet (HTTP 404); nothing was written\n", sep = "")
    return(0L)
  }
  message("INDETERMINATE: ", CV_HF_PATH, " could not be downloaded: ", conditionMessage(got),
          if (not_found) " (no published file; use --seed for the first run)")
  3L
}

# ── Command line ────────────────────────────────────────────────────
.cv_usage <- paste0("usage: crypto_volume_daily.R download [--seed] --out=FILE | ",
                    "fetch [--seed] [--published=FILE] --out=FILE [--tokens=FILE] | ",
                    "guard [--seed] [--old=FILE] --new=FILE")
.cv_valued <- list(download = "out", fetch = c("published", "out", "tokens"), guard = c("old", "new"))
.cv_needed <- list(download = "out", fetch = "out", guard = "new")

.cv_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, fetch_fn = cv_coingecko_fetch,
                     sleep_fn = Sys.sleep, pace = 10, now = Sys.time()) {
  cmd <- if (length(args) > 0L) args[1] else ""
  opts <- args[-1]
  valued <- .cv_valued[[cmd]]
  if (is.null(valued)) { message(.cv_usage); return(2L) }
  is_flag <- opts == "--seed"
  is_val <- grepl(paste0("^--(", paste(valued, collapse = "|"), ")=.+$"), opts)
  bad <- opts[!is_flag & !is_val]
  val <- vapply(valued, function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }, character(1))
  if (length(bad) > 0L || anyNA(val[.cv_needed[[cmd]]])) {
    message(.cv_usage, "\nmissing or unknown argument(s)", if (length(bad) > 0L) paste(":", paste(bad, collapse = " ")))
    return(2L)
  }
  seed <- any(is_flag)
  opt <- function(n) if (is.na(val[[n]])) NULL else val[[n]]

  if (cmd == "download") return(cv_download(val[["out"]], seed = seed, client = client))

  if (cmd == "fetch") {
    tokens <- tryCatch(cv_read_tokens(opt("tokens") %||% .cv_default_tokens()), error = function(e) e)
    if (inherits(tokens, "error")) { message("INDETERMINATE: ", conditionMessage(tokens)); return(3L) }
    r <- cv_run(opt("published"), val[["out"]], tokens, seed = seed, fetch_fn = fetch_fn,
                sleep_fn = sleep_fn, pace = pace, now = now)
    cat(sprintf("new rows: %d, restated rows: %d, file written: %s\n", r$n_new, r$n_restated, r$wrote))
    for (ln in r$coverage) cat("coverage: ", ln, "\n", sep = "")
    if (nzchar(r$why)) message(switch(as.character(r$status), "1" = "FAIL: ", "3" = "INDETERMINATE: ", ""), r$why)
    return(r$status)
  }

  # guard
  g <- cv_guard_files(opt("old"), val[["new"]], seed = seed)
  if (g$status == 0L) cat("guard passed\n")
  if (g$status == 1L) message("FAIL: the new table loses history, breaks a rule or changes its shape; nothing may be published",
                              if (nzchar(g$why)) paste0(" (", g$why, ")"))
  if (g$status == 2L) message("REFUSED: ", g$why)
  if (g$status == 3L) message("INDETERMINATE: ", g$why)
  g$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .cv_main())
}
