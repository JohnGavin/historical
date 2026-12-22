#!/usr/bin/env Rscript
# scripts/check_series_order.R -- date-order gate for every stored series (#1233).
#
# WHY THIS EXISTS: with duckplyr attached for the whole pipeline, left_join(),
# summarise(.by =) and distinct() could return rows in a different order than
# dplyr. 32 stored targets ended up with a dated series that was not in date
# order, and every cumprod()/cummax()/rolling statistic downstream of them is
# order-dependent. Nothing looked at the stored data, so it went unseen.
# docs/_targets.R no longer attaches duckplyr (the cause, guarded by
# tests/testthat/test-duckplyr-not-attached-1233.R); this script is the
# tripwire for the whole class: whatever scrambles a series next, or removes
# its sort, shows up here after the build.
#
# It is a TRIPWIRE, not a proof. It reads the stored objects of a targets
# store (read-only) and checks that the date column (any Date or POSIXct
# column; see below for several) of every table is strictly increasing, within
# each series when the table holds several. A table whose order is wrong in a
# way that keeps dates increasing is not covered, nor is a month stored as text.
#
# CLASSIFICATION, per stored target (type stem or branch):
#   * format "file" / "file_fast" target ............ N/A  (no table to read)
#   * NULL or not a data frame / list of data frames  N/A
#   * data frame (or a data frame one list level down; path is
#     "<target>$<element>") with no Date/POSIXct column: N/A
#   * several Date/POSIXct columns: the one named `date` is the index; if none
#     is named `date` the table is N/A when it has one row, else INDETERMINATE
#     ("several date columns, none named date"): the gate does not guess
#   * otherwise the table is examined, NA dates ignored:
#       - dates unique: ONE series. Strictly increasing, else FAIL.
#       - dates repeat: a PANEL. The key is the smallest set (up to 3) of
#         non-numeric columns (character, factor, logical) that makes
#         (key, date) unique AND groups at least one pair of rows (a key that
#         is unique per row would make every check vacuous, so it is refused).
#         Strictly increasing within each key value, else FAIL.
#         No such key: INDETERMINATE (the gate cannot say what a series is).
#   * the object cannot be read: INDETERMINATE (never exemptable).
#
# ALLOW-LIST data/series_order_allow.tsv (columns target, path, index, key,
# reason; tab separated; lines starting with # are comments). One row per table
# the gate cannot decide on its own. `reason` is mandatory on every row (a row
# without one is a usage error, exit 2) and reads "<category>: <why>".
#   * index non-empty (key optional, comma separated for several columns): the
#     table IS checked, using that Date/POSIXct column as the series index and
#     that key. It is not an exemption: dates out of order are still a FAIL.
#     A key that yields one row per group (>= 2 dated rows) compares nothing and
#     is INDETERMINATE, naming the row.
#     Use it for a table with several date columns, or a panel whose key cannot
#     be inferred.
#   * index empty: the table is exempt, counted as ALLOW-LISTED (a summary line
#     gives the count per reason category). Applies only to a unit that would
#     be FAIL or shape-based INDETERMINATE from a table that WAS read; an
#     unreadable object or a check that errored stays INDETERMINATE (exit 3)
#     even with an exempt row. A row that matches a unit that passes is
#     printed as unused.
#   * a row whose (target, path) is not in the store, or an index row whose
#     index or key column is missing from the table (or whose index is not a
#     Date/POSIXct column), is INDETERMINATE for that row: a stale allow-list
#     must not pass silently. The message names the row.
#
# USAGE:
#   Rscript scripts/check_series_order.R [STORE] [--allow=FILE]
#     STORE   targets store directory (default: <repo root>/docs/_targets)
#     --allow allow-list file (default: <repo root>/data/series_order_allow.tsv)
#   The repo root is the parent of scripts/, so the defaults work from any cwd.
#
# EXIT CODES (the repo's checks-must-distinguish-unknown convention):
#   0  PASS   at least one table examined, none FAIL, none INDETERMINATE
#   1  FAIL   at least one table has dates out of order (printed: target,
#             path, key, first bad row)
#   2  usage  bad argument, store directory missing, or a malformed allow-list
#   3  INDETERMINATE  nothing FAILed but something could not be decided
#             (unreadable object, no key for a panel, tar_meta() failed), or
#             zero tables were examined (a gate that checked nothing is not a pass)
#   FAIL wins over INDETERMINATE when both occur.
#
# scripts/build.sh runs this after tar_make() (Step 2d): gate 1 -> build 1,
# gate 2 or 3 -> build 2, as for Step 2c.
#
# The logic lives in `.cso_*` functions and the check only RUNS when this file
# is the Rscript entry point (sys.nframe() == 0), so tests can source() it,
# the same pattern as scripts/check_pkg_staleness.R.

# Repo root = parent of the directory holding this script, so the default store
# and allow-list do not depend on the current directory. Run as
# `Rscript <path>/check_series_order.R` the path is in --file=; when source()d
# (tests) fall back to the source file, then to the working directory.
.cso_repo_root <- function() {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (is.null(f) || !length(f) || !nzchar(f[[1L]])) return(getwd())
  normalizePath(file.path(dirname(f[[1L]]), ".."), mustWork = FALSE)
}

.cso_index_col <- "date"
.cso_max_key_size <- 3L
.cso_max_key_candidates <- c(`1` = Inf, `2` = 12L, `3` = 8L)

# Usage problems (exit 2) are a classed error, caught by the entry point.
.cso_usage_abort <- function(msg) {
  cli::cli_abort("{msg}", class = "cso_usage_error", call = NULL)
}

.cso_is_datelike <- function(x) inherits(x, c("Date", "POSIXct"))

# Dense integer codes for one vector (NA is a value of its own).
.cso_codes <- function(x) match(x, unique(x))

# Combine two code vectors into one dense code vector.
.cso_combine <- function(a, b) {
  raw <- a * (max(b) + 1) + b
  match(raw, unique(raw))
}

.cso_key_codes <- function(df, cols) {
  codes <- .cso_codes(df[[cols[[1L]]]])
  for (nm in cols[-1L]) codes <- .cso_combine(codes, .cso_codes(df[[nm]]))
  codes
}

# Smallest key (up to .cso_max_key_size columns) for a table whose dates repeat.
# Returns the column names, or NULL when there is none.
.cso_infer_key <- function(df, dnum, drop = .cso_index_col) {
  cand <- setdiff(names(df), drop)
  cand <- cand[vapply(cand, function(n) {
    x <- df[[n]]
    is.character(x) || is.factor(x) || is.logical(x)
  }, logical(1))]
  if (!length(cand)) return(NULL)
  drank <- .cso_codes(dnum)
  n <- length(dnum)
  for (k in seq_len(.cso_max_key_size)) {
    limit <- .cso_max_key_candidates[[as.character(k)]]
    pool <- if (is.finite(limit)) utils::head(cand, limit) else cand
    if (length(pool) < k) next
    for (cols in utils::combn(pool, k, simplify = FALSE)) {
      kc <- .cso_key_codes(df, cols)
      # A key unique per row would pass every group check vacuously.
      if (max(kc) >= n) next
      if (anyDuplicated(.cso_combine(kc, drank)) == 0L) return(cols)
    }
  }
  NULL
}

# Which column is the table's series date? Every Date/POSIXct column is a
# candidate: none -> N/A; one -> that one; several -> the one named `date`;
# several with none named `date` -> N/A for a one-row table (nothing to order),
# else INDETERMINATE (guessing which is the index would be a silent pass or a
# false FAIL, e.g. date_min/date_max of a summary).
# Returns list(status = NA or a status, col, detail).
.cso_pick_date_col <- function(df) {
  cols <- names(df)[vapply(df, .cso_is_datelike, logical(1))]
  if (!length(cols)) {
    return(list(status = "N/A", col = NA_character_,
                detail = "no Date/POSIXct column"))
  }
  if (length(cols) == 1L) {
    return(list(status = NA_character_, col = cols, detail = ""))
  }
  if (.cso_index_col %in% cols) {
    return(list(status = NA_character_, col = .cso_index_col, detail = ""))
  }
  if (nrow(df) <= 1L) {
    return(list(status = "N/A", col = NA_character_,
                detail = "one row, several date columns"))
  }
  list(status = "INDETERMINATE", col = NA_character_, detail = paste0(
    "several date columns, none named date: ", paste(cols, collapse = ", ")))
}

# Check one table. Returns list(status, key, n_rows, n_groups, detail).
# status is one of "PASS", "FAIL", "INDETERMINATE", "N/A".
.cso_check_table <- function(df, date_col = NULL, key_given = NULL, label = "") {
  res <- function(status, key = "none", n_groups = 0L, detail = "") {
    list(status = status, key = key, n_rows = nrow(df),
         n_groups = n_groups, detail = detail)
  }
  if (is.null(date_col)) {
    dc <- .cso_pick_date_col(df)
    if (!is.na(dc$status)) return(res(dc$status, detail = dc$detail))
    date_col <- dc$col
  }
  d_all <- as.numeric(df[[date_col]])
  keep <- which(!is.na(d_all))
  if (length(keep) <= 1L) {
    return(res("PASS", n_groups = as.integer(length(keep) == 1L),
               detail = "fewer than 2 dated rows"))
  }
  dnum <- d_all[keep]
  fmt_date <- function(v) format(df[[date_col]][v])

  if (is.null(key_given) && anyDuplicated(dnum) == 0L) {
    bad <- which(diff(dnum) <= 0)
    if (!length(bad)) return(res("PASS", n_groups = 1L))
    i <- bad[[1L]]
    return(res("FAIL", n_groups = 1L, detail = sprintf(
      "first bad row %d: date %s follows %s (%d backward step%s)",
      keep[[i + 1L]], fmt_date(keep[[i + 1L]]), fmt_date(keep[[i]]),
      length(bad), if (length(bad) == 1L) "" else "s"
    )))
  }

  sub <- df[keep, , drop = FALSE]
  key <- if (is.null(key_given)) .cso_infer_key(sub, dnum, drop = date_col) else key_given
  if (is.null(key)) {
    return(res("INDETERMINATE", detail = paste0(
      "dates repeat and no set of up to ", .cso_max_key_size,
      " non-numeric columns makes (key, date) unique"
    )))
  }
  g <- .cso_key_codes(sub, key)
  if (!is.null(key_given) && max(g) >= length(g)) {
    # A key unique per row makes the order check vacuous (as for an inferred key).
    return(res("INDETERMINATE", key = paste(key, collapse = "+"), detail = paste0(
      label, "key '", paste(key, collapse = "+"),
      "' yields one row per group (", length(g), " dated rows), so no order is compared"
    )))
  }
  ord <- order(g, seq_along(g))
  gs <- g[ord]
  ds <- dnum[ord]
  n <- length(gs)
  bad <- which(gs[-1L] == gs[-n] & ds[-1L] <= ds[-n])
  key_str <- paste(key, collapse = "+")
  n_groups <- max(g)
  if (!length(bad)) return(res("PASS", key = key_str, n_groups = n_groups))
  i <- bad[[1L]]
  row_bad <- keep[ord[[i + 1L]]]
  row_prev <- keep[ord[[i]]]
  key_val <- paste(vapply(key, function(k) as.character(df[[k]][row_bad]),
                          character(1)), collapse = " / ")
  res("FAIL", key = key_str, n_groups = n_groups, detail = sprintf(
    "first bad row %d (%s = %s): date %s follows %s; %d of %d group%s going backwards",
    row_bad, key_str, key_val, fmt_date(row_bad), fmt_date(row_prev),
    length(unique(gs[bad])), n_groups, if (n_groups == 1L) "" else "s"
  ))
}

# The (path, data frame) pairs inside one stored object: the object itself, or
# the data frames one list level down. Empty when the object holds no table.
.cso_tables_in <- function(obj, target) {
  if (is.data.frame(obj)) return(list(list(path = target, df = obj)))
  if (!is.list(obj) || is.null(obj)) return(list())
  nms <- names(obj)
  out <- list()
  for (j in seq_along(obj)) {
    el <- obj[[j]]
    if (is.data.frame(el)) {
      lab <- if (!is.null(nms) && !is.na(nms[[j]]) && nzchar(nms[[j]])) {
        nms[[j]]
      } else {
        paste0("[[", j, "]]")
      }
      out[[length(out) + 1L]] <- list(path = paste0(target, "$", lab), df = el)
    }
  }
  out
}

# Read the allow-list. Returns a data frame (target, path, index, key, reason)
# or aborts with a classed error (caught by .cso_main as a usage error).
.cso_allow_cols <- c("target", "path", "index", "key", "reason")
.cso_read_allow <- function(path) {
  empty <- as.data.frame(
    stats::setNames(rep(list(character()), 5L), .cso_allow_cols),
    stringsAsFactors = FALSE)
  if (is.null(path)) return(empty)
  if (!file.exists(path)) {
    .cso_usage_abort(paste0("allow-list file not found: ", path))
  }
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(trimws(lines)) & !startsWith(lines, "#")]
  if (!length(lines) || !identical(strsplit(lines[[1L]], "\t")[[1L]], .cso_allow_cols)) {
    .cso_usage_abort(paste0(
      "allow-list header must be ", paste(.cso_allow_cols, collapse = "<TAB>"),
      ": ", path))
  }
  al <- utils::read.delim(text = lines, sep = "\t", quote = "", comment.char = "",
                          colClasses = "character", stringsAsFactors = FALSE,
                          na.strings = character(), fill = TRUE)
  if (!identical(names(al), .cso_allow_cols)) {
    .cso_usage_abort(paste0("allow-list has the wrong columns: ", path))
  }
  al[] <- lapply(al, trimws)
  no_reason <- which(!nzchar(al$reason))
  if (length(no_reason)) {
    .cso_usage_abort(paste0(
      "allow-list row(s) without a reason (every entry must say why): ",
      paste(no_reason, collapse = ", "), " in ", path))
  }
  key_no_index <- which(!nzchar(al$index) & nzchar(al$key))
  if (length(key_no_index)) {
    .cso_usage_abort(paste0(
      "allow-list row(s) with a key but no index: ",
      paste(key_no_index, collapse = ", "), " in ", path))
  }
  al
}

# Check one table through its allow-list row (index, optional key). A missing
# or wrong-typed index or key column is INDETERMINATE and names the row.
.cso_check_indexed <- function(df, row) {
  fail <- function(msg) list(status = "INDETERMINATE", key = "none",
                             n_rows = nrow(df), n_groups = NA_integer_,
                             detail = msg)
  idx <- row$index
  if (!idx %in% names(df)) {
    return(fail(paste0("allow-list row ", row$target, " / ", row$path,
                       ": index column '", idx, "' is not in the table")))
  }
  if (!.cso_is_datelike(df[[idx]])) {
    return(fail(paste0("allow-list row ", row$target, " / ", row$path,
                       ": index column '", idx, "' is not a Date/POSIXct column")))
  }
  key <- NULL
  if (nzchar(row$key)) {
    key <- trimws(strsplit(row$key, ",", fixed = TRUE)[[1L]])
    miss <- setdiff(key, names(df))
    if (length(miss)) {
      return(fail(paste0("allow-list row ", row$target, " / ", row$path,
                         ": key column(s) not in the table: ",
                         paste(miss, collapse = ", "))))
    }
  }
  .cso_check_table(df, date_col = idx, key_given = key,
                   label = paste0("allow-list row ", row$target, " / ", row$path, ": "))
}

# Examine every target of a store. Returns a data frame, one row per unit:
# target, path, status, key, n_rows, n_groups, detail.
.cso_scan_store <- function(store_path, allow = NULL) {
  if (is.null(allow)) allow <- .cso_read_allow(NULL)
  indexed_rows <- allow[nzchar(allow$index), , drop = FALSE]
  indexed <- character()
  meta <- as.data.frame(targets::tar_meta(store = store_path))
  meta <- meta[meta$type %in% c("stem", "branch"), , drop = FALSE]
  rows <- list()
  # exemptable: TRUE only for a result about a table that WAS read (a shape
  # or order verdict). An unreadable object or a check that errored is never
  # exemptable: an exempt allow-list row excuses a table's date layout, not an
  # object nobody could read.
  add <- function(target, path, status, key = "none", n_rows = NA_integer_,
                  n_groups = NA_integer_, detail = "", exemptable = FALSE) {
    rows[[length(rows) + 1L]] <<- data.frame(
      target = target, path = path, status = status, key = key,
      n_rows = n_rows, n_groups = n_groups, detail = detail,
      exemptable = exemptable, stringsAsFactors = FALSE)
  }
  for (i in seq_len(nrow(meta))) {
    nm <- meta$name[[i]]
    fmt <- meta$format[[i]]
    if (!is.na(fmt) && fmt %in% c("file", "file_fast")) {
      add(nm, nm, "N/A", detail = "file-format target")
      next
    }
    # A read failure is reported (INDETERMINATE), never raised; the warning
    # readRDS() emits before it errors is folded into the same message.
    read_warnings <- character()
    obj <- withCallingHandlers(
      tryCatch(targets::tar_read_raw(nm, store = store_path),
               error = function(e) e),
      warning = function(w) {
        read_warnings <<- c(read_warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (inherits(obj, "error")) {
      add(nm, nm, "INDETERMINATE", detail = paste0(
        "object unreadable: ", conditionMessage(obj),
        if (length(read_warnings)) paste0(" (", read_warnings[[1L]], ")") else ""
      ))
      next
    }
    tabs <- .cso_tables_in(obj, nm)
    if (!length(tabs)) {
      add(nm, nm, "N/A", detail = "not a table")
    }
    for (tb in tabs) {
      hit <- which(indexed_rows$target == nm & indexed_rows$path == tb$path)
      if (length(hit)) indexed <- c(indexed, paste(nm, tb$path, sep = "\r"))
      r <- tryCatch(if (length(hit)) {
        .cso_check_indexed(tb$df, indexed_rows[hit[[1L]], , drop = FALSE])
      } else {
        .cso_check_table(tb$df)
      }, error = function(e) {
        list(status = "INDETERMINATE", key = "none", n_rows = nrow(tb$df),
             n_groups = NA_integer_, exemptable = FALSE,
             detail = paste0("check errored: ", conditionMessage(e)))
      })
      add(nm, tb$path, r$status, r$key, r$n_rows, r$n_groups, r$detail,
          exemptable = !identical(r$exemptable, FALSE))
    }
    rm(obj, tabs)
  }
  units <- if (!length(rows)) {
    data.frame(target = character(), path = character(),
               status = character(), key = character(),
               n_rows = integer(), n_groups = integer(),
               detail = character(), exemptable = logical(),
               stringsAsFactors = FALSE)
  } else {
    do.call(rbind, rows)
  }
  attr(units, "indexed") <- indexed
  units
}

# Run the gate. RETURNS an exit status (does not quit), so tests can call it.
.cso_main <- function(store_path = file.path(.cso_repo_root(), "docs", "_targets"),
                      allow_path = file.path(.cso_repo_root(), "data", "series_order_allow.tsv")) {
  out <- function(...) cat(..., "\n", sep = "")
  out("=== scripts/check_series_order.R (#1233) ===")
  if (!dir.exists(store_path)) {
    out("!!! targets store not found: ", store_path)
    out("::VERIFY:SERIES_ORDER_STATUS:: 2")
    return(2L)
  }
  allow <- tryCatch(.cso_read_allow(allow_path), cso_usage_error = function(e) e)
  if (inherits(allow, "error")) {
    out("!!! ", conditionMessage(allow))
    out("::VERIFY:SERIES_ORDER_STATUS:: 2")
    return(2L)
  }
  out("store: ", store_path)
  out("allow-list: ", if (is.null(allow_path)) "none" else allow_path,
      " (", nrow(allow), " row", if (nrow(allow) == 1L) "" else "s", ")")

  units <- tryCatch(.cso_scan_store(store_path, allow), error = function(e) e)
  if (inherits(units, "error")) {
    out("INDETERMINATE: could not read the store: ", conditionMessage(units))
    out("::VERIFY:SERIES_ORDER_STATUS:: 3")
    return(3L)
  }

  allow_key <- paste(allow$target, allow$path, sep = "\r")
  unit_key <- paste(units$target, units$path, sep = "\r")
  has_index <- nzchar(allow$index)

  # A row naming a table the store does not hold (or an index row whose table
  # was not reached) is stale: INDETERMINATE, naming the row.
  stale <- (!(allow_key %in% unit_key)) |
    (has_index & !(allow_key %in% attr(units, "indexed")))
  if (any(stale)) {
    st_rows <- allow[stale, , drop = FALSE]
    units <- rbind(units, data.frame(
      target = st_rows$target, path = st_rows$path, status = "INDETERMINATE",
      key = "none", n_rows = NA_integer_, n_groups = NA_integer_,
      detail = paste0("allow-list row matches no table in the store (stale row): ",
                      st_rows$target, " / ", st_rows$path),
      exemptable = FALSE, stringsAsFactors = FALSE))
  }

  exempt_key <- allow_key[!has_index]
  allowed <- units$status %in% c("FAIL", "INDETERMINATE") &
    units$exemptable &
    paste(units$target, units$path, sep = "\r") %in% exempt_key
  allowed_key <- paste(units$target, units$path, sep = "\r")[allowed]
  units$status[allowed] <- "ALLOW-LISTED"
  unused <- allow[!has_index & !stale & !(allow_key %in% allowed_key), , drop = FALSE]

  for (st in c("FAIL", "INDETERMINATE")) {
    sel <- units[units$status == st, , drop = FALSE]
    for (i in seq_len(nrow(sel))) {
      out("[", st, "] target=", sel$target[[i]], " path=", sel$path[[i]],
          " key=", sel$key[[i]], " -- ", sel$detail[[i]])
    }
  }
  for (i in seq_len(nrow(unused))) {
    out("[UNUSED-ALLOW] target=", unused$target[[i]], " path=", unused$path[[i]],
        " matched no failing or undecided unit (", unused$reason[[i]], ")")
  }
  exempt_rows <- allow[!has_index & allow_key %in% allowed_key, , drop = FALSE]
  if (nrow(exempt_rows)) {
    cat_of <- ifelse(grepl(":", exempt_rows$reason, fixed = TRUE),
                     sub(":.*$", "", exempt_rows$reason), "uncategorised")
    tab <- table(cat_of)
    out("ALLOW-LISTED BY REASON: ",
        paste0(names(tab), "=", as.integer(tab), collapse = ", "))
  }
  n_indexed <- sum(has_index & !stale)
  if (n_indexed) out("CHECKED VIA ALLOW-LIST INDEX: ", n_indexed)

  n <- function(s) sum(units$status == s)
  out("COUNTS: PASS=", n("PASS"), " FAIL=", n("FAIL"),
      " INDETERMINATE=", n("INDETERMINATE"), " N/A=", n("N/A"),
      " ALLOW-LISTED=", n("ALLOW-LISTED"))
  examined <- n("PASS") + n("FAIL") + n("INDETERMINATE") + n("ALLOW-LISTED")
  out("EXAMINED: ", examined)
  out("ALLOW-LIST ROWS: ", nrow(allow))

  status <- if (n("FAIL") > 0L) {
    1L
  } else if (n("INDETERMINATE") > 0L || examined == 0L) {
    3L
  } else {
    0L
  }
  verdict <- c(`0` = "PASS", `1` = "FAIL", `3` = "INDETERMINATE")[[as.character(status)]]
  if (status == 3L && examined == 0L && n("INDETERMINATE") == 0L) {
    out("INDETERMINATE: no table was examined, so nothing was verified")
  }
  out("RESULT: ", verdict)
  out("::VERIFY:SERIES_ORDER_STATUS:: ", status)
  status
}

.cso_parse_args <- function(args) {
  store <- NULL
  allow <- file.path(.cso_repo_root(), "data", "series_order_allow.tsv")
  for (a in args) {
    if (startsWith(a, "--allow=")) {
      allow <- sub("^--allow=", "", a)
    } else if (startsWith(a, "--")) {
      .cso_usage_abort(paste0("unknown option: ", a))
    } else if (is.null(store)) {
      store <- a
    } else {
      .cso_usage_abort(paste0("unexpected extra argument: ", a))
    }
  }
  list(store = if (is.null(store)) file.path(.cso_repo_root(), "docs", "_targets") else store,
       allow = allow)
}

if (sys.nframe() == 0) {
  parsed <- tryCatch(.cso_parse_args(commandArgs(trailingOnly = TRUE)),
                     cso_usage_error = function(e) e)
  if (inherits(parsed, "error")) {
    cat("!!! ", conditionMessage(parsed), "\n", sep = "")
    cat("Usage: Rscript scripts/check_series_order.R [STORE] [--allow=FILE]\n")
    quit(status = 2L, save = "no")
  }
  status <- .cso_main(parsed$store, parsed$allow)
  quit(status = status, save = "no")
}
