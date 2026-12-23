# The quality results file of the Hyperliquid tables: its schema, builder, validator, writer and
# reader (Refs #1099). One file, `hyperliquid/quality_results.parquet`, replaced each weekly run.
# One validator serves the writer and every reader. Needs R/hl_quality.R and
# R/hl_quality_report.R sourced first (the check list and the status words). The job runs this
# with arrow and dplyr only: duckplyr is called by name inside one reader the job never uses.

HLQ_RESULTS_VERSION <- 1L
HLQ_RESULTS_FILE <- "quality_results.parquet"

HLQ_ROW_KINDS <- c("check", "depeg_day", "table_column")
HLQ_BARS_STATES <- c("published", "withheld")
HLQ_MARKET_TYPES <- c("spot", "derivative")
HLQ_LEVELS <- c("table", "market")
HLQ_ROLES <- c("gate", "report", "shown")
# The names of the one raw number a row may carry (HLQ_CHECKS$value_name, plus the two below).
HLQ_VALUE_NAMES <- c("share_zero_volume", "age_days", "n_excepted", "n_real_depeg_days",
                     "n_prelisting", "max_dev_bps", "null_count")

# The columns, their type and the row kinds that must fill them (`required`, "all" = every kind).
# This table is the one home of the file's shape; docs/DATA_SOURCES.md points here.
HLQ_RESULTS_COLS <- data.frame(
  column = c("schema_version", "run_id", "code_revision", "judged_at", "bars_state", "row_kind",
             "check_id", "role", "scope", "grain", "market_type", "level", "market", "pair_name",
             "comparison", "status", "n_problem", "reason", "detail_class", "last_bar", "value",
             "value_name", "day", "grains_out", "column_position", "column_name", "column_type",
             "n_rows", "first_bar"),
  type = c("integer", "character", "character", "POSIXct", "character", "character",
           "character", "character", "character", "character", "character", "character",
           "character", "character", "character", "character", "integer", "character",
           "character", "POSIXct", "double", "character", "Date", "character", "integer",
           "character", "character", "double", "POSIXct"),
  required = c("all", "all", "all", "all", "all", "all",
               "check,depeg_day", "check,depeg_day", "all", "check,depeg_day", "check,depeg_day",
               "check", "", "", "", "check", "", "", "", "", "", "", "", "", "table_column",
               "", "", "", ""),
  stringsAsFactors = FALSE
)

# One row = one of these. NA counts as a value. The validator aborts on a duplicate.
HLQ_RESULTS_KEY <- c("row_kind", "check_id", "level", "scope", "market", "comparison", "day",
                     "column_position")

.hlq_invalid <- function(column, what, ...) {
  env <- parent.frame()
  what <- cli::format_inline(what, .envir = env)
  more <- vapply(list(...), cli::format_inline, character(1), .envir = env)
  head <- paste("quality results: column", cli::format_inline("{.field {column}}"), what)
  cli::cli_abort(c("x" = "{head}", stats::setNames(more, rep("i", length(more)))),
                 class = "hl_quality_results_invalid")
}

.hlq_class_ok <- function(v, type) {
  switch(type,
         integer = is.integer(v), character = is.character(v), double = is.double(v),
         Date = inherits(v, "Date"), POSIXct = inherits(v, "POSIXct"), FALSE)
}

# The run this job belongs to (GITHUB_RUN_ID), else "local"; the code revision (GITHUB_SHA, 40
# hex), else "unknown". The gate and the report read the run id from here: one home.
hl_qr_run_id <- function() {
  id <- Sys.getenv("GITHUB_RUN_ID")
  if (nzchar(id)) id else "local"
}
hl_qr_code_revision <- function() {
  sha <- Sys.getenv("GITHUB_SHA")
  if (grepl("^[0-9a-f]{40}$", sha)) sha else "unknown"
}
hl_qr_meta <- function(bars_state, judged_at) {
  list(run_id = hl_qr_run_id(), code_revision = hl_qr_code_revision(),
       judged_at = judged_at, bars_state = bars_state)
}

# A column of `n` typed NA values.
.hlq_na <- function(type, n) {
  switch(type,
         integer = rep(NA_integer_, n), character = rep(NA_character_, n),
         double = rep(NA_real_, n), Date = as.Date(rep(NA_real_, n)),
         POSIXct = as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC"))
}

# Bind the parts, add every missing column as typed NA, coerce, order the columns, set UTC.
.hlq_assemble <- function(parts) {
  x <- dplyr::bind_rows(parts)
  n <- nrow(x)
  for (i in seq_len(nrow(HLQ_RESULTS_COLS))) {
    col <- HLQ_RESULTS_COLS$column[i]
    type <- HLQ_RESULTS_COLS$type[i]
    v <- if (col %in% names(x)) x[[col]] else .hlq_na(type, n)
    v <- switch(type,
                integer = as.integer(v), character = as.character(v), double = as.double(v),
                Date = as.Date(v), POSIXct = as.POSIXct(v, tz = "UTC"))
    if (type == "POSIXct") attr(v, "tzone") <- "UTC"
    x[[col]] <- v
  }
  x <- as.data.frame(x[HLQ_RESULTS_COLS$column], stringsAsFactors = FALSE)
  rownames(x) <- NULL
  x
}

# Sort on the full key (C-locale order, NA last), so two runs of the same data match byte for byte.
.hlq_sort <- function(x) {
  o <- do.call(order, c(unname(as.list(x[HLQ_RESULTS_KEY])), list(method = "radix", na.last = TRUE)))
  x <- x[o, , drop = FALSE]
  rownames(x) <- NULL
  x
}

# ── Table columns: the schema of each staged table, read from the file itself ──────────────────
# `paths`: named file paths, one per table (names are the table names); `when`: named time column
# of each table (NA where none; the table's first and last bar come from it when it is a Date or a
# POSIXct). Per file: the column names, types and positions from the parquet schema, the row
# count and the null count of each column (one column at a time, so the file is never in R at
# once). A file that is missing or cannot be read gives one row with column_position 0 and why.
hl_qr_table_columns <- function(paths, when = NULL) {
  one <- function(table) {
    path <- paths[[table]]
    no <- function(why) {
      data.frame(scope = table, column_position = 0L, column_name = NA_character_,
                 reason = paste0(table, ": ", why), stringsAsFactors = FALSE)
    }
    if (!file.exists(path)) return(no("the file is missing"))
    rd <- tryCatch(arrow::ParquetFileReader$create(path), error = function(e) e)
    if (inherits(rd, "error")) return(no(paste("unreadable:", conditionMessage(rd))))
    sch <- tryCatch(rd$GetSchema(), error = function(e) e)
    if (inherits(sch, "error")) return(no(paste("unreadable:", conditionMessage(sch))))
    nms <- names(sch)
    types <- vapply(sch$fields, function(f) f$type$ToString(), character(1))
    n_rows <- tryCatch(as.numeric(rd$num_rows), error = function(e) NA_real_)
    nulls <- vapply(nms, function(nm) {
      tab <- tryCatch(arrow::read_parquet(path, col_select = dplyr::all_of(nm), as_data_frame = FALSE),
                      error = function(e) NULL)
      if (is.null(tab)) NA_real_ else as.numeric(tab$column(0L)$null_count)
    }, numeric(1))
    first <- last <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
    wc <- if (is.null(when)) NA_character_ else when[[table]]
    if (!is.na(wc) && wc %in% nms) {
      v <- tryCatch(as.vector(arrow::read_parquet(path, col_select = dplyr::all_of(wc),
                                                  as_data_frame = FALSE)$column(0L)),
                    error = function(e) NULL)
      if (inherits(v, "Date")) v <- as.POSIXct(v)
      if (inherits(v, "POSIXct") && any(!is.na(v))) {
        first <- min(v, na.rm = TRUE); last <- max(v, na.rm = TRUE)
      }
    }
    data.frame(scope = table, column_position = seq_along(nms), column_name = nms,
               column_type = types, n_rows = n_rows, first_bar = first, last_bar = last,
               value = nulls, value_name = "null_count", reason = NA_character_,
               stringsAsFactors = FALSE)
  }
  parts <- lapply(names(paths), one)
  x <- dplyr::bind_rows(parts)
  x$row_kind <- "table_column"
  x
}

# ── The builder ──────────────────────────────────────────────────────────────────────────────────
.hlq_market_type <- function(scope) ifelse(startsWith(scope, "spot"), "spot", "derivative")

# pair name by market id, from the delisted-flag reads of every table; the id itself when unknown
.hlq_pair_lookup <- function(flags) {
  parts <- lapply(flags, function(f) if (is.null(f$data)) NULL else f$data[c("market", "pair_name")])
  d <- dplyr::bind_rows(parts)
  if (nrow(d) == 0L) return(function(m) as.character(m))
  d <- d[!is.na(d$pair_name) & nzchar(d$pair_name) & !duplicated(d$market), , drop = FALSE]
  function(m) {
    pn <- d$pair_name[match(m, d$market)]
    ifelse(is.na(pn), as.character(m), pn)
  }
}

# `report`: hl_quality_report(keep_results = TRUE). `gate_rows`: hl_gate_run()$rows as saved by
# the gate step, or list(why = ...) or NULL. `flags`: the delisted-flag reads by table.
# `table_columns`: hl_qr_table_columns(). `meta`: hl_qr_meta(). Every expected market that has no
# row gets an INDETERMINATE row "no result for this market", so the file is complete and a
# reader never infers absence. Gate checks are NOT RUN, never PASS, when the gate's rows are
# unusable or belong to another run.
hl_qr_build <- function(report, gate_rows, flags, table_columns, meta) {
  pair <- .hlq_pair_lookup(flags %||% list())
  common <- function(kind, n) {
    data.frame(schema_version = rep(HLQ_RESULTS_VERSION, n), run_id = rep(meta$run_id, n),
               code_revision = rep(meta$code_revision, n),
               judged_at = rep(as.POSIXct(meta$judged_at, tz = "UTC"), n),
               bars_state = rep(meta$bars_state, n), row_kind = rep(kind, n),
               stringsAsFactors = FALSE)
  }
  parts <- list()
  add <- function(kind, df) {
    if (is.null(df) || nrow(df) == 0L) return(invisible())
    parts[[length(parts) + 1L]] <<- cbind(common(kind, nrow(df)), df, stringsAsFactors = FALSE)
    invisible()
  }
  role_of <- function(id) HLQ_CHECKS$role[match(id, HLQ_CHECKS$check_id)]
  for (e in report$results) {
    chk <- HLQ_CHECKS[match(e$check_id, HLQ_CHECKS$check_id), ]
    lv <- strsplit(chk$levels, ",", fixed = TRUE)[[1]]
    pm <- e$per_market
    has_pm <- !is.null(pm) && nrow(pm) > 0L && !identical(e$status, "NOT RUN")
    base <- list(check_id = e$check_id, role = chk$role, scope = e$scope, grain = e$grain,
                 market_type = .hlq_market_type(e$scope))
    if (any(c("table", "group") %in% lv) || !has_pm && !all(lv == "market") ||
          identical(e$status, "NOT RUN")) {
      npb <- if (has_pm) sum(pm$n_problem, na.rm = TRUE) else NA_integer_
      add("check", data.frame(base, level = "table", status = e$status, n_problem = as.integer(npb),
                              reason = e$reason, value = e$value,
                              value_name = if (!is.na(e$value)) chk$value_name else NA_character_,
                              stringsAsFactors = FALSE))
    }
    if ("market" %in% lv && has_pm) {
      m <- as.character(pm$market)
      cmp <- if ("comparison" %in% names(pm)) as.character(pm$comparison) else rep(NA_character_, length(m))
      vcol <- chk$value_col
      mrows <- data.frame(
        base, level = "market", market = m, pair_name = pair(m), comparison = cmp,
        status = pm$status, n_problem = as.integer(pm$n_problem), reason = pm$reason,
        value = if (!is.na(vcol) && vcol %in% names(pm)) as.double(pm[[vcol]]) else NA_real_,
        value_name = if (!is.na(vcol) && vcol %in% names(pm)) chk$value_name else NA_character_,
        stringsAsFactors = FALSE)
      if ("last_bar" %in% names(pm)) mrows$last_bar <- pm$last_bar
      add("check", mrows)
      # wholly pre-listing markets left Q1 and Q5 on purpose: shown, not missing
      pre <- setdiff(e$prelisting_only, m)
      if (length(pre) > 0L) {
        add("check", data.frame(base, level = "market", market = pre, pair_name = pair(pre),
                                status = "shown", n_problem = 0L,
                                reason = "only pre-listing bars: not judged here (see Q10)",
                                stringsAsFactors = FALSE))
      }
      ex <- e$expected
      if (is.data.frame(ex)) {
        have <- paste(m, cmp, sep = "\r")
        miss <- ex[!paste(ex$market, ex$comparison, sep = "\r") %in% have, , drop = FALSE]
        if (nrow(miss) > 0L) {
          add("check", data.frame(base, level = "market", market = miss$market,
                                  pair_name = pair(miss$market), comparison = miss$comparison,
                                  status = "INDETERMINATE", n_problem = NA_integer_,
                                  reason = "no result for this market", stringsAsFactors = FALSE))
        }
      } else if (!is.null(ex)) {
        miss <- setdiff(ex, c(m, pre))
        if (length(miss) > 0L) {
          add("check", data.frame(base, level = "market", market = miss, pair_name = pair(miss),
                                  status = "INDETERMINATE", n_problem = NA_integer_,
                                  reason = "no result for this market", stringsAsFactors = FALSE))
        }
      }
    }
    if (e$check_id == "Q7" && is.data.frame(e$details) && nrow(e$details) > 0L) {
      dt <- e$details
      add("depeg_day", data.frame(base, market = as.character(dt$market), pair_name = pair(dt$market),
                                  detail_class = as.character(dt$class), day = as.Date(dt$day),
                                  grains_out = as.character(dt$grains_out),
                                  value = as.double(dt$max_dev_bps), value_name = "max_dev_bps",
                                  stringsAsFactors = FALSE))
    }
  }
  # the gate's rows
  gate_ids <- HLQ_CHECKS$check_id[HLQ_CHECKS$role == "gate"]
  usable <- is.list(gate_rows) && is.null(gate_rows$why) && is.data.frame(gate_rows$tables) &&
    is.data.frame(gate_rows$markets) && identical(gate_rows$run_id, meta$run_id)
  if (usable) {
    mk <- gate_rows$markets
    if (nrow(mk) > 0L) {
      add("check", data.frame(
        check_id = mk$check_id, role = role_of(mk$check_id), scope = mk$scope,
        grain = HL_GATE_BARS$grain[match(mk$scope, HL_GATE_BARS$table)],
        market_type = .hlq_market_type(mk$scope), level = "market", market = mk$market,
        pair_name = pair(mk$market), status = mk$status, n_problem = as.integer(mk$n_open),
        reason = mk$reason, value = as.double(mk$n_excepted), value_name = "n_excepted",
        stringsAsFactors = FALSE))
    }
    tb <- gate_rows$tables
    add("check", data.frame(
      check_id = "GATE", role = "gate", scope = tb$scope,
      grain = HL_GATE_BARS$grain[match(tb$scope, HL_GATE_BARS$table)],
      market_type = .hlq_market_type(tb$scope), level = "table", status = tb$status,
      reason = tb$reason, detail_class = tb$detail_class, stringsAsFactors = FALSE))
  } else {
    why <- if (is.list(gate_rows) && !is.null(gate_rows$why)) {
      paste0("the gate rows could not be built: ", gate_rows$why)
    } else if (is.list(gate_rows) && !identical(gate_rows$run_id, meta$run_id) && !is.null(gate_rows$run_id)) {
      paste0("the gate rows belong to run ", gate_rows$run_id, ", not ", meta$run_id)
    } else {
      paste0("the gate did not finish; see run ", meta$run_id)
    }
    g <- expand.grid(check_id = gate_ids, scope = HL_GATE_BARS$table, stringsAsFactors = FALSE)
    add("check", data.frame(
      check_id = g$check_id, role = "gate", scope = g$scope,
      grain = HL_GATE_BARS$grain[match(g$scope, HL_GATE_BARS$table)],
      market_type = .hlq_market_type(g$scope), level = "table", status = "NOT RUN", reason = why,
      stringsAsFactors = FALSE))
  }
  # the schema of each table
  if (!is.null(table_columns) && nrow(table_columns) > 0L) {
    tc <- table_columns
    tc$grain <- HL_GATE_BARS$grain[match(tc$scope, HL_GATE_BARS$table)]
    add("table_column", tc[setdiff(names(tc), "row_kind")])
  }
  .hlq_sort(.hlq_assemble(parts))
}

# ── The validator: the one definition of a good file, used by the writer and by every reader ────
hl_qr_validate <- function(x) {
  if (!is.data.frame(x)) .hlq_invalid("(table)", "is not a data frame")
  want <- HLQ_RESULTS_COLS$column
  lost <- setdiff(want, names(x))
  if (length(lost) > 0L) .hlq_invalid(lost[1], "is missing", "i" = "all missing: {.val {lost}}")
  extra <- setdiff(names(x), want)
  if (length(extra) > 0L) .hlq_invalid(extra[1], "is not part of version {HLQ_RESULTS_VERSION}", "i" = "all extra: {.val {extra}}")
  for (i in seq_len(nrow(HLQ_RESULTS_COLS))) {
    col <- HLQ_RESULTS_COLS$column[i]
    if (!.hlq_class_ok(x[[col]], HLQ_RESULTS_COLS$type[i])) {
      .hlq_invalid(col, "must be {HLQ_RESULTS_COLS$type[i]}, not {.cls {class(x[[col]])}}")
    }
  }
  oneof <- function(col, allowed, rows = rep(TRUE, nrow(x)), na_ok = FALSE) {
    v <- x[[col]][rows]
    bad <- unique(v[!(v %in% allowed) & !(na_ok & is.na(v))])
    if (length(bad) > 0L) {
      .hlq_invalid(col, "has value{?s} {.val {bad}} outside its vocabulary",
                   "i" = "allowed: {.val {allowed}}")
    }
  }
  if (!all(x$schema_version %in% HLQ_RESULTS_VERSION)) {
    bad <- unique(x$schema_version[!x$schema_version %in% HLQ_RESULTS_VERSION])
    .hlq_invalid("schema_version", "is {.val {bad}}, this code reads version {HLQ_RESULTS_VERSION}")
  }
  oneof("row_kind", HLQ_ROW_KINDS)
  oneof("bars_state", HLQ_BARS_STATES)
  oneof("check_id", HLQ_CHECKS$check_id, na_ok = TRUE)
  oneof("role", HLQ_ROLES, na_ok = TRUE)
  oneof("market_type", HLQ_MARKET_TYPES, na_ok = TRUE)
  oneof("level", HLQ_LEVELS, na_ok = TRUE)
  oneof("status", HLQ_REPORT_STATUS, na_ok = TRUE)
  oneof("value_name", HLQ_VALUE_NAMES, na_ok = TRUE)
  oneof("detail_class", HLQ_GATE_REASON_KINDS, rows = x$check_id %in% "GATE", na_ok = TRUE)
  runs <- unique(x$run_id)
  if (length(runs) > 1L) .hlq_invalid("run_id", "has more than one value: {.val {runs}}")
  for (i in seq_len(nrow(HLQ_RESULTS_COLS))) {
    req <- HLQ_RESULTS_COLS$required[i]
    if (!nzchar(req)) next
    rows <- if (req == "all") rep(TRUE, nrow(x)) else x$row_kind %in% strsplit(req, ",", fixed = TRUE)[[1]]
    col <- HLQ_RESULTS_COLS$column[i]
    if (any(is.na(x[[col]][rows]))) {
      .hlq_invalid(col, "is NA in {sum(is.na(x[[col]][rows]))} row{?s} that must carry it ({req})")
    }
  }
  dup <- duplicated(x[HLQ_RESULTS_KEY])
  if (any(dup)) {
    k <- x[which(dup)[1], HLQ_RESULTS_KEY]
    .hlq_invalid("(key)", "has a duplicate row: {paste(names(k), vapply(k, format, character(1)), sep = '=', collapse = ', ')}",
                 "i" = "{sum(dup)} duplicate row{?s} in all")
  }
  x
}

# ── Writer ─────────────────────────────────────────────────────────────────────────────────────
# Validate, write to a temporary file in `tmp_dir` (outside the stage that is published), read it
# back and validate again, then rename it into place. At no moment does a partial or *.tmp file
# exist under the stage. If the rename fails the temporary file is deleted and this aborts: there
# is no copy fallback, because a half-copied file would be published.
hl_qr_write <- function(x, path, tmp_dir) {
  hl_qr_validate(x)
  if (!is.character(tmp_dir) || length(tmp_dir) != 1L || is.na(tmp_dir) || !dir.exists(tmp_dir)) {
    cli::cli_abort(c("x" = "the temporary folder {.file {tmp_dir}} does not exist"))
  }
  stage <- normalizePath(dirname(dirname(path)), mustWork = FALSE)
  tmp_norm <- normalizePath(tmp_dir, mustWork = FALSE)
  if (identical(tmp_norm, stage) || startsWith(tmp_norm, paste0(stage, .Platform$file.sep))) {
    cli::cli_abort(c("x" = "the temporary folder {.file {tmp_dir}} is inside the stage {.file {stage}}",
                     "i" = "a stray file in the stage would block the whole publish"))
  }
  tmp <- tempfile(tmpdir = tmp_dir, fileext = ".parquet")
  ok <- FALSE
  on.exit(if (!ok) unlink(tmp), add = TRUE)
  arrow::write_parquet(x, tmp)
  back <- hl_qr_validate(.hlq_normalise(hl_qr_reader_arrow(tmp)))
  if (!identical(nrow(back), nrow(x))) {
    cli::cli_abort(c("x" = "the file read back has {nrow(back)} row{?s}, not {nrow(x)}"))
  }
  if (!isTRUE(suppressWarnings(file.rename(tmp, path)))) {
    cli::cli_abort(c("x" = "could not move the results file into {.file {path}}",
                     "i" = "no copy fallback: a half-copied file would be published"))
  }
  ok <- TRUE
  invisible(path)
}

# ── Reader ─────────────────────────────────────────────────────────────────────────────────────
hl_qr_reader_duckplyr <- function(s) dplyr::collect(duckplyr::read_parquet_duckdb(s))
hl_qr_reader_arrow <- function(s) as.data.frame(arrow::read_parquet(s))

# Times are UTC and the rows follow the full key.
.hlq_normalise <- function(x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  for (col in HLQ_RESULTS_COLS$column[HLQ_RESULTS_COLS$type == "POSIXct"]) {
    if (col %in% names(x) && inherits(x[[col]], "POSIXct")) attr(x[[col]], "tzone") <- "UTC"
  }
  x
}

# `source`: a path or an hf:// address. Returns list(state, reason, data); state is "ok" or
# "invalid" (the validator's message is the reason). Every other failure of the read, a missing
# file included, is rethrown: only the caller knows what a missing file means.
hl_qr_read <- function(source, reader = hl_qr_reader_duckplyr) {
  x <- .hlq_normalise(reader(source))
  v <- tryCatch(hl_qr_validate(x), hl_quality_results_invalid = function(e) e)
  if (inherits(v, "error")) return(list(state = "invalid", reason = conditionMessage(v), data = NULL))
  list(state = "ok", reason = "", data = .hlq_sort(x))
}
