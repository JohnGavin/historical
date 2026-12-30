#!/usr/bin/env Rscript
# Audit the snapshot-test ratio required by .claude/rules/snapshot-test-policy.md
# (and the global ~/docs_gh/llm/.claude/rules/snapshot-tests-mandatory.md) across
# every tests/testthat/test-*.R file in this repo.
#
# The policy's minimum-ratio rule:
#   1-3 test_that() blocks  -> at least 1 snapshot call
#   4-8 test_that() blocks  -> at least 2 snapshot calls
#   9+  test_that() blocks  -> at least 30% of the block count, as snapshot calls
#
# A "snapshot call" is any of: expect_snapshot, expect_snapshot_value,
# expect_snapshot_file, expect_snapshot_output, expect_snapshot_error,
# expect_snapshot_warning -- bare or namespace-qualified (testthat::expect_snapshot).
#
# Deliberately base R only, no new package dependencies. Files are parsed with
# parse()/the language-object AST (not regex) so that e.g. a snapshot call
# mentioned only in a comment or a string literal is never miscounted.
#
# Usage:
#   Rscript scripts/audit_snapshot_ratio.R [--dirs=d1,d2] [--root=PATH]
#                                           [--out=FILE] [--quiet]
#                                           [--baseline=FILE |
#                                            --write-baseline=FILE [--allow-increase]]
#                                           [-h|--help]
#
#   --dirs   Comma-separated list of directories (relative to --root, or
#            absolute) to scan for test-*.R files. Default:
#            "tests/testthat,packages/historicaldata/tests/testthat"
#   --root   Repository root used to resolve relative --dirs entries.
#            Default: the parent of this script's own directory.
#   --out    Also write the markdown report to this file.
#   --quiet  Print only the summary line, not the per-file table.
#
# Ratchet (#578 Phase 3): tests/snapshot_ratio_baseline.tsv records, for every
# file currently below its ratio, how many snapshot calls it is short
# (`file<TAB>shortfall`, '#' comment lines allowed, rows radix-sorted). It is
# the one home of the allowed gap; a file not listed is allowed a shortfall of
# 0. scripts/verify.sh runs the check on every full verification.
#
#   --baseline=FILE        Check mode. The committed baseline must EXACTLY equal
#                          the current scan. FAIL (exit 1) when a file's
#                          shortfall is above its row (a new below-ratio file
#                          counts: its row is 0) or below its row (a snapshot
#                          was added: lower the row), or a row names a file that
#                          does not exist under --root. A relative FILE resolves
#                          against --root.
#   --write-baseline=FILE  Write the baseline from the current scan. Against an
#                          existing FILE it is lower-only: it refuses (exit 1,
#                          writes nothing) when any row would rise or a new row
#                          would appear. Creating the file for the first time
#                          needs --allow-increase too.
#   --allow-increase       Permit --write-baseline to raise or add rows. The
#                          change shows in the TSV diff and is a review
#                          decision, never a way to make a failing check pass.
#
# Exit codes (see ~/docs_gh/llm/.claude/rules/exit-code-conventions.md, llm#1140):
#   0  PASS         -- every scanned file meets its minimum-ratio requirement
#                      (without --baseline), or the baseline matches the scan
#                      exactly (with --baseline), or the baseline was written
#   1  FAIL         -- at least one file is below the required ratio (without
#                      --baseline), or the baseline does not match the scan, or
#                      --write-baseline refused to raise a row
#   2  usage error  -- bad flag, both --baseline and --write-baseline,
#                      --allow-increase without --write-baseline, or an
#                      explicitly-named directory does not exist
#   3  INDETERMINATE -- zero test files were found, or one or more matched
#                       files could not be parsed (so compliance for those
#                       files is unknown, not "compliant" and not "below"), or
#                       the baseline is missing, unreadable, malformed (bad or
#                       duplicate row), or empty while files are below ratio.
#                       Nothing is written when --write-baseline gets exit 3.

# ── CLI ──────────────────────────────────────────────────────────────────────

.args_raw <- commandArgs(trailingOnly = TRUE)

.usage <- function() {
  cat(
    "Usage: Rscript scripts/audit_snapshot_ratio.R [--dirs=d1,d2] [--root=PATH] [--out=FILE] [--quiet] [--baseline=FILE | --write-baseline=FILE [--allow-increase]] [-h|--help]\n",
    file = stderr()
  )
}

if (any(.args_raw %in% c("-h", "--help"))) {
  .usage()
  quit(status = 0L)
}

.get_flag <- function(args, name) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit) == 0L) return(NULL)
  sub(paste0("^--", name, "="), "", hit[[length(hit)]])
}

.unknown <- Filter(function(a) {
  !grepl("^--(dirs|root|out|baseline|write-baseline)=", a) &&
    !(a %in% c("--quiet", "--allow-increase"))
}, .args_raw)
if (length(.unknown) > 0L) {
  cat("audit_snapshot_ratio.R: unrecognised argument(s): ",
      paste(.unknown, collapse = ", "), "\n", sep = "", file = stderr())
  .usage()
  quit(status = 2L)
}

.quiet <- "--quiet" %in% .args_raw
.allow_increase <- "--allow-increase" %in% .args_raw
.baseline_arg <- .get_flag(.args_raw, "baseline")
.write_baseline_arg <- .get_flag(.args_raw, "write-baseline")

.usage_error <- function(msg) {
  cat("audit_snapshot_ratio.R: ", msg, "\n", sep = "", file = stderr())
  .usage()
  quit(status = 2L)
}
if (!is.null(.baseline_arg) && !is.null(.write_baseline_arg)) {
  .usage_error("--baseline and --write-baseline cannot be used together")
}
if (.allow_increase && is.null(.write_baseline_arg)) {
  .usage_error("--allow-increase only applies with --write-baseline")
}
if (identical(.baseline_arg, "") || identical(.write_baseline_arg, "")) {
  .usage_error("--baseline / --write-baseline need a file name")
}

.script_path <- local({
  a <- commandArgs(trailingOnly = FALSE)
  hit <- grep("^--file=", a, value = TRUE)
  if (length(hit) == 1L) normalizePath(sub("^--file=", "", hit)) else NA_character_
})

.default_root <- if (!is.na(.script_path)) {
  dirname(dirname(.script_path)) # <repo>/scripts/audit_snapshot_ratio.R -> <repo>
} else {
  getwd()
}

.root_arg <- .get_flag(.args_raw, "root")
.root <- if (!is.null(.root_arg)) .root_arg else .default_root

if (!dir.exists(.root)) {
  cat("audit_snapshot_ratio.R: --root does not exist: ", .root, "\n", sep = "", file = stderr())
  quit(status = 2L)
}

.dirs_arg <- .get_flag(.args_raw, "dirs")
.dirs_rel <- if (!is.null(.dirs_arg)) {
  strsplit(.dirs_arg, ",", fixed = TRUE)[[1]]
} else {
  c("tests/testthat", "packages/historicaldata/tests/testthat")
}

.resolve_dir <- function(d) if (isTRUE(grepl("^(/|~)", d))) path.expand(d) else file.path(.root, d)
.dirs <- vapply(.dirs_rel, .resolve_dir, character(1))

.missing_dirs <- .dirs[!dir.exists(.dirs)]
if (length(.missing_dirs) > 0L) {
  cat("audit_snapshot_ratio.R: directory does not exist: ",
      paste(.missing_dirs, collapse = ", "), "\n", sep = "", file = stderr())
  quit(status = 2L)
}

.out_file <- .get_flag(.args_raw, "out")

# ── AST-based counters ───────────────────────────────────────────────────────

SNAPSHOT_FNS <- c(
  "expect_snapshot", "expect_snapshot_value", "expect_snapshot_file",
  "expect_snapshot_output", "expect_snapshot_error", "expect_snapshot_warning"
)

# Name of the function being called in a language `call` object, resolving
# both bare calls (`fn(...)`) and namespace-qualified ones
# (`pkg::fn(...)` / `pkg:::fn(...)`) to the bare function name. Returns
# NA_character_ for anything else (a call through a variable, `(expr)(...)`,
# etc.) -- those simply never match a target name below.
call_name <- function(e) {
  if (!is.call(e)) return(NA_character_)
  head <- e[[1]]
  if (is.symbol(head)) return(as.character(head))
  if (is.call(head) && length(head) == 3L) {
    op <- tryCatch(as.character(head[[1]]), error = function(e) NA_character_)
    if (identical(op, "::") || identical(op, ":::")) {
      return(as.character(head[[3]]))
    }
  }
  NA_character_
}

# Recursively counts test_that()/snapshot/expect_* calls anywhere in a parsed
# expression tree -- including inside for/if/function bodies, so a snapshot
# assertion nested in a loop or a helper closure is still counted.
scan_exprs <- function(exprs) {
  n_test_that <- 0L
  n_snapshot  <- 0L
  n_expect    <- 0L

  # A pairlist entry for a formal argument with no default (e.g. the `y` in
  # `function(x, y) ...`) is R's internal "missing argument" sentinel, not an
  # ordinary empty symbol. Merely *referencing* it once it has been assigned
  # to an ordinary variable (as the `for (item in ...)` loop below does)
  # raises "argument ... is missing, with no default" -- not a real parse
  # problem, just an unfillable leaf with nothing further to descend into.
  # Caught narrowly by message text so any other, genuine error still
  # propagates rather than being silently swallowed.
  recurse <- function(e) {
    tryCatch({
      if (is.call(e)) {
        nm <- call_name(e)
        if (!is.na(nm)) {
          if (identical(nm, "test_that")) n_test_that <<- n_test_that + 1L
          if (nm %in% SNAPSHOT_FNS)       n_snapshot  <<- n_snapshot + 1L
          if (grepl("^expect_", nm))      n_expect    <<- n_expect + 1L
        }
        for (i in seq_along(e)) recurse(e[[i]])
      } else if (is.pairlist(e)) {
        for (item in as.list(e)) recurse(item)
      }
    }, error = function(err) {
      if (!grepl("missing, with no default", conditionMessage(err), fixed = TRUE)) {
        stop(err)
      }
      invisible(NULL)
    })
  }

  for (top in as.list(exprs)) recurse(top)
  list(test_that = n_test_that, snapshot = n_snapshot, expect = n_expect)
}

required_snapshots <- function(n_blocks) {
  if (n_blocks <= 0L) return(0L)
  if (n_blocks <= 3L) return(1L)
  if (n_blocks <= 8L) return(2L)
  as.integer(ceiling(0.30 * n_blocks))
}

audit_file <- function(path, root) {
  rel <- sub(paste0("^", gsub("([][^$.|?*+(){}\\\\])", "\\\\\\1", root), "/?"), "", path)
  parsed <- tryCatch(parse(path, keep.source = FALSE), error = function(e) e)
  if (inherits(parsed, "error")) {
    return(list(file = rel, status = "parse-error", message = conditionMessage(parsed)))
  }
  counts <- scan_exprs(parsed)
  req <- required_snapshots(counts$test_that)
  status <- if (counts$snapshot >= req) "compliant" else "below"
  list(
    file = rel, status = status,
    test_that = counts$test_that, snapshot = counts$snapshot,
    expect = counts$expect, required = req,
    shortfall = max(0L, req - counts$snapshot)
  )
}

# ── Run ──────────────────────────────────────────────────────────────────────

files <- unlist(lapply(.dirs, function(d) {
  list.files(d, pattern = "^test[-_].*\\.R$", full.names = TRUE)
}))
files <- sort(unique(files))

if (length(files) == 0L) {
  cat("audit_snapshot_ratio.R: INDETERMINATE -- no test-*.R files found under: ",
      paste(.dirs_rel, collapse = ", "), "\n", sep = "", file = stderr())
  quit(status = 3L)
}

results <- lapply(files, audit_file, root = .root)

parse_errors <- Filter(function(r) identical(r$status, "parse-error"), results)
compliant    <- Filter(function(r) identical(r$status, "compliant"), results)
below        <- Filter(function(r) identical(r$status, "below"), results)

snapshots_short <- sum(vapply(below, function(r) r$shortfall, integer(1)))

lines <- c(
  "| File | test_that blocks | snapshot calls | total expect_* calls | required | status |",
  "|------|------------------|-----------------|-----------------------|----------|--------|"
)
for (r in results) {
  if (identical(r$status, "parse-error")) {
    lines <- c(lines, sprintf("| %s | -- | -- | -- | -- | PARSE ERROR: %s |", r$file, r$message))
  } else {
    lines <- c(lines, sprintf(
      "| %s | %d | %d | %d | %d | %s |",
      r$file, r$test_that, r$snapshot, r$expect, r$required, r$status
    ))
  }
}

summary_line <- sprintf(
  "files=%d compliant=%d below=%d snapshots_short=%d",
  length(files), length(compliant), length(below), snapshots_short
)

output <- character(0)
if (!.quiet) {
  output <- c(
    "# Snapshot Ratio Audit",
    "",
    sprintf("Generated by `scripts/audit_snapshot_ratio.R` on %s.", Sys.Date()),
    "",
    lines,
    ""
  )
}
if (length(parse_errors) > 0L) {
  output <- c(output, sprintf(
    "INDETERMINATE: %d file(s) could not be parsed: %s",
    length(parse_errors),
    paste(vapply(parse_errors, `[[`, character(1), "file"), collapse = ", ")
  ), "")
}
output <- c(output, summary_line)

cat(paste(output, collapse = "\n"), "\n", sep = "")

if (!is.null(.out_file)) {
  writeLines(c(
    "# Snapshot Ratio Audit",
    "",
    sprintf("Generated by `scripts/audit_snapshot_ratio.R` on %s.", Sys.Date()),
    "",
    lines,
    "",
    if (length(parse_errors) > 0L) c(sprintf(
      "INDETERMINATE: %d file(s) could not be parsed: %s",
      length(parse_errors),
      paste(vapply(parse_errors, `[[`, character(1), "file"), collapse = ", ")
    ), "") else character(0),
    summary_line
  ), .out_file)
}

if (length(parse_errors) > 0L) {
  quit(status = 3L)
}

# ── Ratchet: baseline read / check / write ──────────────────────────────────

.resolve_path <- function(p) if (isTRUE(grepl("^(/|~)", p))) path.expand(p) else file.path(.root, p)

# Reads a baseline TSV. Returns list(rows = <named integer vector>) or
# list(error = <message>): a missing/unreadable file, a row that is not
# `<file><TAB><positive integer>` and a repeated file are all errors, because
# a baseline that cannot be read exactly cannot certify anything.
read_baseline <- function(arg) {
  path <- .resolve_path(arg)
  if (!file.exists(path) || dir.exists(path)) {
    return(list(error = sprintf("baseline file not found: %s", arg)))
  }
  txt <- tryCatch(readLines(path, warn = FALSE), error = function(e) e)
  if (inherits(txt, "error")) {
    return(list(error = sprintf("baseline file unreadable: %s", arg)))
  }
  txt <- sub("\r$", "", txt)
  txt <- txt[!grepl("^[[:space:]]*(#|$)", txt)]
  files <- character(0)
  vals <- integer(0)
  for (ln in txt) {
    f <- strsplit(ln, "\t", fixed = TRUE)[[1]]
    if (length(f) != 2L || !nzchar(f[[1]]) ||
        !grepl("^[1-9][0-9]{0,8}$", f[[2]])) {
      return(list(error = sprintf(
        "bad baseline row (want <file><TAB><positive integer>): %s", ln
      )))
    }
    if (f[[1]] %in% files) {
      return(list(error = sprintf("duplicate baseline row for %s", f[[1]])))
    }
    files <- c(files, f[[1]])
    vals <- c(vals, as.integer(f[[2]]))
  }
  list(rows = stats::setNames(vals, files))
}

.current_gap <- stats::setNames(
  vapply(below, function(r) r$shortfall, integer(1)),
  vapply(below, function(r) r$file, character(1))
)

.regen_cmd <- function(arg) {
  sprintf("Rscript scripts/audit_snapshot_ratio.R --write-baseline=%s", arg)
}

.policy_note <- c(
  "Closing a gap means adding snapshots a reviewer can read and judge (#578):",
  "  - error messages: expect_snapshot(error = TRUE, fn(bad_input))",
  "  - function signatures: expect_snapshot(args(fn))",
  "  - column names or shapes of a result: expect_snapshot(names(result))",
  "Read each new _snaps entry, confirm it is correct, and quote it in the PR body.",
  "Do not bulk-generate snapshots to turn this check green."
)

.header <- function(arg) c(
  "# Snapshot-ratio ratchet baseline (#578). One home for the allowed gap.",
  "# <file><TAB><snapshot calls the file is short of its ratio>; a file not listed is allowed 0.",
  "# Must equal the current scan exactly. Lower it after adding snapshots with:",
  paste0("#   ", .regen_cmd(arg)),
  "# Raising or adding a row needs --allow-increase and is a review decision."
)

if (!is.null(.write_baseline_arg)) {
  out_path <- .resolve_path(.write_baseline_arg)
  existing <- NULL
  if (file.exists(out_path)) {
    existing <- read_baseline(.write_baseline_arg)
    if (!is.null(existing$error)) {
      cat("INDETERMINATE: existing baseline cannot be read, nothing written: ",
          existing$error, "\n", sep = "")
      quit(status = 3L)
    }
  }
  if (!.allow_increase) {
    if (is.null(existing)) {
      cat("REFUSED: ", .write_baseline_arg, " does not exist; creating it needs --allow-increase ",
          "(a review decision). Nothing written.\n", sep = "")
      quit(status = 1L)
    }
    old <- function(f) if (f %in% names(existing$rows)) existing$rows[[f]] else 0L
    raised <- names(.current_gap)[vapply(names(.current_gap), function(f) {
      .current_gap[[f]] > old(f)
    }, logical(1))]
    if (length(raised) > 0L) {
      cat("REFUSED: --write-baseline would raise or add rows (lower-only without --allow-increase). Nothing written.\n")
      for (f in sort(raised, method = "radix")) {
        cat(sprintf("  %s: shortfall %d, baseline allows %d\n", f, .current_gap[[f]], old(f)))
      }
      quit(status = 1L)
    }
  }
  ord <- sort(names(.current_gap), method = "radix")
  rows <- if (length(ord) > 0L) paste(ord, unname(.current_gap[ord]), sep = "\t") else character(0)
  writeLines(c(.header(.write_baseline_arg), rows), out_path)
  cat(sprintf("WROTE baseline %s: %d row(s), shortfall total %d\n",
              .write_baseline_arg, length(ord), sum(.current_gap)))
  quit(status = 0L)
}

if (!is.null(.baseline_arg)) {
  bl <- read_baseline(.baseline_arg)
  if (!is.null(bl$error)) {
    cat("INDETERMINATE: ", bl$error, "\n", sep = "")
    quit(status = 3L)
  }
  if (length(bl$rows) == 0L && length(.current_gap) > 0L) {
    cat("INDETERMINATE: baseline ", .baseline_arg, " has no rows but ",
        length(.current_gap), " file(s) are below ratio; an empty list must not certify.\n", sep = "")
    quit(status = 3L)
  }
  base_rows <- bl$rows
  allowed <- function(f) if (f %in% names(base_rows)) base_rows[[f]] else 0L
  now <- function(f) if (f %in% names(.current_gap)) .current_gap[[f]] else 0L

  above <- sort(names(.current_gap)[vapply(names(.current_gap), function(f) {
    .current_gap[[f]] > allowed(f)
  }, logical(1))], method = "radix")
  exists_on_disk <- vapply(names(base_rows), function(f) file.exists(.resolve_path(f)), logical(1))
  stale <- sort(names(base_rows)[!exists_on_disk], method = "radix")
  kept <- names(base_rows)[exists_on_disk]
  lower <- sort(kept[vapply(kept, function(f) now(f) < base_rows[[f]], logical(1))], method = "radix")

  if (length(above) + length(stale) + length(lower) == 0L) {
    cat(sprintf("PASS: snapshot ratio ratchet: baseline %s matches the scan (%d file(s) below ratio, shortfall total %d)\n",
                .baseline_arg, length(.current_gap), sum(.current_gap)))
    quit(status = 0L)
  }

  cat(sprintf("FAIL: snapshot ratio ratchet (baseline %s)\n", .baseline_arg))
  if (length(above) > 0L) {
    cat("ABOVE BASELINE (the snapshot gap grew):\n")
    for (f in above) {
      cat(sprintf("  %s: shortfall %d, baseline allows %d\n", f, .current_gap[[f]], allowed(f)))
    }
    cat(.policy_note, sep = "\n")
  }
  if (length(lower) > 0L) {
    cat("BASELINE OUT OF DATE (the gap shrank; lower the row):\n")
    for (f in lower) {
      cat(sprintf("  %s: baseline row %d, now %d\n", f, base_rows[[f]], now(f)))
    }
  }
  if (length(stale) > 0L) {
    cat("STALE ROW (file does not exist under the root):\n")
    for (f in stale) cat(sprintf("  %s: baseline row %d\n", f, base_rows[[f]]))
    cat("If a file was renamed, edit that row's path by hand, keeping its shortfall.\n")
  }
  if (length(lower) + length(stale) > 0L) {
    cat("Regenerate (lower-only) and commit the TSV:\n")
    cat("  ", .regen_cmd(.baseline_arg), "\n", sep = "")
  }
  quit(status = 1L)
}

if (length(below) > 0L) {
  quit(status = 1L)
} else {
  quit(status = 0L)
}
