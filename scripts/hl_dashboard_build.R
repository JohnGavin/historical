#!/usr/bin/env Rscript
# Build and check the data of the Hyperliquid stablecoin page (Refs #1099).
#   make --in=DIR --out=DIR --store=DIR [--source-revision=SHA]
#       Builds R/hl_dashboard/_targets.R into a throw-away store and writes the JSON files and
#       manifest.json to --out. tar_make() is not trusted to say it worked: the stored error of
#       every target is read afterwards, and the output folder is validated again.
#       --store must be outside the repository tree (a store in it could be committed or raced) and
#       must be new or empty: a store that already holds a build would skip every target whose inputs it
#       thinks unchanged, so a different --in would be ignored without a word (exit 2).
#       --in, --out and --store are made absolute against the caller's folder before anything else;
#       targets runs from the repository root, where a relative path would mean another folder.
#   check-facts --page=FILE.html --facts=FILE.json
#       Every data-fact key of the rendered page must be a key of facts.json with a value.
#       Keys of facts.json the page never uses are printed as "stale", not failed.
#   check-literals --page=FILE.qmd [--js=FILE.js]
#       No hand-typed number in the page's prose or script (the escape is data-fixed="<reason>").
# Exit status: 0 PASS | 1 FAIL | 2 usage | 3 INDETERMINATE (nothing could be decided).

suppressPackageStartupMessages(library(cli))

.hdb_root <- function() {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L) dirname(dirname(normalizePath(sub("^--file=", "", from_file[1])))) else here::here()
}

.hdb_args <- function(args) {
  kv <- regmatches(args, regexec("^--([a-z-]+)=(.*)$", args))
  ok <- lengths(kv) == 3L
  if (!all(ok)) return(NULL)
  stats::setNames(lapply(kv, `[[`, 3L), vapply(kv, `[[`, "", 2L))
}

.hdb_source <- function(root) {
  for (f in c("R/hl_quality.R", "R/hl_quality_report.R", "R/hl_quality_results.R", "R/hl_dashboard.R",
              "R/hl_dashboard_checks.R")) source(file.path(root, f))
}

# An absolute, normalised path against the caller's folder. normalizePath() alone returns a path that
# does not exist yet (an --out or --store still to be made) unchanged, i.e. still relative.
.hdb_abs <- function(path) {
  p <- path.expand(path)
  if (!grepl("^(/|[A-Za-z]:[/\\\\])", p)) p <- file.path(getwd(), p)
  normalizePath(p, mustWork = FALSE)
}

.hdb_inside <- function(path, root) {
  p <- .hdb_abs(path)
  r <- normalizePath(root, mustWork = TRUE)
  identical(p, r) || startsWith(p, paste0(r, .Platform$file.sep))
}

hdb_make <- function(a, root) {
  need <- c("in", "out", "store")
  if (!all(need %in% names(a))) { message("usage: make --in=DIR --out=DIR --store=DIR"); return(2L) }
  a$`in` <- .hdb_abs(a$`in`)
  a$out <- .hdb_abs(a$out)
  a$store <- .hdb_abs(a$store)
  if (!dir.exists(a$`in`)) { message("usage: --in is not a folder: ", a$`in`); return(2L) }
  if (.hdb_inside(a$store, root)) {
    message("usage: --store must be outside the repository tree (", root, ")")
    return(2L)
  }
  if (dir.exists(a$store) && length(list.files(a$store, all.files = TRUE, no.. = TRUE)) > 0L) {
    message("usage: --store must be new or empty: ", a$store, " already holds files, and a build reusing it would ignore a changed --in")
    return(2L)
  }
  script <- file.path(root, "R", "hl_dashboard", "_targets.R")
  Sys.setenv(HL_DASH_IN = a$`in`, HL_DASH_OUT = a$out,
             HL_DASH_SOURCE_REVISION = a$`source-revision` %||% "unknown")
  dir.create(a$store, recursive = TRUE, showWarnings = FALSE)
  run <- tryCatch(withr::with_dir(root, targets::tar_make(script = script, store = a$store, reporter = "balanced")),
                  error = function(e) e)
  if (inherits(run, "error")) message("tar_make stopped: ", cli::ansi_strip(conditionMessage(run)))
  meta <- tryCatch(targets::tar_meta(fields = "error", store = a$store), error = function(e) NULL)
  gate <- hl_dash_meta_gate(meta)
  if (gate$status != 0L) {
    message(if (gate$status == 3L) "INDETERMINATE: " else "FAIL: ", gate$why)
    return(gate$status)
  }
  res <- tryCatch(hl_dash_validate(a$out), error = function(e) e)
  if (inherits(res, "error")) { message("FAIL: ", cli::ansi_strip(conditionMessage(res))); return(1L) }
  f <- list.files(a$out, full.names = TRUE)
  message(sprintf("PASS: %d file(s) in %s; largest %s bytes", length(f), a$out, format(max(file.size(f)), big.mark = ",")))
  0L
}

hdb_check_facts <- function(a) {
  if (!all(c("page", "facts") %in% names(a))) { message("usage: check-facts --page=FILE.html --facts=FILE.json"); return(2L) }
  if (!file.exists(a$page) || !file.exists(a$facts)) { message("INDETERMINATE: the page or the facts file is missing"); return(3L) }
  facts <- tryCatch(jsonlite::fromJSON(a$facts, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(facts)) { message("INDETERMINATE: ", a$facts, " is not readable JSON"); return(3L) }
  r <- hl_dash_check_facts(readLines(a$page, warn = FALSE), facts)
  if (length(r$unused) > 0L) message("stale (in facts.json, not on the page): ", paste(r$unused, collapse = ", "))
  if (r$status == 0L) message("PASS: every data-fact key of the page has a value in facts.json") else message(if (r$status == 3L) "INDETERMINATE: " else "FAIL: ", r$why)
  r$status
}

hdb_check_literals <- function(a) {
  if (!"page" %in% names(a)) { message("usage: check-literals --page=FILE.qmd [--js=FILE.js]"); return(2L) }
  files <- c(a$page, a$js)
  if (!all(file.exists(files))) { message("INDETERMINATE: a file is missing: ", paste(files[!file.exists(files)], collapse = ", ")); return(3L) }
  tag <- function(f, js) {
    x <- hl_dash_find_literals(readLines(f, warn = FALSE), js = js)
    if (nrow(x) == 0L) return(NULL)
    cbind(file = f, x)
  }
  found <- rbind(tag(a$page, FALSE), if (!is.null(a$js)) tag(a$js, TRUE))
  if (is.null(found) || nrow(found) == 0L) { message("PASS: no hand-typed number in the page text or script"); return(0L) }
  for (i in seq_len(nrow(found))) message(sprintf("FAIL: %s:%d hand-typed number %s in: %s", found$file[i], found$line[i], found$literal[i], trimws(found$text[i])))
  1L
}

.hdb_main <- function(args = commandArgs(trailingOnly = TRUE)) {
  root <- .hdb_root()
  if (length(args) == 0L || !args[[1L]] %in% c("make", "check-facts", "check-literals")) {
    message("usage: hl_dashboard_build.R make|check-facts|check-literals [--name=value ...]")
    return(2L)
  }
  a <- .hdb_args(args[-1L])
  if (is.null(a)) { message("usage: every option is --name=value"); return(2L) }
  .hdb_source(root)
  switch(args[[1L]], make = hdb_make(a, root), `check-facts` = hdb_check_facts(a), `check-literals` = hdb_check_literals(a))
}

if (sys.nframe() == 0L) quit(save = "no", status = .hdb_main())
