# Run one research-harness study (#1270). See studies/README.md.
#
#   nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml --dry-run
#   nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml
#
# Exit codes: 0 done; 1 the study failed a check (the preflight, or an interval that could
# not be computed, or a rerun that differs from the logged results); 2 usage; 3 could not
# read the data, the commit hash or the git tree.
#
# Nothing is logged unless the preflight is clean: every way the run could abort on the data
# is looked for first (R/harness_engine.R, hx_preflight()), because the log is append-only
# and a study logged but never run cannot be corrected. --dry-run prints the preflight and
# writes nothing; it exits 1 when the preflight fails, so it can stand in for a check.
# A real run needs a clean git tree (the code version is the commit) and the committed log.
# The dry run prints counts only, nothing about performance.
# Test options: --log-dir DIR logs to a temporary folder instead of the committed log;
# --source-dir DIR reads fixture tables (perp_daily.parquet, ...) from DIR instead of the
# network, and is only allowed together with --log-dir.

pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
for (f in c("glossary", "plan_partitions", "plan_inference_params", "hl_cob_inputs",
            "harness_markets", "harness_prices", "harness_study", "harness_engine",
            "harness_log_rows", "harness_report")) {
  source(here::here("R", paste0(f, ".R")))
}
source(here::here("scripts", "harness_log_write.R"))

say <- function(...) cat(..., "\n", sep = "")
die <- function(code, ...) { say("run_study: ", ...); quit(status = code, save = "no") }

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name) {
  k <- match(name, args)
  if (is.na(k)) return(NULL)
  if (k == length(args)) die(2L, name, " needs a value")
  args[[k + 1L]]
}
log_dir <- opt("--log-dir"); src_dir <- opt("--source-dir")
flags <- c("--dry-run")
drop <- c(which(args %in% c("--log-dir", "--source-dir")), which(args %in% c("--log-dir", "--source-dir")) + 1L)
pos <- args[!(seq_along(args) %in% drop) & !args %in% flags]
if (length(pos) != 1L || any(startsWith(pos, "--"))) {
  die(2L, "usage: run_study.R <studies/name.yaml> [--dry-run] [--log-dir DIR [--source-dir DIR]]")
}
dry <- "--dry-run" %in% args
if (!is.null(src_dir) && is.null(log_dir)) {
  die(2L, "--source-dir is only allowed together with --log-dir (never with the committed log)")
}

rule <- hx_read_rule()
study <- tryCatch(hx_read_study(pos, rule), error = function(e) die(2L, conditionMessage(e)))
trials <- hx_expand(study)
study_hash <- hx_study_hash(study, trials)

source_fn <- if (is.null(src_dir)) hx_source_hf else function(table, version, cut) {
  d <- arrow::read_parquet(file.path(src_dir, paste0(table, ".parquet")))
  if (table != "perp_markets") d <- d[d$date <= cut, , drop = FALSE]
  tibble::as_tibble(d)
}
tables <- tryCatch(hx_read_tables(study$version, source_fn),
                   error = function(e) die(3L, "could not read the data: ", conditionMessage(e)))
panel <- tryCatch(hx_build_panel(tables, study, rule),
                  error = function(e) die(1L, "could not build the panel: ", conditionMessage(e)))

say("study ", study$name, "  hash ", substr(study_hash, 1, 12), "  trials ", nrow(trials))
say("window ", format(study$from), " to ", format(study$to), "  dataset ", substr(study$version, 1, 12))
say("trial ids (first 3 of ", nrow(trials), "): ", paste(substr(trials$trial_id[1:3], 1, 10), collapse = " "))
say("primary trial: ", substr(hx_primary_id(study, trials), 1, 10))
say("eligible markets at each month start (need ", panel$n_slots, "):")
for (m in names(panel$n_eligible)) say("  ", m, "  ", panel$n_eligible[[m]])
say("markets ever eligible: ", paste(panel$coins, collapse = " "))
comp <- panel$completeness
say("data completeness over the window:")
for (i in seq_len(nrow(comp))) {
  say(sprintf("  %-8s bars %d  first %s  last %s  gaps %d  no-funding days %d  partial-funding days %d",
              comp$coin[i], comp$n_bars[i], comp$first[i], comp$last[i], comp$n_gaps[i],
              comp$n_missing_funding[i], comp$n_partial_funding[i]))
}
say("months each market is eligible: ",
    paste(colnames(panel$eligible), colSums(panel$eligible), sep = "=", collapse = " "))

# Preflight: nothing is logged unless the run can finish (see the header).
pf <- hx_preflight(study, trials, panel)
code_version <- tryCatch(hx_code_version(), error = function(e) die(3L, conditionMessage(e)))
log_problems <- hx_check_logging(study, trials, log_dir, code_version)
for (l in hx_preflight_lines(pf)) say(l)
say("  logging checks (rows can be built, admission accepted, no unrelated sealed admission): ",
    if (length(log_problems) == 0L) "ok" else paste(log_problems, collapse = " | "))
pf_ok <- pf$ok && length(log_problems) == 0L
if (!pf_ok) die(1L, "the preflight failed; nothing logged", if (dry) " (dry run)" else "")
if (dry) die(0L, "dry run, nothing written")

if (is.null(log_dir)) {
  tree <- tryCatch(hx_tree_status(), error = function(e) die(3L, conditionMessage(e)))
  if (!tree$clean) die(1L, "the git tree is not clean; commit first (the code version is the commit)")
}
logged <- hx_log_study(study, trials, log_dir, code_version)
say(if (logged$logged) "logged the study before the run" else "study already logged; comparing only")
run <- hx_run_study(study, trials, panel, log_dir)
report <- hx_report(study, trials, run, panel, code_version = code_version)
out_dir <- if (is.null(log_dir)) here::here("studies", "results", study$name) else file.path(log_dir, "results")

# A rerun is compared with the logged results BEFORE the report is written: when anything
# differs (or is missing, or is NA against a number) the existing report is left alone.
prior <- hx_compare_logged(study_hash, report$log_metrics, log_dir)
if (prior$n_logged > 0L) {
  say("results already logged: ", prior$n_match, " match, ", prior$n_differ, " differ, ",
      prior$n_missing, " missing, ", prior$n_extra, " extra")
  if (!prior$ok) {
    die(1L, "a rerun differs from the logged results; the existing report in ", out_dir,
        " was left alone")
  }
}
hx_write_report(report, study, out_dir)
res <- hx_log_results(study, trials, report, log_dir)
if (is.na(report$decision$status)) die(1L, "no status: ", report$decision$reason)
say("status: ", report$decision$status)
die(0L, "done; report in ", out_dir)
