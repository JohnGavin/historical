# Run one research-harness study (#1270). See studies/README.md.
#
#   nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml --dry-run
#   nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml
#
# Exit codes: 0 done; 1 the study failed a check (or its interval could not be computed);
# 2 usage; 3 could not read the data.
#
# A real run needs a clean git tree (the code version is the commit) and the committed
# log. --dry-run writes nothing and prints the trial list, the markets eligible at each
# month start and data completeness; it prints nothing about returns.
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

study <- tryCatch(hx_read_study(pos), error = function(e) die(2L, conditionMessage(e)))
trials <- hx_expand(study)
study_hash <- hx_study_hash(study, trials)
rule <- hx_read_rule()

source_fn <- if (is.null(src_dir)) hx_source_hf else function(table, version, cut) {
  d <- arrow::read_parquet(file.path(src_dir, paste0(table, ".parquet")))
  if (table != "perp_markets") d <- d[d$date <= cut, , drop = FALSE]
  tibble::as_tibble(d)
}
tables <- tryCatch(hx_read_tables(study$version, source_fn),
                   error = function(e) die(3L, "could not read the data: ", conditionMessage(e)))
panel <- hx_build_panel(tables, study, rule)

say("study ", study$name, "  hash ", substr(study_hash, 1, 12), "  trials ", nrow(trials))
say("window ", format(study$from), " to ", format(study$to), "  dataset ", substr(study$version, 1, 12))
say("trial ids (first 3 of ", nrow(trials), "): ", paste(substr(trials$trial_id[1:3], 1, 10), collapse = " "))
say("primary trial: ", substr(hx_primary_id(study, trials), 1, 10))
say("eligible markets at each month start (need ", rule$crypto_top_n, "):")
for (m in names(panel$n_eligible)) say("  ", m, "  ", panel$n_eligible[[m]])
say("markets ever eligible: ", paste(panel$coins, collapse = " "))
comp <- hx_data_completeness(tables, panel$coins, study$from, study$to)
say("data completeness over the window:")
for (i in seq_len(nrow(comp))) {
  say(sprintf("  %-8s bars %d  first %s  last %s  gaps %d  no-funding days %d  partial-funding days %d",
              comp$coin[i], comp$n_bars[i], comp$first[i], comp$last[i], comp$n_gaps[i],
              comp$n_missing_funding[i], comp$n_partial_funding[i]))
}
# Days on which a market is eligible (its month start picked it) but has no funding row: a
# real run aborts if such a market is ever held on such a day (the plan's rule).
win <- panel$dates >= study$from & panel$dates <= study$to
mon <- format(panel$dates[win], "%Y-%m-01")
el_day <- panel$eligible[mon, , drop = FALSE]
no_fund <- is.na(panel$funding[win, , drop = FALSE])
bad <- colSums(el_day & no_fund)
say("eligible days with no funding row, by market (0 omitted): ",
    if (any(bad > 0)) paste(names(bad)[bad > 0], bad[bad > 0], sep = "=", collapse = " ") else "none")
say("months each market is eligible: ",
    paste(colnames(panel$eligible), colSums(panel$eligible), sep = "=", collapse = " "))
if (dry) die(0L, "dry run, nothing written")

if (any(panel$n_eligible < rule$crypto_top_n)) {
  die(1L, "some month start has fewer than ", rule$crypto_top_n, " eligible markets; not logging")
}
if (is.null(log_dir)) {
  dirty <- system2("git", c("-C", here::here(), "status", "--porcelain"), stdout = TRUE)
  if (length(dirty) > 0L) die(1L, "the git tree is not clean; commit first (the code version is the commit)")
}
logged <- hx_log_study(study, trials, log_dir)
say(if (logged$logged) "logged the study before the run" else "study already logged; comparing only")
run <- hx_run_study(study, trials, panel, log_dir)
report <- hx_report(study, trials, run, panel)
out_dir <- if (is.null(log_dir)) here::here("studies", "results", study$name) else file.path(log_dir, "results")
hx_write_report(report, study, out_dir)
res <- hx_log_results(study, trials, report, log_dir)
if (!res$wrote) {
  say("results already logged: ", res$comparison$n_match, " match, ", res$comparison$n_differ, " differ")
  if (res$comparison$n_differ > 0L) die(1L, "a rerun differs from the logged results")
}
if (is.na(report$decision$status)) die(1L, "no status: ", report$decision$reason)
say("status: ", report$decision$status)
die(0L, "done; report in ", out_dir)
