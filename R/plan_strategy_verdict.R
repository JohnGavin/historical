# Plan: strategy verdict (Keep / Watch / Failed) -- one home for strategy status.
#
# strategy_register_file  data/strategy_register.csv (human-judgement fields only)
# strategy_register       the parsed register
# strategy_verdict        verdict + reason per strategy, derived from the
#                         leaderboard and falsification targets
# qa_strategy_register    S51 gate: every strategy has a register row, no row
#                         names an unknown strategy, every Failed strategy has a
#                         reason, and (#587) every post-gate research-log group
#                         and non-legacy register row has a v2-sealed admission
#                         (PASS / FAIL / INDETERMINATE, never collapsed)
#
# Logic lives in R/strategy_verdict.R (sourced by docs/_targets.R).

plan_strategy_verdict <- function() {
  list(
    targets::tar_target(
      strategy_register_file,
      here::here("data", "strategy_register.csv"),
      format = "file"
    ),
    targets::tar_target(
      strategy_register,
      read_strategy_register(strategy_register_file)
    ),
    targets::tar_target(
      strategy_verdict,
      compute_strategy_verdict(leaderboard, strategy_names, fals_summary,
                               strategy_register)
    ),
    # The research log is read inside the body (targets does not track it), so
    # the cue stays "always". `runs = NULL`: nothing can leave "untested" until
    # a falsification-run writer exists (#587 C1), and a status that did would
    # be INDETERMINATE here, never a pass. `runs` MUST be wired from `bt.run` in
    # the SAME PR that adds the first falsification-run writer: until then a
    # legitimate non-`untested` admission row would make S51 INDETERMINATE.
    targets::tar_target(qa_strategy_register, {
      verdict_tbl <- check_strategy_register(dplyr::bind_rows(
        build_strategy_register_table(strategy_verdict, strategy_register),
        build_admission_gate_table(strategy_register,
                                   hd_rlog_query("hypotheses"))
      ))
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_strategy_register: S51 passed -- register strategies: ",
        s[["strategies_pass"]], " pass / ", s[["strategies_fail"]], " fail; ",
        "admission groups: ", s[["admission_pass"]], " pass / ",
        s[["admission_fail"]], " fail; ", s[["indeterminate"]], " indeterminate"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always"))
  )
}
