# the main aborts of the log and the report read well

    Code
      hx_run_study(s$st, s$tr, s$panel, withr::local_tempdir())
    Condition
      Error in `hx_assert_logged()`:
      x The research log holds 0 hypothesis rows for this study; it must hold exactly 1.
      i Log the study first (scripts/run_study.R); a result for an unlogged trial is not allowed.

---

    Code
      hx_partition_label(as.Date("2026-06-01"))
    Condition
      Error in `hx_partition_label()`:
      x 1 date fall in the sealed Validation partition.
      i The harness never reads or reports them.

---

    Code
      hx_impl_rows(s$st, s$tr, "u", "main")
    Condition
      Error in `.hx_check_code_version()`:
      x `code_version` must be a 40-character lowercase commit hash.

---

    Code
      hx_run_study(st2, hx_expand(st2), s$panel, d)
    Condition
      Error in `hx_assert_logged()`:
      x The research log holds 0 hypothesis rows for this study; it must hold exactly 1.
      i Log the study first (scripts/run_study.R); a result for an unlogged trial is not allowed.

