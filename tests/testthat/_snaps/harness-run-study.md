# the main aborts of the runner read well

    Code
      cat(grep("run_study:", r$out, value = TRUE), sep = "\n")
    Output
      run_study: --source-dir is only allowed together with --log-dir (never with the committed log)

---

    Code
      cat(grep("run_study:", r2$out, value = TRUE), sep = "\n")
    Output
      run_study: ✖ delay must be whole numbers of at least 1.

---

    Code
      cat(grep("run_study:", r3$out, value = TRUE), sep = "\n")
    Output
      run_study: usage: run_study.R <studies/name.yaml> [--dry-run] [--log-dir DIR [--source-dir DIR]]

