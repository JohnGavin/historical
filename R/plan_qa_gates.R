# QA gate targets — look-ahead bias prevention
#
# Mandatory follow-up from PR #181 (2026-05-16) per look-ahead-bias-prevention rule.
# Every tar_make() runs these checks. Any match aborts the pipeline with a file:line
# report so the developer knows exactly where to fix.
#
# Opt-out: append `# look-ahead-safe` to any line that intentionally uses one of
# the forbidden patterns (e.g. lead(ym) to build a join key that is NOT itself
# a return or price series). Document why the pattern is safe in that comment.

# ---- helpers ----

#' Escape literal curly braces before splicing arbitrary data into a cli
#' message (S40/S41/S42, #910/#917)
#'
#' \code{cli::cli_inform()}/\code{cli_warn()}/\code{cli_abort()} treat every
#' character element handed to them as a glue-style format string and
#' re-parse any \code{\{...\}} inside it as R code to evaluate. A gate that
#' builds its bullet text with \code{sprintf()}/\code{paste0()} from
#' data-derived content (an evidence citation, a free-text detail column, a
#' strategy label) is therefore only safe as long as that content never
#' contains a literal brace -- and #910/#917's own evidence text
#' (\verb{cmr_portfolio_\{1m,3m,6m\}}) shows it can. \code{devtools::test()}
#' fixtures with no braces cannot catch this: \code{parse("{}" expression:
#' `1m,3m,6m`)} only fires against real evidence text, never a
#' hand-written fixture that happens not to contain one.
#'
#' Doubling \code{\{}/\code{\}} is glue's own documented escape convention
#' (a doubled brace renders as one literal brace and is never re-parsed), so
#' this is applied to the FINAL, already-assembled message string -- not to
#' the individual data fields before assembly -- immediately before handing
#' it to any \code{cli_*()} call. Fixed template text (e.g. \code{"  %s -- "})
#' never itself contains a brace, so escaping the whole string cannot corrupt
#' the intended layout.
#'
#' @param x Character vector of already-assembled message text.
#' @return Character vector, same length, with every \code{{}/}} doubled.
#' @noRd
.qa_cli_escape <- function(x) {
  x <- gsub("{", "{{", x, fixed = TRUE)
  gsub("}", "}}", x, fixed = TRUE)
}

#' Build escaped cli_abort() bullet lines for qa_look_ahead_bias (S1-S4)
#'
#' Extracted from the \code{qa_look_ahead_bias} target body (which is a
#' \code{tar_target()} command, not a callable function) so the
#' message-building step is directly unit-testable without running
#' \code{tar_make()}. \code{code} here is a raw \strong{source line} from the
#' scanned R files (S1-S4 are lexical scans -- see \code{check_no_lead_ym()}
#' et al.) and is therefore near-certain to contain a literal \code{{}/}} at
#' some point (any R code with a block, a function call inside braces, glue
#' syntax, etc.) -- exactly the roborev #10641 defect class already fixed
#' for S40/S41/S42 by \code{.qa_cli_escape()} (see that function's roxygen).
#'
#' @param all_hits Tibble with columns check, file, line, code -- the
#'   `bind_rows()` of check_no_lead_ym()/check_no_unleaded_slider()/
#'   check_no_na_approx()/check_no_forward_cumulative(), each with a `check`
#'   label column added, as built by the qa_look_ahead_bias target.
#' @return Character vector, same length as `nrow(all_hits)`, with every
#'   literal `{`/`}` doubled (glue-safe).
#' @noRd
.qa_look_ahead_bias_msgs <- function(all_hits) {
  msgs <- purrr::pmap_chr(
    all_hits[, c("check", "file", "line", "code")],
    function(check, file, line, code) {
      sprintf("  %s -- %s:%d -- %s", check, basename(file), line, trimws(code))
    }
  )
  .qa_cli_escape(msgs)
}

#' Build escaped cli_abort() bullet lines for qa_no_published_validation_reads (S15)
#'
#' Same rationale as \code{.qa_look_ahead_bias_msgs()} above: \code{code} is a
#' raw source line from \code{check_no_published_validation_reads()}'s lexical
#' scan of published \code{.qmd}/\code{.R} files and must be escaped before
#' splicing into \code{cli_abort()}, or a flagged line containing a literal
#' brace crashes the gate with "Could not parse cli {} expression" instead of
#' reporting the violation (roborev #10641).
#'
#' @param hits Tibble with columns file, line, code, as returned by
#'   check_no_published_validation_reads().
#' @return Character vector, same length as `nrow(hits)`, with every literal
#'   `{`/`}` doubled (glue-safe).
#' @noRd
.qa_validation_reads_msgs <- function(hits) {
  msgs <- purrr::pmap_chr(
    hits[, c("file", "line", "code")],
    function(file, line, code) {
      sprintf("  %s:%d -- %s", basename(file), line, trimws(code))
    }
  )
  .qa_cli_escape(msgs)
}

#' Scan files for lead(ym) used for month-key construction (S1)
#'
#' @param files Character vector of absolute .R file paths to scan.
#' @return A tibble with columns file, line, code. Zero rows = no hits.
check_no_lead_ym <- function(files) {
  results <- purrr::map(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- grep("\\blead\\s*\\(\\s*ym\\b", lines)
    # Exclude comment lines (#' docstrings and # comments) — they describe
    # the forbidden pattern but don't execute it.
    m <- m[!grepl("^\\s*#", lines[m])]
    # Exclude lines that carry the explicit opt-out marker
    m <- m[!grepl("# look-ahead-safe", lines[m], fixed = TRUE)]
    if (length(m) == 0L) return(NULL)
    tibble::tibble(file = f, line = m, code = lines[m])
  })
  dplyr::bind_rows(results)
}

#' Scan files for slider forward-window without a lead-shifted input (S2)
#'
#' Pattern: slide_dbl(...) with .before = 0 on a variable that is NOT already
#' lead-shifted (i.e. the variable name does NOT end in _lead).
#'
#' Opt-out: append `# look-ahead-safe` to the slide_dbl() call line when the
#' input is genuinely forward-looking (e.g. a forecast series).
#'
#' @param files Character vector of absolute .R file paths to scan.
#' @return A tibble with columns file, line, code. Zero rows = no hits.
check_no_unleaded_slider <- function(files) {
  results <- purrr::map(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- grep("slide_dbl\\s*\\(", lines)
    bad <- m[vapply(m, function(i) {
      # Look ahead up to 5 lines for the .before argument
      block <- paste(lines[i:min(length(lines), i + 5L)], collapse = " ")
      has_before_zero <- grepl("\\.before\\s*=\\s*0\\b", block)
      input_is_lead   <- grepl("_lead\\b", block)
      has_opt_out     <- grepl("# look-ahead-safe", block, fixed = TRUE)
      has_before_zero && !input_is_lead && !has_opt_out
    }, logical(1L))]
    if (length(bad) == 0L) return(NULL)
    tibble::tibble(file = f, line = bad, code = lines[bad])
  })
  dplyr::bind_rows(results)
}

#' Scan files for zoo::na.approx (look-ahead via linear interpolation) (S3)
#'
#' zoo::na.approx uses tomorrow's value to fill today's NA — this is look-ahead
#' bias in any backtest feature. See na-propagation-rolling-stats rule.
#'
#' @param files Character vector of absolute .R file paths to scan.
#' @return A tibble with columns file, line, code. Zero rows = no hits.
check_no_na_approx <- function(files) {
  results <- purrr::map(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- grep("(zoo::)?na\\.approx\\s*\\(", lines)
    m <- m[!grepl("^\\s*#", lines[m])]                                     # skip comments
    m <- m[!grepl("# look-ahead-safe", lines[m], fixed = TRUE)]            # explicit opt-out
    if (length(m) == 0L) return(NULL)
    tibble::tibble(file = f, line = m, code = lines[m])
  })
  dplyr::bind_rows(results)
}

#' Scan files for cumulative products/sums of forward_* variables (S4)
#'
#' Accumulating forward returns at time T into a series indexed by T uses
#' information not available at T. Opt-out: append `# look-ahead-safe`.
#'
#' @param files Character vector of absolute .R file paths to scan.
#' @return A tibble with columns file, line, code. Zero rows = no hits.
check_no_forward_cumulative <- function(files) {
  results <- purrr::map(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- grep("(cumprod|cumsum)\\s*\\([^)]*\\bforward_", lines)
    m <- m[!grepl("^\\s*#", lines[m])]                                     # skip comments
    m <- m[!grepl("# look-ahead-safe", lines[m], fixed = TRUE)]
    if (length(m) == 0L) return(NULL)
    tibble::tibble(file = f, line = m, code = lines[m])
  })
  dplyr::bind_rows(results)
}

#' Scan rendered HTML for diagram click URLs that lack a line anchor (S5)
#'
#' Only inspects Mermaid `click` directive lines — lines that match
#' `click <NODE> "URL" _blank`. This avoids false positives from ordinary
#' source-code links and caption links that appear elsewhere in rendered HTML.
#'
#' Any hit means a node in diagram_node_links.R has a missing or NA line.
#'
#' @param html_dir Character. Directory to scan for *.html files.
#' @param repo Character. GitHub owner/repo slug (used to scope the pattern).
#' @return A tibble with columns file, line, url. Zero rows = no hits.
check_no_bare_diagram_urls <- function(html_dir,
                                        repo = "JohnGavin/historical") {
  html_files <- list.files(html_dir, pattern = "\\.html$",
                            full.names = TRUE, recursive = TRUE)
  # Pattern: a Mermaid click directive whose URL lacks a #L<n> anchor.
  # Must start with (optional whitespace +) "click " so we only match
  # diagram nodes, not prose links or caption anchors.
  pat <- sprintf(
    "^\\s*click\\s+\\S+\\s+\"(https://github\\.com/%s/blob/[^\"]+\\.R)\"",
    gsub("/", "\\\\/", repo)
  )
  results <- purrr::map(html_files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m     <- grep(pat, lines, perl = TRUE)
    if (length(m) == 0L) return(NULL)
    # Extract just the URL from the first capture group
    urls <- regmatches(lines[m],
                       regexpr(
                         sprintf(
                           "https://github\\.com/%s/blob/[^\"]+\\.R",
                           gsub("/", "\\\\/", repo)
                         ),
                         lines[m], perl = TRUE
                       ))
    # Keep only URLs that lack the #L<n> anchor
    no_anchor <- !grepl("#L[0-9]+$", urls, perl = TRUE)
    if (!any(no_anchor)) return(NULL)
    tibble::tibble(
      file = f,
      line = m[no_anchor],
      url  = urls[no_anchor]
    )
  })
  dplyr::bind_rows(results)
}

#' Verify that every #L<n> anchor is within the target file's line count (S6)
#'
#' Reads each R file referenced by a `#L<n>` URL and checks that `<n>` does
#' not exceed the file's actual line count.
#'
#' @param html_dir Character. Directory to scan for *.html files.
#' @param repo_root Character. Absolute path to the repository root.
#' @param repo Character. GitHub owner/repo slug (used to scope the pattern).
#' @return A tibble with columns file, line, url, anchor_line, max_line. Zero rows = no violations.
check_anchor_in_range <- function(html_dir,
                                   repo_root,
                                   repo = "JohnGavin/historical") {
  html_files <- list.files(html_dir, pattern = "\\.html$",
                            full.names = TRUE, recursive = TRUE)
  # Pattern: a github.com blob URL for a .R file with a #L<n> anchor
  pat <- sprintf(
    "https://github\\.com/%s/blob/[^\"' ]+\\.R#L([0-9]+)",
    gsub("/", "\\\\/", repo)
  )
  results <- purrr::map(html_files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m     <- grep(pat, lines, perl = TRUE)
    if (length(m) == 0L) return(NULL)
    url_matches <- regmatches(lines[m], gregexpr(pat, lines[m], perl = TRUE))
    purrr::map2_dfr(m, url_matches, function(ln, urls) {
      purrr::map_dfr(urls, function(url) {
        # Extract relative file path from URL (everything after /blob/<ref>/)
        rel_path   <- sub(sprintf("https://github\\.com/%s/blob/[^/]+/", repo), "", url)
        rel_path   <- sub("#L[0-9]+$", "", rel_path)
        anchor_n   <- as.integer(sub(".*#L", "", url))
        abs_path   <- file.path(repo_root, rel_path)
        if (!file.exists(abs_path)) {
          # Missing file is itself a violation — stale or renamed source link
          return(tibble::tibble(file = f, line = ln, url = url,
                                anchor_line = anchor_n, max_line = NA_integer_))
        }
        max_ln     <- length(readLines(abs_path, warn = FALSE))
        if (anchor_n > max_ln) {
          tibble::tibble(file = f, line = ln, url = url,
                         anchor_line = anchor_n, max_line = max_ln)
        } else NULL
      })
    })
  })
  dplyr::bind_rows(results)
}

#' Check that every strategy in strategy_names appears in the leaderboard (S7)
#'
#' Exported as a standalone helper so unit tests can exercise the logic without
#' running `tar_make()`.  The `qa_leaderboard_coverage` target calls this
#' function directly.
#'
#' Deliberately one-directional: every declared `strategy_names` row must
#' appear on the leaderboard, but the leaderboard MAY carry extra rows with
#' no `strategy_names` entry (e.g. benchmark rows) -- see
#' `packages/historicaldata/tests/testthat/test-leaderboard-coverage.R::
#' "returns TRUE when leaderboard has extra strategies"`, which documents
#' this as intentional. A stricter, bidirectional (reverse-setdiff) version
#' was tried while closing out #629 (OLMAR-1 was ranked on the leaderboard
#' with no `strategy_names` row) and reverted after it broke that documented
#' contract -- the missing-`olmar` bug itself is closed by #747's added row,
#' not by tightening this gate.
#'
#' Also asserts that the `ssr` and `top5pct_share` columns are PRESENT in the
#' leaderboard tibble (added in #400, PR 4/6). Whether they hold at least one
#' non-NA value is no longer checked HERE -- that assertion generalised into
#' QA gate S26 (`check_leaderboard_no_all_na_metric()` below, #668), which
#' checks every numeric leaderboard column, not just these two by name.
#'
#' @param strategy_names Tibble with at least `short_name` and `code_name`
#'   columns (the output of the `strategy_names` targets pipeline target).
#' @param leaderboard Tibble with at least a `strategy` column (the output of
#'   the `leaderboard` targets pipeline target).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_coverage <- function(strategy_names, leaderboard) {
  expected <- strategy_names$short_name
  observed <- unique(leaderboard$strategy)
  missing  <- setdiff(expected, observed)

  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard missing {length(missing)}/{length(expected)} strategy/strategies:",
      setNames(
        sprintf("  %s (code_name: %s)",
                missing,
                strategy_names$code_name[match(missing, strategy_names$short_name)]),
        rep("i", length(missing))
      ),
      "i" = "Add the corresponding add_meta() calls in R/plan_leaderboard.R."
    ))
  }

  # Assert SSR column present (#400). All-NA is checked by S26, not here.
  if (!"ssr" %in% names(leaderboard)) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing required column {.field ssr}.",
      "i" = "Add the SSR computation block to R/plan_leaderboard.R (#400)."
    ))
  }

  # Assert top5pct_share column present (#400). All-NA is checked by S26.
  if (!"top5pct_share" %in% names(leaderboard)) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing required column {.field top5pct_share}.",
      "i" = "Add the top5pct computation block to R/plan_leaderboard.R (#400)."
    ))
  }

  invisible(TRUE)
}


#' Assert every vignette has at least one inter-vignette link (S8)
#'
#' Scans all .qmd files in `vignettes_dir` (excluding index.qmd, which is the
#' homepage) for a `## Related vignettes` or `#### Related Vignettes` section.
#' Aborts with a message naming the missing files if any are found.
#'
#' @param vignettes_dir Character. Directory to scan for *.qmd files.
#' @return `TRUE` invisibly on success.
#' @noRd
check_vignette_cross_refs <- function(vignettes_dir = here::here("docs")) {
  qmd_files <- list.files(vignettes_dir, pattern = "\\.qmd$", full.names = TRUE)
  # Skip index.qmd — homepage navigation covers the entire site
  qmd_files <- qmd_files[basename(qmd_files) != "index.qmd"]
  missing <- character(0)
  for (f in qmd_files) {
    txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
    has_section <- grepl("## Related [Vv]ignettes", txt) ||
                   grepl("#### Related [Vv]ignettes", txt)
    if (!has_section) {
      missing <- c(missing, basename(f))
    }
  }
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = "Vignettes missing 'Related Vignettes' section ({length(missing)} file{?s}):",
      setNames(sprintf("  %s", missing), rep("i", length(missing))),
      "i" = "Add a '## Related vignettes' or '#### Related Vignettes' section to each."
    ))
  }
  invisible(TRUE)
}


#' Assert leaderboard cagr/vol/max_dd are within a plausible FRACTIONAL range (S9)
#'
#' Guards against the #637 defect class: a strategy's `.norm_*` helper in
#' R/plan_leaderboard.R forgetting to convert its source metrics target's
#' native PERCENT convention (x * 100) to the leaderboard's canonical
#' FRACTION convention. A strategy stored as percent shows up here as ~100x
#' its true value (e.g. cagr = 7.70 instead of 0.077), which these bounds
#' catch even though `sharpe` (scale-free) would look fine either way.
#'
#' Bounds are deliberately generous — they are a scale-error gate, not a
#' performance-plausibility gate:
#'   - `vol`: [0, 2] (0%-200% annualised volatility)
#'   - `max_dd`: [-1, 0] (a drawdown cannot exceed -100% of peak equity, and
#'     drawdown is never positive; mom_prepeak's bankruptcy floor is exactly
#'     -1.0, see packages/historicaldata/R/utils_mom_prepeak_metrics.R:73)
#'   - `cagr`: [-1, 3] (-100% to +300% annualised — wide enough for small-n
#'     sub-period rows and volatile overlay strategies, tight enough to catch
#'     a stray x100)
#'
#' @param leaderboard Tibble with at least `strategy`, `period`, `cagr`,
#'   `vol`, `max_dd` columns (the output of the `leaderboard` targets
#'   pipeline target).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_metric_ranges <- function(leaderboard) {
  required_cols <- c("strategy", "period", "cagr", "vol", "max_dd")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_metric_ranges() (S9) requires strategy, period, cagr, vol, max_dd."
    ))
  }

  bounds <- list(
    cagr   = c(-1, 3),
    vol    = c(0, 2),
    max_dd = c(-1, 0)
  )

  offenders <- purrr::map_dfr(names(bounds), function(col) {
    vals <- leaderboard[[col]]
    lo <- bounds[[col]][1]
    hi <- bounds[[col]][2]
    bad <- !is.na(vals) & (vals < lo | vals > hi)
    if (!any(bad)) return(NULL)
    tibble::tibble(
      strategy = leaderboard$strategy[bad],
      period   = leaderboard$period[bad],
      metric   = col,
      value    = vals[bad],
      lo       = lo,
      hi       = hi
    )
  })

  if (nrow(offenders) > 0L) {
    msgs <- purrr::pmap_chr(
      offenders[, c("strategy", "period", "metric", "value", "lo", "hi")],
      function(strategy, period, metric, value, lo, hi) {
        sprintf("  %s / %s -- %s = %s (expected [%s, %s])",
                strategy, period, metric,
                format(value, digits = 4), lo, hi)
      }
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard metric(s) out of plausible fractional range in ",
        "{nrow(offenders)} place(s) (likely a percent-vs-fraction unit bug, #637):"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = "Check the source metrics target's convention and convert in its .norm_* helper in R/plan_leaderboard.R."
    ))
  }

  invisible(TRUE)
}


#' Assert leaderboard period labels are canonical (S10)
#'
#' Guards against the #643 defect class: a strategy's source metrics target
#' uses a non-canonical `period` label (e.g. "Full" instead of "Full Period")
#' that silently drops the strategy from every `filter(period == "Full
#' Period")` consumer -- the docs/leaderboard.qmd headline ranking table
#' (filters on "Full Period" at two places) and the correlation/redundancy
#' join in R/plan_leaderboard.R (`ifelse(period == "Full Period", ...)`).
#'
#' Two assertions:
#'   1. Every distinct `strategy` has at least one row with
#'      `period == "Full Period"` -- the canonical full-sample label every
#'      leaderboard consumer filters on.
#'   2. Every value in `period` is a member of `PERIOD_LABELS_ALLOWED`
#'      (R/plan_partitions.R) -- the single source of truth for the allowed
#'      vocabulary. "OOS" is deliberately its own label, distinct from
#'      "Testing" -- see the `PERIOD_LABELS_ALLOWED` comment in
#'      R/plan_partitions.R for why the two windows are not interchangeable.
#'      "Holdout" (#660) is accepted the same way "OOS" is: a strategy MAY
#'      report a Holdout row or not -- assertion 1 only requires "Full
#'      Period", never "Holdout" -- so a strategy without one still passes.
#'
#' @param leaderboard Tibble with at least `strategy` and `period` columns
#'   (the output of the `leaderboard` targets pipeline target).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_period_vocab <- function(leaderboard) {
  required_cols <- c("strategy", "period")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_period_vocab() (S10) requires strategy, period."
    ))
  }

  # ── Assertion 1: every strategy has a canonical "Full Period" row ────────
  full_period_strategies <- unique(
    leaderboard$strategy[leaderboard$period == "Full Period"]
  )
  all_strategies <- unique(leaderboard$strategy)
  missing_full <- setdiff(all_strategies, full_period_strategies)

  if (length(missing_full) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(missing_full),
        " strategy/strategies missing a canonical {.val Full Period} row:"
      ),
      setNames(sprintf("  %s", missing_full), rep("i", length(missing_full))),
      "i" = paste0(
        "Every consumer of the leaderboard (docs/leaderboard.qmd headline ",
        "table, correlation/redundancy join in R/plan_leaderboard.R) filters ",
        "on period == \"Full Period\" -- a strategy using a different label ",
        "(e.g. \"Full\") for its full-sample row is silently dropped (#643)."
      ),
      "i" = "Normalise the label in the strategy's .norm_* helper in R/plan_leaderboard.R."
    ))
  }

  # ── Assertion 2: no period value outside the canonical vocabulary ────────
  observed_periods <- unique(leaderboard$period)
  bad_periods <- setdiff(observed_periods, PERIOD_LABELS_ALLOWED)

  if (length(bad_periods) > 0L) {
    offender_msgs <- vapply(bad_periods, function(p) {
      strats <- unique(leaderboard$strategy[leaderboard$period == p])
      sprintf("  %s -- used by: %s", p, paste(strats, collapse = ", "))
    }, character(1L))
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard {.field period} column has ", length(bad_periods),
        " value(s) outside the canonical vocabulary:"
      ),
      setNames(offender_msgs, rep("i", length(offender_msgs))),
      "i" = paste0(
        "Allowed values (R/plan_partitions.R PERIOD_LABELS_ALLOWED): ",
        paste(PERIOD_LABELS_ALLOWED, collapse = ", "), "."
      ),
      "i" = "Normalise the label in the strategy's .norm_* helper in R/plan_leaderboard.R (#643)."
    ))
  }

  invisible(TRUE)
}


#' Assert no automatically-computed metric window extends past `test_end`
#' unless its partition is explicitly "Validation" (S11)
#'
#' Guards against the #645 defect class: a strategy's source metrics target
#' (e.g. `mf_metrics` in R/plan_managed_futures.R, `ev_metrics` in
#' R/plan_ev_ebit.R) computes a bespoke period window that is unbounded above
#' and therefore silently includes the sealed Validation partition
#' (R/plan_partitions.R `bt_partitions`, `backtest-partitions` rule) on every
#' `tar_make()`.
#'
#' Three period labels are exempt from the `test_end` bound, all by design of
#' `backtest-partitions.md`:
#'   - `"Validation"` -- the sealed partition itself; its whole purpose is to
#'     extend past `test_end`.
#'   - `"Holdout"` -- the observed-but-unsealed tier added in #660
#'     (2024-01-01..2026-04-30). `test_end` moved back to 2023-12-31 as part
#'     of the same change (absorbing the burned 2023 into Testing), so
#'     Holdout's `window_end` legitimately sits past `test_end` on every
#'     `tar_make()` -- that is the entire point of the tier, not a #645-style
#'     leak. Unlike Validation, Holdout IS computed automatically; see
#'     `.claude/rules/backtest-partitions.md`'s Holdout subsection for why
#'     that is by design rather than a seal breach.
#'   - `"Full"` / `"Full Period"` -- the rule's own canonical reference
#'     implementation lists `calc_metrics(all_data, "Full Period")` alongside
#'     Training/Testing/Validation as an accepted, full-sample summary that is
#'     *expected* to span the whole series (including Validation) by
#'     definition -- it is not a bespoke evaluation/test window like `"OOS"`.
#'     Every other strategy on the leaderboard already reports a Full Period
#'     row this way; only a genuinely bespoke window (not itself the sealed
#'     partition, the Holdout tier, or the full-sample summary) is what #645
#'     is about.
#'
#' @param metrics A tibble with at least `strategy`, `period`, `window_end`
#'   columns (the output of a strategy metrics target, e.g. `mf_metrics` or
#'   `ev_metrics`).
#' @param test_end A single Date -- the canonical test-partition upper bound
#'   for this metrics target's asset class (from `bt_partitions`,
#'   R/plan_partitions.R).
#' @param source_label A short string identifying the metrics target being
#'   checked (used in error messages), e.g. `"mf_metrics"`.
#' @return `TRUE` invisibly on success.
#'
#' @section Scope note (#648):
#' This function is scoped to window BOUNDS on `mf_metrics`/`ev_metrics`
#' only. #648 identified a systematic, wider version of the same seal-breach
#' pattern: `slice_portfolio()` in R/plan_leaderboard.R computed an explicit
#' `Validation` slice on every `tar_make()` for several strategies -- not a
#' bounds violation (those rows were correctly labelled `"Validation"`), but
#' an automatic-computation violation (`backtest-partitions.md`: "Validation
#' metrics are NOT computed automatically by tar_make()"). That was a
#' different check -- "no row may be automatically labelled Validation at
#' all" -- from this function's "no window may silently extend past
#' test_end".
#'
#' #648 was fixed as a SIBLING gate, `check_leaderboard_no_validation_rows()`
#' (S14), rather than folded into this function, because the two operate on
#' different shapes: this function takes a single source metrics target
#' (`mf_metrics`/`ev_metrics`) with a `window_end` column and asserts a
#' bound; S14 takes the assembled, multi-strategy `leaderboard` target
#' (same shape as S9/S10) and asserts a label is entirely absent. Forcing
#' both checks through one function signature would have required either a
#' new optional `window_end`-less mode or a second call convention -- a
#' same-shape sibling next to S9/S10 was the smaller change. See S14's own
#' roxygen block below for the fix.
#' @noRd

#' Registry of metrics targets checked by S11 (`check_metric_window_bounds()`)
#'
#' @section #667 -- widening S11 beyond an enumerated pair:
#' Before #667, S11 was called on exactly two hardcoded targets
#' (`mf_metrics`, `ev_metrics`) -- the same "scope drawn around the known
#' instances" failure the `backtest-partitions.md` rule's `paths:` glob had.
#' This registry is the fix: every metrics target with `strategy`/`period`/
#' `window_end` columns is listed here ONCE, mapped to the `bt_partitions`
#' class whose `test_end` bounds it, and the `qa_metric_window_bounds` gate
#' below iterates the registry instead of repeating one hardcoded call per
#' target. Adding a new metrics target now costs one list entry, not a new
#' `check_metric_window_bounds()` call to remember to write.
#'
#' @section Why this is NOT full auto-discovery:
#' The issue asked for the gate to `cli_abort()` when a target carrying a
#' `period` column exists but is absent from this registry -- i.e. omission
#' should be an error, not silent non-coverage. That is infeasible from
#' *inside* this target's command: targets' dependency graph is built by
#' static analysis of symbols literally referenced in each target's command
#' expression, so `qa_metric_window_bounds` can only "see" targets named
#' here -- it has no way to enumerate "every other target in the pipeline"
#' at runtime. `R/utils_validation.R`'s `.make_store_reader()` documents the
#' same constraint for `dv_join_key_types`: "`tar_read_raw()` is forbidden
#' inside a targets pipeline (nested store access)", and its workaround
#' (reading RDS objects directly from the store by name) still requires the
#' names to be registered up front -- it decouples the *dependency edge*
#' from the registry, not the *registration requirement* itself. Adopting
#' that pattern here would trade a real problem (the gate wouldn't be
#' tracked as depending on its metrics targets, so it could go stale
#' without rerunning) for a cosmetic one (avoiding the literal symbol list
#' below), which is a worse trade for a QA gate. A genuinely automatic
#' omission check would need a source-level lint (grep `R/plan_*.R` for a
#' `tibble::tibble(...)` block containing both `strategy =`/`period =` and
#' `window_end = max(`, then diff the target names found against this
#' registry) -- that is a `scripts/` check, not a targets target, and is
#' flagged as a follow-up rather than built here.
#'
#' @section #668 deferred item 1 -- reuse, not re-derivation:
#' `discover_subperiod_targets()` (below `check_leaderboard_no_all_na_
#' metric()`) delivers the source-level-lint follow-up flagged above, but
#' ONLY for the `*_subperiod` naming shape -- a mechanical pattern a regex
#' can find reliably. It does NOT attempt to re-derive THIS registry's own
#' 10 entries from source: four of them (`fip_comparison`, `eur_results`,
#' `eur_comparison`, `eur_ciss_results`) don't even carry a `_metrics`
#' suffix, so a name-pattern scan would silently miss them -- this registry
#' was curated by identifying registry-writer (`hd_metric_record()`)
#' targets by hand, which a regex cannot safely reconstruct. `names(S11_
#' METRICS_REGISTRY)` is instead REUSED directly by the S36 gate
#' (`check_metrics_registry_no_all_na()`, `qa_metrics_registry_no_all_na`
#' target) as one half of its covered-target union -- so any future
#' addition here (subject to `check_s11_registry_consistency()`'s existing
#' bidirectional guard) automatically widens S36's coverage too, with no
#' second list to maintain.
#' @noRd
S11_METRICS_REGISTRY <- list(
  mf_metrics       = "macro",   # #645 original
  ev_metrics       = "factor",  # #645 original
  rsc_metrics      = "macro",   # #667
  aw_metrics       = "equity",  # #667
  mr_metrics       = "equity",  # #667
  rafi_metrics     = "factor",  # #667
  fip_comparison   = "equity",  # #667
  eur_results      = "macro",   # #667
  eur_comparison   = "macro",   # #667
  eur_ciss_results = "macro"    # #667
)

#' Assert `S11_METRICS_REGISTRY` and the `metrics_by_name` list literal the
#' `qa_metric_window_bounds` target actually fetched agree EXACTLY (#667, #673)
#'
#' Extracted out of the target's command (rather than left inline) so it is
#' unit-testable directly, per `fail-loud-not-null.md` and
#' `snapshot-test-policy.md` -- see tests/testthat/test-metric-window-bounds.R.
#'
#' #673 made this bidirectional. It originally checked only
#' `setdiff(registry, fetched)` -- a registry entry never fetched. The mirror
#' case was silent: a target added to the `metrics_by_name` literal but
#' forgotten in the registry is simply never iterated, so S11 skips it and the
#' gate still reports PASS. That is the `fail-loud-not-null.md` shape applied
#' to the guard itself -- an omission producing a plausible pass rather than an
#' error, which is precisely what S11 exists to prevent one level down.
#' @noRd
check_s11_registry_consistency <- function(registry_names, metrics_by_name_names) {
  missing_from_metrics <- setdiff(registry_names, metrics_by_name_names)
  if (length(missing_from_metrics) > 0L) {
    cli::cli_abort(c(
      "x" = "S11_METRICS_REGISTRY names {length(missing_from_metrics)} target(s) qa_metric_window_bounds never fetched:",
      "i" = paste(missing_from_metrics, collapse = ", "),
      "i" = "Add the target to the metrics_by_name list literal in R/plan_qa_gates.R (S11)."
    ))
  }

  missing_from_registry <- setdiff(metrics_by_name_names, registry_names)
  if (length(missing_from_registry) > 0L) {
    cli::cli_abort(c(
      "x" = "qa_metric_window_bounds fetched {length(missing_from_registry)} target(s) absent from S11_METRICS_REGISTRY, so S11 never checked them:",
      "i" = paste(missing_from_registry, collapse = ", "),
      "i" = "Add each to S11_METRICS_REGISTRY in R/plan_qa_gates.R, mapped to its bt_partitions class (equity/macro/factor)."
    ))
  }

  invisible(TRUE)
}

#' Periods exempt from S11's window-end bound (#668 P2-2)
#'
#' The sealed partitions ("Validation", "Holdout") are exempt by design; the
#' full-sample row is exempt too, in BOTH spellings. The full-sample spelling
#' pair used to be hand-typed (`"Full", "Full Period"`); it is now derived: the
#' canonical value is the glossary's `canonical_full_sample_value`, and the
#' alias spellings are every `period_label` alias that resolves to it. Result
#' for the current registry: `c("Validation", "Holdout", "Full", "Full Period")`
#' (pinned by tests/testthat/test-period-norm-characterisation-668.R).
#'
#' @param glossary The list returned by `load_glossary()`.
#' @param resolution The list returned by `load_entity_resolution()`.
#' @return Character vector.
#' @noRd
.s11_exempt_periods <- function(glossary = load_glossary(),
                                resolution = load_entity_resolution()) {
  canonical <- glossary$period_label$canonical_full_sample_value
  if (is.null(canonical) || length(canonical) != 1L || is.na(canonical)) {
    cli::cli_abort(c(
      "x" = "data/glossary.yaml {.field period_label} has no {.field canonical_full_sample_value}.",
      "i" = "S11 derives its full-sample exemption from it (#668 P2-2)."
    ))
  }
  map <- resolution$period_label
  aliases <- if (is.null(map)) character(0) else map$alias[map$canonical == canonical]
  c("Validation", "Holdout", aliases, canonical)
}

check_metric_window_bounds <- function(metrics, test_end, source_label) {
  required_cols <- c("strategy", "period", "window_end")
  missing_cols <- setdiff(required_cols, names(metrics))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "{source_label} is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_metric_window_bounds() (S11) requires strategy, period, window_end."
    ))
  }

  exempt_periods <- .s11_exempt_periods()

  is_offender <- !is.na(metrics$window_end) &
    !(metrics$period %in% exempt_periods) &
    metrics$window_end > test_end
  offenders <- metrics[is_offender, c("strategy", "period", "window_end"), drop = FALSE]

  if (nrow(offenders) > 0L) {
    msgs <- purrr::pmap_chr(
      offenders,
      function(strategy, period, window_end) {
        sprintf("  %s / %s -- window_end %s exceeds test_end %s",
                strategy, period, window_end, test_end)
      }
    )
    cli::cli_abort(c(
      "x" = paste0(
        source_label, " has ", nrow(offenders),
        " row(s) whose computed window extends past the sealed Validation ",
        "partition boundary (test_end = ", test_end, "), #645:"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "Bound the window at test_end in the source metrics target, or ",
        "relabel the period \"Validation\" if the window is intentionally sealed."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert the leaderboard target never emits an automatically-computed
#' "Validation" row (S14)
#'
#' Guards against the #648 defect class: `backtest-partitions.md` requires
#' Validation metrics to never be computed automatically by `tar_make()` --
#' only via an explicit manual target or script, exactly once, as a sealed
#' one-shot evaluation. Two independent sources fed Validation rows into the
#' `leaderboard` target before #648:
#'   1. `slice_portfolio()` in R/plan_leaderboard.R computed a `Validation`
#'      cost-metric slice on every `tar_make()` for six strategies.
#'   2. Several source metrics targets (fm_metrics, drif_metrics,
#'      stk_max_metrics, stk_drif_metrics, xgb_drif_metrics, ltr_metrics,
#'      port_metrics) independently compute a `Validation` row in their own
#'      plan file, which flowed into `all_metrics` completely unfiltered.
#' Both are addressed at #648 by dropping every `period == "Validation"` row
#' the moment `all_metrics` is assembled in R/plan_leaderboard.R -- this gate
#' is the belt-and-braces check that the `leaderboard` target itself never
#' re-exposes one, regardless of which upstream source (existing or future)
#' reintroduces it.
#'
#' This is a distinct check from S11 (`check_metric_window_bounds()`): S11
#' asserts a per-strategy source metrics target's own bespoke window never
#' extends past `test_end` UNLESS it is correctly labelled "Validation" (a
#' bounds check on a single source target with a `window_end` column). This
#' gate asserts the opposite direction on the assembled, multi-strategy
#' `leaderboard` target: no row may be labelled "Validation" at all, because
#' that target's whole path is automatic. See S11's `@section Scope note
#' (#648)` for why these are two gates rather than one.
#'
#' Note: the source metrics targets listed above (fm_metrics et al.) still
#' compute Validation rows for their OWN purposes -- that is out of #648's
#' scope (those targets are not modified here) and several also surface
#' Validation values directly in vignette prose (e.g. docs/stock-backtest.qmd),
#' which is a separate, wider display-side leak not covered by this gate.
#' This gate only guarantees the `leaderboard` target's own output.
#'
#' @section Holdout is deliberately unaffected (#660):
#' This gate checks ONLY for `period == "Validation"`. The `"Holdout"` label
#' added in #660 (R/plan_partitions.R, 2024-01-01..2026-04-30) is an
#' automatically-computed, observed-but-unsealed tier -- it is EXPECTED to
#' reach the `leaderboard` target and must never be rejected here. Widening
#' this gate to reject Holdout would misapply the Validation seal to a
#' partition that was never sealed in the first place; see
#' `.claude/rules/backtest-partitions.md`'s Holdout subsection.
#'
#' @param leaderboard Tibble with at least `strategy`, `period` columns (the
#'   output of the `leaderboard` targets pipeline target).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_no_validation_rows <- function(leaderboard) {
  required_cols <- c("strategy", "period")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_no_validation_rows() (S14) requires strategy, period."
    ))
  }

  offenders <- unique(leaderboard$strategy[leaderboard$period == "Validation"])

  if (length(offenders) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(offenders),
        " strategy/strategies with an automatically-computed {.val Validation} row, #648:"
      ),
      setNames(sprintf("  %s", offenders), rep("i", length(offenders))),
      "i" = paste0(
        "Validation metrics must NOT be computed automatically by tar_make() ",
        "(.claude/rules/backtest-partitions.md). Drop the Validation row at ",
        "the point it enters R/plan_leaderboard.R's `all_metrics`, or use ",
        "scripts/evaluate_validation.R for a one-shot manual evaluation."
      )
    ))
  }

  invisible(TRUE)
}


#' Scan published documents for reads of the sealed Validation partition (S15)
#'
#' Guards against the #660 defect class: `docs/stock-backtest.qmd` read
#' `period == "Validation"` directly from upstream source-metrics targets
#' (`stk_drif_metrics`, `stk_max_metrics`, `fm_metrics`, `drif_metrics`,
#' `etf_a_metrics`, `etf_b_metrics`) in inline R expressions and in
#' unfiltered metrics tables -- publishing sealed one-shot evaluation
#' figures in prose and table cells, and in one case (the Stock DRIF Cons
#' cell) drawing a strategy conclusion from them. This entirely bypassed
#' the `leaderboard` target and its S14 gate (`check_leaderboard_no_validation_rows()`),
#' because these reads went straight to the source metrics targets, which
#' still legitimately compute a Validation row for other consumers (that
#' computation is out of scope here and is not touched by this gate).
#'
#' `.claude/rules/backtest-partitions.md` requires Validation to stay sealed
#' everywhere it could leak -- not only in automatic computation --
#' S14's scope was the assembled `leaderboard` target only. This gate
#' extends the seal to every published document by scanning for the
#' literal `period == "Validation"` (or `period=="Validation"`) comparison,
#' the idiom every #660 offending site shared.
#'
#' Known limitation (documented, not silently accepted): this is a lexical
#' scan, like S1-S4 (`check_no_lead_ym()` et al.). A comparison built from a
#' variable (e.g. `m$period == per` where `per` is later passed the string
#' `"Validation"` at a call site) will NOT be caught by this pattern -- the
#' #660 fix removed the one site in this codebase that did this (the
#' `get_val()` helper in `docs/stock-backtest.qmd`'s headline callout) in
#' favour of the literal idiom used everywhere else in the file, so no such
#' site currently exists to miss.
#'
#' Exclusions (both required for the scan to be usable at all):
#'   - `R/plan_qa_gates.R` itself -- this function's own roxygen block and
#'     `check_leaderboard_no_validation_rows()` (S14) both name the literal
#'     pattern `period == "Validation"` in comments/code; same
#'     self-exclusion convention as `qa_look_ahead_bias` (S1-S4).
#'   - `scripts/evaluate_validation.R` -- the sanctioned one-shot manual
#'     evaluation route (#648). It does not currently use a `period ==`
#'     comparison (it *assigns* `period = "Validation"` when building its
#'     result rows), so today this exclusion is defensive rather than
#'     load-bearing -- but the script's whole purpose is to read the
#'     Validation partition, so it must never be flagged if its
#'     implementation changes to filter its own output by period.
#'
#' Opt-out: append `# validation-read-safe` to a line reading Validation
#' for a purpose that is not a published display of the metric (rare;
#' document why in the comment).
#'
#' @param files Character vector of absolute file paths to scan (.qmd, .R).
#' @return A tibble with columns file, line, code. Zero rows = no hits.
#' @noRd
check_no_published_validation_reads <- function(files) {
  results <- purrr::map(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- grep("period\\s*==\\s*[\"']Validation[\"']", lines)
    m <- m[!grepl("# validation-read-safe", lines[m], fixed = TRUE)]
    if (length(m) == 0L) return(NULL)
    tibble::tibble(file = f, line = m, code = lines[m])
  })
  dplyr::bind_rows(results)
}


#' Assert a monthly portfolio target has complete calendar-month coverage (S12)
#'
#' Guards against the #641 defect class: a systematic construction bug (a
#' lookback/rebalance window confined to a single calendar month) can
#' silently drop an entire calendar month -- month 3/March in the #641
#' case -- from EVERY year of a monthly strategy target, with no error and
#' no warning anywhere else in the pipeline. `stk_max_portfolio` (255 rows,
#' all 12 months) was the healthy sibling that exposed `stk_drif_portfolio`
#' (129 rows, month 3 entirely absent) as broken.
#'
#' Two assertions:
#'   1. Every calendar month 1-12 is represented by at least one row.
#'   2. The number of distinct `ym` values covers a minimum fraction of the
#'      target's own [min(ym), max(ym)] calendar-month span (default 60%) --
#'      catches broader coverage collapse even when no single calendar
#'      month is entirely absent.
#'
#' @param portfolio Tibble with a `ym` column ("YYYY-MM").
#' @param target_name Character scalar, the target's name, used in messages.
#' @param min_span_coverage Numeric in (0, 1]. Minimum fraction of the
#'   target's own calendar-month span that must be present.
#' @return `TRUE` invisibly on success.
#' @noRd
check_month_coverage <- function(portfolio, target_name, min_span_coverage = 0.6) {
  if (!"ym" %in% names(portfolio)) {
    cli::cli_abort(c(
      "x" = "{target_name} is missing the required {.field ym} column.",
      "i" = "check_month_coverage() (S12) requires a ym (\"YYYY-MM\") column."
    ))
  }

  yms <- sort(unique(portfolio$ym))
  if (length(yms) == 0L) {
    cli::cli_abort(c("x" = "{target_name} has zero rows -- cannot assess month coverage."))
  }

  observed_month_nums <- sort(unique(as.integer(substr(yms, 6, 7))))
  missing_month_nums <- setdiff(1:12, observed_month_nums)

  if (length(missing_month_nums) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        target_name, ": calendar month(s) ", paste(missing_month_nums, collapse = ", "),
        " {.strong entirely absent} across the whole sample (", length(yms),
        " month(s), ", min(yms), " to ", max(yms), ")."
      ),
      "i" = "A whole calendar month missing every year is a systematic construction bug, not sampling noise (#641).",
      "i" = "Check for a lookback/rebalance window confined to a single calendar month, or a silent NA/join drop upstream."
    ))
  }

  full_span <- seq.Date(as.Date(paste0(min(yms), "-01")), as.Date(paste0(max(yms), "-01")), by = "month")
  full_span_ym <- format(full_span, "%Y-%m")
  span_coverage <- length(yms) / length(full_span_ym)

  if (span_coverage < min_span_coverage) {
    cli::cli_abort(c(
      "x" = paste0(
        target_name, ": only ", length(yms), "/", length(full_span_ym), " (",
        sprintf("%.0f%%", span_coverage * 100), ") of its own [", min(yms), ", ",
        max(yms), "] calendar-month span is present -- below the ",
        sprintf("%.0f%%", min_span_coverage * 100), " minimum."
      ),
      "i" = "This may indicate systematic month loss upstream (#641) even though no single calendar month is entirely absent."
    ))
  }

  invisible(TRUE)
}


#' Assert port_returns has no calendar-month gaps and flag thin-coverage
#' months (S13)
#'
#' Guards against the #641 defect class: `port_returns` used to chain four
#' `inner_join()`s across its constituent strategies (`stk_max`, `stk_drif`,
#' `fac_max`, `fac_drif`), so any month missing from ONE constituent
#' silently deleted that month for ALL FOUR -- 128 of an expected ~190+
#' rows, including every March (`stk_drif_portfolio` had no March rows at
#' all). R/plan_portfolio_opt.R now builds `port_returns` from an explicit
#' calendar-complete monthly spine (bounded to the overlap of the two
#' stock-level series' own date ranges) and LEFT-joins all four
#' constituents onto it -- a missing constituent surfaces as an explicit NA
#' in that column, not a deleted row.
#'
#' Two assertions:
#'   1. `cli_abort()` if the `date` column has ANY calendar-month gap
#'      between its min and max -- structurally this should be impossible
#'      given the spine-based join described above (see the comment on the
#'      `port_returns` target), so a gap here means either the spine
#'      construction was changed back to using literal ym values, or
#'      `stk_max_portfolio`/`stk_drif_portfolio` (R/plan_stock_backtest.R)
#'      no longer overlap at all. Names every missing month.
#'   2. `cli_warn()` (deliberately NOT abort) for any row where fewer than 2
#'      of the 4 constituents report a value -- `port_combined`'s
#'      `.port_weighted_return()` renormalisation guard (R/plan_portfolio_opt.R)
#'      turns such rows into NA rather than a single-strategy bet dressed up
#'      as a diversified portfolio. In the data as of #641 this is the
#'      expected, benign live-edge lag between stock-level and factor-level
#'      data feeds (currently the most recent 1-2 months) -- NOT a defect --
#'      so it warns rather than aborting, and names the affected month(s)
#'      plus which constituent(s) are missing so a genuine regression is
#'      still visible.
#'
#' @param port_returns Tibble from the `port_returns` target; must have
#'   `date` and the four strategy columns `stk_max`, `stk_drif`, `fac_max`,
#'   `fac_drif`.
#' @return `TRUE` invisibly (assertion 1 always holds on return; assertion 2
#'   may have warned).
#' @noRd
check_portfolio_join_coverage <- function(port_returns) {
  required_cols <- c("date", "stk_max", "stk_drif", "fac_max", "fac_drif")
  missing_cols <- setdiff(required_cols, names(port_returns))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "port_returns is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_portfolio_join_coverage() (S13) requires date, stk_max, stk_drif, fac_max, fac_drif."
    ))
  }

  # ── Assertion 1: no calendar-month gap in the date sequence ─────────────
  d <- sort(unique(port_returns$date))
  expected_ym <- format(seq(min(d), max(d), by = "month"), "%Y-%m")
  # port_returns dates are anchored to the 15th (paste0(ym, "-15")); compare
  # on year-month, not exact Date, so day-of-month never produces a false gap.
  observed_ym <- format(d, "%Y-%m")
  missing_months <- setdiff(expected_ym, observed_ym)

  if (length(missing_months) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "port_returns has ", length(missing_months),
        " calendar-month gap(s) in its date sequence:"
      ),
      setNames(sprintf("  %s", missing_months), rep("i", length(missing_months))),
      "i" = paste0(
        "port_returns builds a calendar-complete spine specifically so ",
        "this cannot happen (#641) -- check for a changed spine/join in ",
        "R/plan_portfolio_opt.R or a new gap in stk_max_portfolio / ",
        "stk_drif_portfolio (R/plan_stock_backtest.R)."
      )
    ))
  }

  # ── Assertion 2: flag (warn, don't abort) thin-coverage months ──────────
  strat_cols <- c("stk_max", "stk_drif", "fac_max", "fac_drif")
  avail <- rowSums(!is.na(as.matrix(port_returns[, strat_cols])))
  thin <- port_returns[avail < 2L, , drop = FALSE]

  if (nrow(thin) > 0L) {
    thin_msgs <- vapply(seq_len(nrow(thin)), function(i) {
      row <- thin[i, ]
      missing_strats <- strat_cols[is.na(row[strat_cols])]
      sprintf("  %s -- missing: %s", format(row$date, "%Y-%m"),
              paste(missing_strats, collapse = ", "))
    }, character(1L))
    cli::cli_warn(c(
      "!" = paste0(
        length(thin_msgs), " month(s) have fewer than 2 of 4 constituent ",
        "strategies reporting a value (renormalised to NA in port_combined ",
        "rather than a single-strategy bet, #641):"
      ),
      setNames(thin_msgs, rep("i", length(thin_msgs))),
      "i" = paste0(
        "Usually the benign live-edge lag between stock-level and ",
        "factor-level data feeds -- verify if this list grows or covers ",
        "a month that isn't at the trailing edge."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert stk_all_comparison has no calendar-month gaps and flag
#' thin-coverage months (S24)
#'
#' Guards against the #656 defect class: `stk_all_comparison`
#' (R/plan_stock_backtest.R) used to chain four `inner_join()`s across its
#' constituent strategies (`stk_max`, `stk_drif`, `fac_max`, `fac_drif`) --
#' the SAME four constituents and the SAME hazard as the #641 `port_returns`
#' defect (S13) -- so any month missing from ONE constituent silently
#' deleted that month for ALL FOUR. Unlike `port_returns`, this target had
#' ZERO instrumentation before #656 and feeds `stk_all_comparison_plot`,
#' published on BOTH `leaderboard.qmd` and `stock-backtest.qmd`.
#' `stk_all_comparison` is now built from a calendar-complete monthly spine
#' (bounded to the stock-level overlap window) with everything LEFT-joined
#' onto it -- a missing constituent surfaces as an explicit NA in its own
#' column, never a deleted row.
#'
#' Two assertions, mirroring `check_portfolio_join_coverage()` (S13):
#'   1. `cli_abort()` if the `ym` column has ANY calendar-month gap between
#'      its min and max -- structurally this should be impossible given the
#'      spine-based join described above, so a gap here means the spine
#'      construction was changed back to using literal `ym` values, or
#'      `stk_max_portfolio`/`stk_drif_portfolio` no longer overlap at all.
#'   2. `cli_warn()` (deliberately NOT abort) for any row where fewer than
#'      all 4 constituents report a value -- the equity-growth columns hold
#'      flat (no compounding) across such a gap rather than propagating NA
#'      forward (see `cumgrowth_na_safe()` in the `stk_all_comparison`
#'      target), so a gap here degrades one curve's fidelity rather than
#'      breaking the pipeline; still worth surfacing if it grows.
#'
#' @param stk_all_comparison Tibble from the `stk_all_comparison` target;
#'   must have `ym`, `stk_max`, `stk_drif`, `fac_max`, `fac_drif`.
#' @return `TRUE` invisibly (assertion 1 always holds on return; assertion 2
#'   may have warned).
#' @noRd
check_stk_all_comparison_coverage <- function(stk_all_comparison) {
  required_cols <- c("ym", "stk_max", "stk_drif", "fac_max", "fac_drif")
  missing_cols <- setdiff(required_cols, names(stk_all_comparison))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "stk_all_comparison is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_stk_all_comparison_coverage() (S24) requires ym, stk_max, stk_drif, fac_max, fac_drif."
    ))
  }

  # ── Assertion 1: no calendar-month gap in the ym sequence ───────────────
  yms <- sort(unique(stk_all_comparison$ym))
  expected_ym <- format(
    seq(as.Date(paste0(min(yms), "-01")), as.Date(paste0(max(yms), "-01")), by = "month"),
    "%Y-%m"
  )
  missing_months <- setdiff(expected_ym, yms)

  if (length(missing_months) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "stk_all_comparison has ", length(missing_months),
        " calendar-month gap(s) in its ym sequence:"
      ),
      setNames(sprintf("  %s", missing_months), rep("i", length(missing_months))),
      "i" = paste0(
        "stk_all_comparison builds a calendar-complete spine specifically ",
        "so this cannot happen (#656) -- check for a changed spine/join in ",
        "R/plan_stock_backtest.R or a new gap in stk_max_portfolio / ",
        "stk_drif_portfolio."
      )
    ))
  }

  # ── Assertion 2: flag (warn, don't abort) thin-coverage months ──────────
  strat_cols <- c("stk_max", "stk_drif", "fac_max", "fac_drif")
  avail <- rowSums(!is.na(as.matrix(stk_all_comparison[, strat_cols])))
  thin <- stk_all_comparison[avail < length(strat_cols), , drop = FALSE]

  if (nrow(thin) > 0L) {
    thin_msgs <- vapply(seq_len(nrow(thin)), function(i) {
      row <- thin[i, ]
      missing_strats <- strat_cols[is.na(row[strat_cols])]
      sprintf("  %s -- missing: %s", row$ym, paste(missing_strats, collapse = ", "))
    }, character(1L))
    cli::cli_warn(c(
      "!" = paste0(
        length(thin_msgs), " month(s) in stk_all_comparison have at least ",
        "one missing constituent strategy (#656):"
      ),
      setNames(thin_msgs, rep("i", length(thin_msgs))),
      "i" = "Usually the benign live-edge lag between stock-level and factor-level data feeds."
    ))
  }

  invisible(TRUE)
}


#' Assert boot_monthly_returns has no calendar-month gaps and flag
#' thin-coverage months (S25)
#'
#' Guards against the #603 defect class: `boot_monthly_returns`
#' (R/plan_bootstrap_ci.R) used to chain four `inner_join()`s across the
#' same four constituent strategies as S13/S24 (`stk_max`, `stk_drif`,
#' `fac_max`, `fac_drif`), silently deleting ~128 of an expected ~190+
#' months. Worse than S13/S24: the block bootstrap in `boot_draws` resamples
#' CONTIGUOUS row-index blocks to preserve serial dependence, so a
#' non-contiguous join let a "3-month block" splice non-adjacent calendar
#' months together, defeating the point of block resampling. These
#' intervals feed `boot_ci_summary`'s `ci_crosses_zero` flag, joined onto
#' the published leaderboard. `boot_monthly_returns` is now built from a
#' calendar-complete monthly spine (bounded to the stock-level overlap
#' window) with everything LEFT-joined onto it.
#'
#' Two assertions, mirroring `check_portfolio_join_coverage()` (S13) and
#' `check_stk_all_comparison_coverage()` (S24):
#'   1. `cli_abort()` if the `ym` column has ANY calendar-month gap --
#'      structurally impossible given the spine-based join.
#'   2. `cli_warn()` (deliberately NOT abort) for any row where fewer than
#'      all 4 constituents report a value -- `calc_boot_metrics()` (the
#'      `boot_metrics` target) drops NA pairwise per strategy/rf pair, so
#'      this degrades that strategy's effective bootstrap sample size for
#'      that block rather than breaking the pipeline.
#'
#' @param boot_monthly_returns Tibble from the `boot_monthly_returns`
#'   target; must have `ym`, `stk_max`, `stk_drif`, `fac_max`, `fac_drif`
#'   (the `_rf` columns are not required for this check).
#' @return `TRUE` invisibly (assertion 1 always holds on return; assertion 2
#'   may have warned).
#' @noRd
check_boot_monthly_returns_coverage <- function(boot_monthly_returns) {
  required_cols <- c("ym", "stk_max", "stk_drif", "fac_max", "fac_drif")
  missing_cols <- setdiff(required_cols, names(boot_monthly_returns))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "boot_monthly_returns is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_boot_monthly_returns_coverage() (S25) requires ym, stk_max, stk_drif, fac_max, fac_drif."
    ))
  }

  # ── Assertion 1: no calendar-month gap in the ym sequence ───────────────
  yms <- sort(unique(boot_monthly_returns$ym))
  expected_ym <- format(
    seq(as.Date(paste0(min(yms), "-01")), as.Date(paste0(max(yms), "-01")), by = "month"),
    "%Y-%m"
  )
  missing_months <- setdiff(expected_ym, yms)

  if (length(missing_months) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "boot_monthly_returns has ", length(missing_months),
        " calendar-month gap(s) in its ym sequence:"
      ),
      setNames(sprintf("  %s", missing_months), rep("i", length(missing_months))),
      "i" = paste0(
        "boot_monthly_returns builds a calendar-complete spine specifically ",
        "so this cannot happen (#603/#656) -- check for a changed spine/join ",
        "in R/plan_bootstrap_ci.R or a new gap in stk_max_portfolio / ",
        "stk_drif_portfolio. A gap here also means the block bootstrap in ",
        "boot_draws would splice non-adjacent calendar months (the original ",
        "#603 defect)."
      )
    ))
  }

  # ── Assertion 2: flag (warn, don't abort) thin-coverage months ──────────
  strat_cols <- c("stk_max", "stk_drif", "fac_max", "fac_drif")
  avail <- rowSums(!is.na(as.matrix(boot_monthly_returns[, strat_cols])))
  thin <- boot_monthly_returns[avail < length(strat_cols), , drop = FALSE]

  if (nrow(thin) > 0L) {
    thin_msgs <- vapply(seq_len(nrow(thin)), function(i) {
      row <- thin[i, ]
      missing_strats <- strat_cols[is.na(row[strat_cols])]
      sprintf("  %s -- missing: %s", row$ym, paste(missing_strats, collapse = ", "))
    }, character(1L))
    cli::cli_warn(c(
      "!" = paste0(
        length(thin_msgs), " month(s) in boot_monthly_returns have at ",
        "least one missing constituent strategy (#603/#656):"
      ),
      setNames(thin_msgs, rep("i", length(thin_msgs))),
      "i" = "calc_boot_metrics() drops NA pairwise per strategy, so this cannot poison another strategy's bootstrap draws."
    ))
  }

  invisible(TRUE)
}


#' Assert every strategy's borrow_status is derivable, in the allowed
#' vocabulary, and consistent with borrow_rate_annual (S16)
#'
#' Guards against the #664 defect class: `strategy_cost_convention`'s
#' `borrow_rate_annual` column conflated "no short leg -- borrow correctly
#' N/A" with "short leg exists, borrow genuinely unmodelled" as a single NA
#' value, with the distinction recorded only as free prose in
#' `cost_source_ref` that nothing could filter, sort, count, or gate on
#' (fail-loud-not-null.md). `borrow_status` (derived by
#' `derive_borrow_status()`, R/plan_cost_convention.R) makes the distinction
#' machine-readable; this gate is the belt-and-braces check that the
#' derivation actually held for every row -- no NA status, no status outside
#' `BORROW_STATUS_ALLOWED`, and no row where the derived status contradicts
#' whether a `borrow_rate_annual` is actually present (a `"modelled"` row
#' with no rate, or a non-`"modelled"` row WITH a rate, is a contradiction
#' and must abort).
#'
#' @param strategy_cost_convention Tibble with at least `strategy`,
#'   `borrow_status`, `borrow_rate_annual` columns (the output of the
#'   `strategy_cost_convention` target, R/plan_cost_convention.R).
#' @return `TRUE` invisibly on success.
#' @noRd
check_borrow_status_registry <- function(strategy_cost_convention) {
  required_cols <- c("strategy", "borrow_status", "borrow_rate_annual")
  missing_cols <- setdiff(required_cols, names(strategy_cost_convention))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "strategy_cost_convention is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_borrow_status_registry() (S16) requires strategy, borrow_status, borrow_rate_annual."
    ))
  }

  # ── Assertion 1: no NA borrow_status ─────────────────────────────────────
  na_status <- strategy_cost_convention$strategy[is.na(strategy_cost_convention$borrow_status)]
  if (length(na_status) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "strategy_cost_convention has ", length(na_status),
        " strategy/strategies with NA borrow_status (#664):"
      ),
      setNames(sprintf("  %s", na_status), rep("i", length(na_status))),
      "i" = "Every strategy must resolve to a status in BORROW_STATUS_ALLOWED (R/plan_cost_convention.R) -- never NA."
    ))
  }

  # ── Assertion 2: no out-of-vocabulary borrow_status ──────────────────────
  bad_vocab <- unique(setdiff(strategy_cost_convention$borrow_status, BORROW_STATUS_ALLOWED))
  if (length(bad_vocab) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "strategy_cost_convention has borrow_status value(s) outside the allowed vocabulary: ",
        paste(bad_vocab, collapse = ", ")
      ),
      "i" = paste0("Allowed values: ", paste(BORROW_STATUS_ALLOWED, collapse = ", "), ".")
    ))
  }

  # ── Assertion 3: status must agree with whether a rate is recorded ──────
  is_modelled   <- strategy_cost_convention$borrow_status == "modelled"
  has_rate      <- !is.na(strategy_cost_convention$borrow_rate_annual)
  contradiction <- is_modelled != has_rate
  offenders <- strategy_cost_convention[contradiction,
    c("strategy", "borrow_status", "borrow_rate_annual"), drop = FALSE]

  if (nrow(offenders) > 0L) {
    msgs <- purrr::pmap_chr(
      offenders,
      function(strategy, borrow_status, borrow_rate_annual) {
        sprintf(
          "  %s -- borrow_status = %s, borrow_rate_annual = %s",
          strategy, borrow_status,
          if (is.na(borrow_rate_annual)) "NA" else format(borrow_rate_annual)
        )
      }
    )
    cli::cli_abort(c(
      "x" = paste0(
        "strategy_cost_convention has ", nrow(offenders),
        " row(s) where borrow_status contradicts borrow_rate_annual (#664):"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "A \"modelled\" row must have a non-NA borrow_rate_annual; every ",
        "other status must have NA -- fix the registry row or the ",
        "derivation in R/plan_cost_convention.R."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert every strategy's `lending_status` is derivable and in the allowed
#' vocabulary (S18)
#'
#' Sibling to `check_borrow_status_registry()` (S16), not an extension of it
#' -- deliberately a separate gate rather than folded into S16, for three
#' reasons: (1) S16's docstring, tests, and error messages are scoped
#' specifically to `borrow_status` vs `borrow_rate_annual` consistency, and
#' widening it to also reason about lending would make one function assert
#' two independent claims about two independently-derived columns; (2)
#' `lending_status` has no numeric counterpart to cross-check for
#' contradiction the way S16 checks `borrow_status` against
#' `borrow_rate_annual` -- the #665 decision is qualitative-only (a
#' materiality judgement, not a rate), so a "contradiction" assertion would
#' have nothing to compare against; (3) keeping the gates separate keeps the
#' failure message unambiguous -- a `borrow_status` regression and a
#' `lending_status` regression are different defects with different fixes,
#' and a shared gate would force a reader to work out which one actually
#' broke from a single generic message.
#'
#' Guards against the #665 defect class: securities-lending income was
#' previously modelled NOWHERE, with no decision recorded either way
#' (fail-loud-not-null.md: an absence nobody decided on is indistinguishable
#' from a deliberate zero unless the decision itself is machine-readable).
#' `lending_status` (derived by `derive_lending_status()`,
#' R/plan_cost_convention.R) makes that decision explicit; this gate is the
#' belt-and-braces check that the derivation actually held for every row --
#' no NA status and no status outside `LENDING_STATUS_ALLOWED`.
#'
#' @param strategy_cost_convention Tibble with at least `strategy`,
#'   `lending_status` columns (the output of the `strategy_cost_convention`
#'   target, R/plan_cost_convention.R).
#' @return `TRUE` invisibly on success.
#' @noRd
check_lending_status_registry <- function(strategy_cost_convention) {
  required_cols <- c("strategy", "lending_status")
  missing_cols <- setdiff(required_cols, names(strategy_cost_convention))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "strategy_cost_convention is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_lending_status_registry() (S18) requires strategy, lending_status."
    ))
  }

  # ── Assertion 1: no NA lending_status ────────────────────────────────────
  na_status <- strategy_cost_convention$strategy[is.na(strategy_cost_convention$lending_status)]
  if (length(na_status) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "strategy_cost_convention has ", length(na_status),
        " strategy/strategies with NA lending_status (#665):"
      ),
      setNames(sprintf("  %s", na_status), rep("i", length(na_status))),
      "i" = "Every strategy must resolve to a status in LENDING_STATUS_ALLOWED (R/plan_cost_convention.R) -- never NA."
    ))
  }

  # ── Assertion 2: no out-of-vocabulary lending_status ─────────────────────
  bad_vocab <- unique(setdiff(strategy_cost_convention$lending_status, LENDING_STATUS_ALLOWED))
  if (length(bad_vocab) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "strategy_cost_convention has lending_status value(s) outside the allowed vocabulary: ",
        paste(bad_vocab, collapse = ", ")
      ),
      "i" = paste0("Allowed values: ", paste(LENDING_STATUS_ALLOWED, collapse = ", "), ".")
    ))
  }

  invisible(TRUE)
}


#' Assert `strategy_realised_turnover` is complete, internally consistent, and
#' never silently blank (#663 Phase 1)
#'
#' Guards against the defect class `fail-loud-not-null.md` names: a strategy
#' whose turnover could not be measured must say WHY (`na_reason`), and a
#' strategy that was measured must carry a finite, non-negative figure whose
#' derived columns agree with their definitions. Checks, in order:
#' every column present; strategies unique and (when `strategy_names_tbl` is
#' given) exactly the strategy_names roster; each row is EITHER measured
#' (finite `avg_turnover_oneway` >= 0, `n_periods` > 0, no `na_reason`) OR
#' explained (non-empty `na_reason`, `n_periods` 0, all figures NA), never
#' both and never neither; `annualised_turnover_oneway ==
#' avg_turnover_oneway * periods_per_year` and `turnover_realised ==
#' annualised_turnover_oneway / 12 / legs`.
#'
#' @param tbl The `strategy_realised_turnover` target
#'   (R/plan_cost_convention.R).
#' @param strategy_names_tbl Optional `strategy_names`; when given, the roster
#'   must match `short_name` exactly.
#' @return `TRUE` invisibly on success.
#' @noRd
check_strategy_realised_turnover <- function(tbl, strategy_names_tbl = NULL) {
  required_cols <- c("strategy", "n_periods", "avg_turnover_oneway",
                     "annualised_turnover_oneway", "periods_per_year", "legs",
                     "turnover_realised", "turnover_hand_typed", "na_reason")
  missing_cols <- setdiff(required_cols, names(tbl))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "strategy_realised_turnover is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_strategy_realised_turnover() requires {required_cols}."
    ))
  }
  if (nrow(tbl) == 0L || anyDuplicated(tbl$strategy) > 0L) {
    cli::cli_abort(c(
      "x" = "strategy_realised_turnover must have one row per strategy; got {nrow(tbl)} row(s), {sum(duplicated(tbl$strategy))} duplicate(s)."
    ))
  }
  if (!is.null(strategy_names_tbl)) {
    gone <- setdiff(strategy_names_tbl$short_name, tbl$strategy)
    extra <- setdiff(tbl$strategy, strategy_names_tbl$short_name)
    if (length(gone) > 0L || length(extra) > 0L) {
      msgs <- c(
        if (length(gone) > 0L) paste0("In strategy_names only: ", paste(gone, collapse = ", "), "."),
        if (length(extra) > 0L) paste0("In strategy_realised_turnover only: ", paste(extra, collapse = ", "), ".")
      )
      cli::cli_abort(c(
        "x" = "strategy_realised_turnover and strategy_names disagree.",
        stats::setNames(msgs, rep("i", length(msgs)))
      ))
    }
  }

  has_reason <- !is.na(tbl$na_reason) & nzchar(trimws(tbl$na_reason))
  has_value  <- !is.na(tbl$avg_turnover_oneway)
  neither <- tbl$strategy[!has_reason & !has_value]
  both    <- tbl$strategy[has_reason & has_value]
  if (length(neither) > 0L) {
    cli::cli_abort(c(
      "x" = "{length(neither)} strateg{?y/ies} with neither a measured turnover nor an na_reason: {neither}.",
      "i" = "A blank NA is forbidden (fail-loud-not-null.md): state why it cannot be measured."
    ))
  }
  if (length(both) > 0L) {
    cli::cli_abort(c(
      "x" = "{length(both)} strateg{?y/ies} with BOTH a measured turnover and an na_reason: {both}."
    ))
  }

  m <- tbl[has_value, , drop = FALSE]
  if (nrow(m) > 0L) {
    bad <- m$strategy[!is.finite(m$avg_turnover_oneway) | m$avg_turnover_oneway < 0 |
                        is.na(m$n_periods) | m$n_periods < 1L]
    if (length(bad) > 0L) {
      cli::cli_abort(c(
        "x" = "Measured turnover must be finite, >= 0 and over >= 1 period; violated by: {bad}."
      ))
    }
    ann_ok <- abs(m$annualised_turnover_oneway - m$avg_turnover_oneway * m$periods_per_year) <= 1e-9
    rea_ok <- abs(m$turnover_realised - m$annualised_turnover_oneway / 12 / m$legs) <= 1e-9
    off <- m$strategy[is.na(ann_ok) | is.na(rea_ok) | !ann_ok | !rea_ok]
    if (length(off) > 0L) {
      cli::cli_abort(c(
        "x" = "Derived turnover columns disagree with their definitions for: {off}.",
        "i" = "annualised = avg x periods_per_year; realised = annualised / 12 / legs."
      ))
    }
  }
  u <- tbl[!has_value, , drop = FALSE]
  if (nrow(u) > 0L) {
    stray <- u$strategy[!is.na(u$turnover_realised) | !is.na(u$annualised_turnover_oneway) | u$n_periods != 0L]
    if (length(stray) > 0L) {
      cli::cli_abort(c(
        "x" = "Unmeasured strateg{?y/ies} carry figures or n_periods > 0: {stray}."
      ))
    }
  }

  invisible(TRUE)
}


#' Assert leaderboard `sharpe` is coherent with `cagr`, `vol`, and `ann_rf`
#' published beside it (S17)
#'
#' Guards against the #677 defect class: `sharpe` on the `leaderboard`
#' target was computed by at least FOUR distinct mathematical bases across
#' ~13 source metrics targets (geometric vs arithmetic numerator; risk-free
#' deducted or not), so strategies were ranked against each other on a
#' statistic that was not actually comparable -- LTR's implied risk-free
#' rate of -32.89% (a \code{hac_sharpe} value renamed into \code{sharpe},
#' pre-#677 \code{R/plan_leaderboard.R}) was the sharpest symptom, but three
#' further strategies (TOM, Value (HML), Managed Futures) deducted NO
#' risk-free rate at all -- an implied rf of exactly 0.00%, a formula
#' signature, not a coincidence.
#'
#' #677 slices 1-3b migrated every leaderboard-feeding source metrics target
#' onto the canonical, risk-free-adjusted \code{sharpe_ratio_rf()}
#' (R/utils_metrics.R) and required every one of them to ALSO publish the
#' \code{ann_rf} it used (see the module-level "ann_rf (#677 slice 4)"
#' comment in R/plan_leaderboard.R). This gate is the belt-and-braces check
#' that the migration held EXACTLY, not approximately: rather than a
#' "plausible band" on the implied risk-free rate -- which cannot distinguish
#' a strategy whose sample genuinely spans a near-zero-rate era from one that
#' silently deducted no risk-free rate at all, see
#' \code{.claude/rules/fail-loud-not-null.md} -- it recomputes
#' \code{(cagr - ann_rf) / vol} from the published columns and asserts it
#' equals the published \code{sharpe} to within a rounding tolerance.
#'
#' Three assertions, per \code{fail-loud-not-null.md}'s "a row that cannot be
#' checked must fail, not pass silently" -- an uncheckable row is NEVER
#' skipped, only ever aborted:
#'   \enumerate{
#'     \item \code{ann_rf} must be present (non-NA) on EVERY row. A missing
#'       \code{ann_rf} is exactly #677 defect B's failure mode one level up
#'       the stack: a source metrics target computing \code{sharpe} without
#'       ever publishing the risk-free rate it used to compute it.
#'     \item \code{vol} must be a positive, non-NA number on every row -- the
#'       coherence formula divides by it, and a zero/NA \code{vol} makes the
#'       published \code{sharpe} itself unverifiable.
#'     \item \code{abs(sharpe - (cagr - ann_rf) / vol) < tol} for every row.
#'       A \code{sharpe} that is \code{NA} while \code{cagr}/\code{vol}/
#'       \code{ann_rf} are all present and checkable is treated as an
#'       INFINITE discrepancy (a genuine incoherence), never silently
#'       excluded from the check.
#'   }
#'
#' @section Tolerance:
#' \code{tol} defaults to 0.02 (2 Sharpe-ratio "points"). This is not a slack
#' number picked to make the check pass -- it is sized to the single
#' coarsest ACTUAL rounding combination among the ~13 source metrics targets
#' that feed this gate: \code{aw_strategy_metrics} (R/plan_avoid_worst.R,
#' #813 follow-up -- replaces the pre-fix \code{aw_metrics} source, same
#' rounding convention) and \code{ltr_metrics} (R/plan_ltr_momentum.R) both
#' round \code{cagr}/\code{vol}/\code{ann_rf} to ONE decimal place of PERCENT
#' (a rounding half-width of 0.05 percentage points = 0.0005 as a fraction,
#' applied independently to \code{cagr}, \code{vol}, AND \code{ann_rf}) and
#' round \code{sharpe} itself to only TWO decimal places (a rounding
#' half-width of 0.005). Propagating those three independent 0.0005-fraction
#' errors through \code{(cagr - ann_rf) / vol} at their smallest observed
#' \code{vol} (Avoid Worst's ~0.12 post-#813-follow-up -- the VIX-timed
#' strategy's own vol is LOWER than the SPY-buy-and-hold-minus-worst-10-days
#' decoy's ~0.18 was; LTR's ~0.17) bounds the coherence gap at ~0.013 in the
#' worst case; \code{tol = 0.02} keeps a margin above that bound. Every
#' other source target
#' (fm_metrics/drif_metrics/stk_max_metrics/stk_drif_metrics/xgb_drif_metrics:
#' unrounded floats; cmr_summary: 4-decimal fractions;
#' tom_metrics/rsc_metrics/mf_metrics/ev_metrics/mom_prepeak siblings:
#' 2-decimal-percent + 3-decimal sharpe; port_metrics: unrounded floats) is
#' comfortably tighter than this bound, so \code{tol} is NOT tuned
#' per-strategy -- one shared tolerance, sized to the worst case, keeps the
#' gate from ever needing a strategy-specific carve-out (the exact
#' anti-pattern \code{fail-loud-not-null.md} warns against: "Widening tol to
#' accommodate a real incoherence would defeat the entire purpose of this
#' slice").
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{cagr}, \code{vol}, \code{sharpe}, \code{ann_rf} columns (the
#'   output of the \code{leaderboard} targets pipeline target).
#' @param tol Numeric. Coherence tolerance on \code{sharpe}. See the
#'   Tolerance section.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_sharpe_coherence <- function(leaderboard, tol = 0.02) {
  required_cols <- c("strategy", "period", "cagr", "vol", "sharpe", "ann_rf")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_sharpe_coherence() (S17) requires strategy, period, cagr, vol, sharpe, ann_rf."
    ))
  }

  # ── Assertion 1: ann_rf must never be NA -- fail-loud-not-null.md ────────
  # A row whose Sharpe coherence cannot be verified must ABORT, never pass
  # silently (#677 defect B: a missing risk-free rate was previously
  # indistinguishable from "legitimately zero").
  na_rf <- is.na(leaderboard$ann_rf)
  if (any(na_rf)) {
    offenders <- unique(paste(leaderboard$strategy[na_rf], leaderboard$period[na_rf], sep = " / "))
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(offenders),
        " row(s) with NA ann_rf -- Sharpe coherence cannot be verified (#677):"
      ),
      setNames(sprintf("  %s", offenders), rep("i", length(offenders))),
      "i" = paste0(
        "Every source metrics target that computes sharpe MUST also publish ",
        "the ann_rf it used -- see R/utils_metrics.R::sharpe_ratio_rf() and ",
        "the module-level 'ann_rf (#677 slice 4)' comment in R/plan_leaderboard.R."
      )
    ))
  }

  # ── Assertion 2: vol must be a checkable (positive, non-NA) denominator ──
  bad_vol <- is.na(leaderboard$vol) | leaderboard$vol <= 0
  if (any(bad_vol)) {
    offenders <- unique(paste(leaderboard$strategy[bad_vol], leaderboard$period[bad_vol], sep = " / "))
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(offenders),
        " row(s) with a non-positive or NA vol -- Sharpe coherence cannot be verified:"
      ),
      setNames(sprintf("  %s", offenders), rep("i", length(offenders))),
      "i" = "(cagr - ann_rf) / vol is undefined when vol is 0 or NA."
    ))
  }

  # ── Assertion 3: sharpe == (cagr - ann_rf) / vol, within rounding tol ────
  computed <- (leaderboard$cagr - leaderboard$ann_rf) / leaderboard$vol
  diff <- abs(leaderboard$sharpe - computed)
  # An NA sharpe alongside checkable cagr/vol/ann_rf is itself an
  # incoherence -- Inf so it is caught below, never silently excluded.
  diff[is.na(leaderboard$sharpe)] <- Inf

  bad <- diff > tol
  if (any(bad)) {
    msgs <- sprintf(
      "  %s / %s -- sharpe = %s, (cagr - ann_rf) / vol = %s, diff = %s",
      leaderboard$strategy[bad], leaderboard$period[bad],
      format(leaderboard$sharpe[bad], digits = 4),
      format(computed[bad], digits = 4),
      format(diff[bad], digits = 3)
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard sharpe is incoherent with cagr/vol/ann_rf in ",
        sum(bad), " place(s) (tol = ", tol, "), #677:"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "sharpe must equal (cagr - ann_rf) / vol -- check the offending ",
        "strategy's source metrics target and its .norm_* helper in ",
        "R/plan_leaderboard.R for a formula or unit-conversion bug."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert every leaderboard strategy has a declared observation periodicity
#' for the detection-power diagnostic (S19)
#'
#' Guards against a NEW instance of the fail-loud-not-null.md defect class
#' (#637/#640/#641/#643): `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R)
#' declares each strategy's native return periodicity (12 = monthly,
#' 252 = daily) so `historicaldata::hd_detection_power()` converts each
#' row's annualised `sharpe` into the correct per-period effect size. If a
#' new strategy is added to the leaderboard without a matching row in
#' `STRATEGY_OBS_ANN_FACTOR`, the join in the `leaderboard` target would
#' silently produce NA `detection_min_n_years`/`detection_underpowered`
#' forever -- indistinguishable from "checked, adequately powered" unless
#' this gate catches the gap at pipeline time.
#'
#' @param leaderboard Tibble with a `strategy` column (the output of the
#'   `leaderboard` target).
#' @param obs_ann_factor_tbl Tibble with a `strategy` column --
#'   `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_detection_power_coverage <- function(leaderboard, obs_ann_factor_tbl) {
  if (!"strategy" %in% names(leaderboard)) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing required column: strategy.",
      "i" = "check_leaderboard_detection_power_coverage() (S19) requires a strategy column."
    ))
  }
  if (!"strategy" %in% names(obs_ann_factor_tbl)) {
    cli::cli_abort(c(
      "x" = "obs_ann_factor_tbl is missing required column: strategy.",
      "i" = "check_leaderboard_detection_power_coverage() (S19) requires STRATEGY_OBS_ANN_FACTOR's strategy column."
    ))
  }

  all_strategies <- unique(leaderboard$strategy)
  missing <- setdiff(all_strategies, obs_ann_factor_tbl$strategy)

  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        length(missing), " leaderboard strategy/strategies have no declared ",
        "observation periodicity for the detection-power diagnostic (#711):"
      ),
      setNames(sprintf("  %s", missing), rep("i", length(missing))),
      "i" = paste0(
        "Add a row to STRATEGY_OBS_ANN_FACTOR (R/plan_leaderboard.R) with ",
        "the strategy's true periods-per-year (12 = monthly, 252 = daily) ",
        "and a source citation, verified against its calc_metrics()/",
        "compute_*() annualisation."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert every positive-Sharpe leaderboard row has a detection-power verdict
#' (S20)
#'
#' Closes the NA hole #726 found in the detection-power diagnostic
#' (\code{.detection_diag_row()}, R/plan_leaderboard.R, #711 Gap 1): that
#' function returns NA for \code{detection_min_n_years}/
#' \code{detection_underpowered} through THREE distinct paths -- (a)
#' \code{sharpe} is NA or non-positive (the one-sided test has no positive
#' effect to detect -- excluded from this gate by construction, since it
#' only inspects rows with \code{sharpe > 0}), (b) \code{months} is NA or
#' \code{< 2} (an unusable sample length), or (c)
#' \code{historicaldata::hd_detection_power()} itself errors inside the
#' \code{tryCatch}. \code{check_leaderboard_detection_power_coverage()} (S19,
#' above) only guards the INPUT to this diagnostic -- that every strategy has
#' a declared row in \code{STRATEGY_OBS_ANN_FACTOR} -- not that the
#' diagnostic actually produced a value. Risk State passed S19 (it IS in
#' \code{STRATEGY_OBS_ANN_FACTOR}, declared 252) while still landing on path
#' (b) forever, because \code{rsc_metrics} never carried a \code{months}
#' column at all until #726 item 3's fix to \code{calc_metrics()}
#' (R/plan_risk_state.R) -- exactly the \code{fail-loud-not-null.md} pattern
#' of a guard scoped to the input that failed last time rather than to the
#' property actually wanted: "every positive-Sharpe row has a detection
#' verdict."
#'
#' A second, independent assertion (per #726 item 4, widened by #728 items
#' 1+2) covers the multiple-testing-corrected columns
#' \code{detection_min_n_years_mt}/\code{detection_underpowered_mt}
#' (alpha = 0.05 / \code{k_eff_leaderboard} instead of the single-test
#' alpha = 0.05): this is only checked for rows where
#' \code{k_eff_leaderboard} is itself usable (non-NA and >= 1) -- see the
#' \code{.detection_diag_row()} comment in R/plan_leaderboard.R for why
#' \code{k_eff_leaderboard} is deliberately NA for some strategies today (it
#' is populated for the 16 strategies in
#' \code{STRAT_RETURNS_WIDE_CODES}, R/plan_strategy_correlation.R -- up from
#' 11 after #728 and 4 before it (#733 folded in the five daily-frequency
#' strategies via monthly resampling) -- and NA for the one remaining
#' genuine, documented exclusion on that constant: PSO Optimal, a linear
#' combination of already-included series), which is an explicit, documented
#' default per
#' fail-loud-not-null.md's Required Pattern item 2, not something this gate
#' treats as a defect. This column was named \code{k_eff_strat} before
#' #728; it was renamed alongside the scope widening so the family-scoped
#' and leaderboard-wide counts cannot be confused (see
#' \code{k_eff_family}/\code{k_eff_leaderboard} in
#' R/plan_leaderboard.R's \code{strat_deflated_sharpe}).
#'
#' Both assertions name the offending \code{strategy}/\code{period} pairs and
#' state which NA path applies, per fail-loud-not-null.md's requirement that
#' an aborting message name the offending value and the field it came from --
#' "some rows are NA" is not an acceptable message on its own.
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{sharpe}, \code{months}, \code{detection_min_n_years},
#'   \code{detection_underpowered}, \code{detection_min_n_years_mt},
#'   \code{detection_underpowered_mt}, \code{k_eff_leaderboard} columns (the
#'   output of the \code{leaderboard} target).
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_detection_power_values <- function(leaderboard) {
  required_cols <- c(
    "strategy", "period", "sharpe", "months",
    "detection_min_n_years", "detection_underpowered",
    "detection_min_n_years_mt", "detection_underpowered_mt", "k_eff_leaderboard"
  )
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_leaderboard_detection_power_values() (S20) requires strategy, ",
        "period, sharpe, months, detection_min_n_years, detection_underpowered, ",
        "detection_min_n_years_mt, detection_underpowered_mt, k_eff_leaderboard."
      )
    ))
  }

  positive <- !is.na(leaderboard$sharpe) & leaderboard$sharpe > 0

  # ── Assertion 1: single-test verdict must be non-NA for every positive-
  # Sharpe row -- the property #726 actually wants, not merely the S19 input
  # check. Names which of paths (b)/(c) is responsible for each offender.
  single_missing <- positive &
    (is.na(leaderboard$detection_min_n_years) | is.na(leaderboard$detection_underpowered))

  if (any(single_missing)) {
    idx <- which(single_missing)
    months_bad <- is.na(leaderboard$months[idx]) | leaderboard$months[idx] < 2
    reason <- ifelse(
      months_bad,
      "months is NA or < 2 (path b: unusable sample length)",
      paste0(
        "hd_detection_power() produced no value despite a usable months (path c: ",
        "the tryCatch in R/plan_leaderboard.R's .detection_diag_row() caught an error)"
      )
    )
    offenders <- sprintf(
      "  %s / %s -- sharpe = %s, months = %s -- %s",
      leaderboard$strategy[idx], leaderboard$period[idx],
      format(leaderboard$sharpe[idx], digits = 3),
      ifelse(is.na(leaderboard$months[idx]), "NA", format(leaderboard$months[idx], digits = 4)),
      reason
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(idx),
        " row(s) with sharpe > 0 but no detection-power verdict (#726):"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "check_leaderboard_detection_power_values() (S20) requires every ",
        "positive-Sharpe row to have a non-NA detection_min_n_years/",
        "detection_underpowered -- fix the offending strategy's source ",
        "metrics target (path b: publish a real months/n_days/n_obs column) ",
        "or investigate the hd_detection_power() error (path c)."
      )
    ))
  }

  # ── Assertion 2: multiple-testing-corrected verdict must be non-NA
  # wherever k_eff_leaderboard is itself usable (#726 item 4, #728 items 1+2).
  mt_applicable <- positive & !is.na(leaderboard$k_eff_leaderboard) & leaderboard$k_eff_leaderboard >= 1
  mt_missing <- mt_applicable &
    (is.na(leaderboard$detection_min_n_years_mt) | is.na(leaderboard$detection_underpowered_mt))

  if (any(mt_missing)) {
    idx <- which(mt_missing)
    offenders <- sprintf(
      "  %s / %s -- sharpe = %s, k_eff_leaderboard = %s",
      leaderboard$strategy[idx], leaderboard$period[idx],
      format(leaderboard$sharpe[idx], digits = 3),
      format(leaderboard$k_eff_leaderboard[idx], digits = 4)
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(idx),
        " row(s) with sharpe > 0 and a usable k_eff_leaderboard but no ",
        "multiple-testing-corrected detection-power verdict (#726 item 4):"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "check_leaderboard_detection_power_values() (S20) requires ",
        "detection_min_n_years_mt/detection_underpowered_mt to be non-NA ",
        "whenever k_eff_leaderboard is non-NA and >= 1 -- see the ",
        "alpha = 0.05 / keff tryCatch in R/plan_leaderboard.R's ",
        ".detection_diag_row()."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert the multiple-testing-corrected detection-power verdict is complete
#' and never LESS demanding than the single-test one (S37, #903)
#'
#' Companion to S20 (\code{check_leaderboard_detection_power_values()},
#' above), which already asserts \code{detection_min_n_years_mt}/
#' \code{detection_underpowered_mt} are non-NA wherever
#' \code{k_eff_leaderboard} is usable. This gate checks two DIFFERENT
#' properties S20 does not:
#'
#' \enumerate{
#'   \item \strong{Coverage, restated with a documented-reason escape hatch.}
#'     Every positive-Sharpe row either has a non-NA
#'     \code{detection_min_n_years_mt}/\code{detection_underpowered_mt}
#'     verdict wherever \code{k_eff_leaderboard} is usable, OR the strategy
#'     has a written reason in \code{exemptions} (default
#'     \code{DEFLATED_SHARPE_EXEMPTIONS}, R/plan_qa_gates.R -- the SAME
#'     table S21 uses, since a strategy excluded from
#'     \code{STRAT_RETURNS_WIDE_CODES}/\code{k_eff_leaderboard} for a
#'     documented reason is exempt from every K_eff-derived diagnostic for
#'     the same reason, not a second, independently-maintained list). This
#'     restates S20's own coverage assertion as a standalone, self-contained
#'     gate (per \code{fail-loud-not-null.md}'s "add a QA gate, not just a
#'     test" requirement item 6) rather than assuming S20 always runs first.
#'   \item \strong{Monotonicity (the genuinely NEW check).} Wherever BOTH
#'     \code{detection_min_n_years} and \code{detection_min_n_years_mt} are
#'     non-NA, the corrected figure must be \code{>=} the uncorrected one
#'     (within a tiny floating-point tolerance) -- a Bonferroni correction
#'     tightens alpha, which can only WEAKEN power and therefore can only
#'     WEAKLY INCREASE the sample required
#'     (\code{historicaldata::hd_detection_power()}'s own roxygen states
#'     this property explicitly). Neither S20 nor S21 checks this: S20 only
#'     checks non-NA-ness, not the relationship BETWEEN the two verdicts. A
#'     future regression that accidentally swapped \code{alpha}/
#'     \code{alpha_corrected}, or fed a \code{k_eff_leaderboard} < 1 into
#'     the correction, would silently produce a corrected figure LESS
#'     demanding than the uncorrected one -- exactly backwards for a
#'     multiple-testing correction -- and pass S20 (both columns still
#'     non-NA) while failing this property.
#' }
#'
#' Falsification: setting \code{k_eff_leaderboard = 1} for a strategy makes
#' \code{detection_min_n_years_mt == detection_min_n_years} exactly (the
#' Bonferroni correction with a single effective test is a no-op) --
#' see \code{historicaldata::hd_detection_power()}'s own falsification test
#' for this identical property at the package level, and
#' \code{test-leaderboard-detection-power-corrected.R} for the leaderboard-
#' level equivalent.
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{sharpe}, \code{detection_min_n_years},
#'   \code{detection_min_n_years_mt}, \code{detection_underpowered_mt},
#'   \code{k_eff_leaderboard} columns (the output of the \code{leaderboard}
#'   target).
#' @param exemptions Tibble with \code{strategy}/\code{reason} columns.
#'   Default \code{DEFLATED_SHARPE_EXEMPTIONS} above.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_detection_power_correction <- function(leaderboard, exemptions = DEFLATED_SHARPE_EXEMPTIONS) {
  required_cols <- c(
    "strategy", "period", "sharpe", "detection_min_n_years",
    "detection_min_n_years_mt", "detection_underpowered_mt", "k_eff_leaderboard"
  )
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_leaderboard_detection_power_correction() (S37) requires strategy, ",
        "period, sharpe, detection_min_n_years, detection_min_n_years_mt, ",
        "detection_underpowered_mt, k_eff_leaderboard."
      )
    ))
  }
  if (!all(c("strategy", "reason") %in% names(exemptions))) {
    cli::cli_abort(c(
      "x" = "exemptions table is missing required column(s): strategy, reason.",
      "i" = "check_leaderboard_detection_power_correction() (S37) requires DEFLATED_SHARPE_EXEMPTIONS' strategy/reason columns."
    ))
  }

  positive <- !is.na(leaderboard$sharpe) & leaderboard$sharpe > 0

  # ── Check 1: coverage, with a documented-reason escape hatch ───────────
  mt_applicable <- positive & !is.na(leaderboard$k_eff_leaderboard) & leaderboard$k_eff_leaderboard >= 1
  mt_missing <- mt_applicable &
    (is.na(leaderboard$detection_min_n_years_mt) | is.na(leaderboard$detection_underpowered_mt))

  if (any(mt_missing)) {
    idx <- which(mt_missing)
    exempted <- leaderboard$strategy[idx] %in% exemptions$strategy
    offender_idx <- idx[!exempted]

    if (length(offender_idx) > 0L) {
      offenders <- sprintf(
        "  %s / %s -- sharpe = %s, k_eff_leaderboard = %s (no declared exemption)",
        leaderboard$strategy[offender_idx], leaderboard$period[offender_idx],
        format(leaderboard$sharpe[offender_idx], digits = 3),
        format(leaderboard$k_eff_leaderboard[offender_idx], digits = 4)
      )
      cli::cli_abort(c(
        "x" = paste0(
          "Leaderboard has ", length(offender_idx),
          " row(s) with sharpe > 0 and a usable k_eff_leaderboard but no ",
          "multiple-testing-corrected detection-power verdict AND no ",
          "declared exemption (#903):"
        ),
        setNames(offenders, rep("i", length(offenders))),
        "i" = paste0(
          "check_leaderboard_detection_power_correction() (S37) requires ",
          "detection_min_n_years_mt/detection_underpowered_mt to be non-NA ",
          "whenever k_eff_leaderboard is usable, or a written reason in ",
          "DEFLATED_SHARPE_EXEMPTIONS (R/plan_qa_gates.R)."
        )
      ))
    }
  }

  # ── Check 2: monotonicity -- corrected years must never be LESS than the
  # uncorrected years, wherever both are non-NA. #903's genuinely new check.
  both_present <- !is.na(leaderboard$detection_min_n_years) & !is.na(leaderboard$detection_min_n_years_mt)
  tol <- 1e-6
  less_than <- both_present &
    (leaderboard$detection_min_n_years_mt < leaderboard$detection_min_n_years - tol)

  if (any(less_than)) {
    idx <- which(less_than)
    offenders <- sprintf(
      "  %s / %s -- detection_min_n_years = %s, detection_min_n_years_mt = %s (corrected < uncorrected)",
      leaderboard$strategy[idx], leaderboard$period[idx],
      format(leaderboard$detection_min_n_years[idx], digits = 4),
      format(leaderboard$detection_min_n_years_mt[idx], digits = 4)
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(idx),
        " row(s) where the multiple-testing-corrected detection-power ",
        "requirement is LESS demanding than the uncorrected one (#903):"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "check_leaderboard_detection_power_correction() (S37) requires ",
        "detection_min_n_years_mt >= detection_min_n_years for every row -- ",
        "a Bonferroni correction tightens alpha and can only WEAKLY ",
        "INCREASE the sample required. Check for an inverted alpha/",
        "alpha_corrected, or a k_eff_leaderboard < 1 reaching the ",
        "correction in R/plan_leaderboard.R's .detection_diag_row()."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert P(true Sharpe > 0) coverage and single-test/corrected monotonicity
#' on the leaderboard (S40, #851)
#'
#' Companion to S20 (\code{check_leaderboard_detection_power_values()}) and
#' S37 (\code{check_leaderboard_detection_power_correction()}) above, applied
#' to the DIFFERENT statistical object \code{historicaldata::hd_prob_sharpe_positive()}
#' computes -- see that function's roxygen and
#' \code{.claude/rules/detection-power-required.md} for why "is the sample
#' long enough to detect this effect" (detection power) and "how confident
#' are we the sign is positive" (the Probabilistic Sharpe Ratio, this gate)
#' are complementary, not redundant, questions.
#'
#' Unlike S20 (a hard abort with no exemption escape for the single-test
#' verdict), THIS gate grants a documented-reason exemption
#' (\code{DEFLATED_SHARPE_EXEMPTIONS}, the SAME table S21/S37 use -- a
#' strategy excluded from \code{STRAT_RETURNS_WIDE_CODES}/
#' \code{k_eff_leaderboard} for a documented reason is exempt from every
#' K_eff-derived diagnostic for the same reason, not a second,
#' independently-maintained list) for BOTH the single-test
#' \code{prob_sharpe_positive} coverage and the multiple-testing-corrected
#' \code{prob_sharpe_positive_mt} coverage -- #851's own proposed-work
#' wording ("every positive-Sharpe row has a non-NA P(SR>0) verdict... or
#' documented exemption") explicitly allows the escape hatch at BOTH levels,
#' not only the corrected one.
#'
#' \enumerate{
#'   \item \strong{Coverage.} Every positive-Sharpe row either has a non-NA
#'     \code{prob_sharpe_positive}, OR the strategy has a written reason in
#'     \code{exemptions}. Wherever \code{k_eff_leaderboard} is itself usable
#'     (non-NA, \code{>= 1}), the SAME requirement applies to
#'     \code{prob_sharpe_positive_mt}.
#'   \item \strong{Monotonicity (falsification: \code{n_tests = 1}
#'     reproduces the uncorrected value exactly).} Wherever BOTH
#'     \code{prob_sharpe_positive} and \code{prob_sharpe_positive_mt} are
#'     non-NA, the corrected figure must be \code{<=} the uncorrected one
#'     (within a tiny floating-point tolerance) -- the Bonferroni p-value
#'     adjustment inside \code{hd_prob_sharpe_positive()} can only WEAKLY
#'     INCREASE the p-value, which can only WEAKLY DECREASE the reported
#'     probability (that function's own roxygen states this property
#'     explicitly, and \code{test-hd-prob-sharpe-positive.R} verifies
#'     \code{n_tests = 1} reproduces the uncorrected figure exactly for
#'     either \code{correction} value -- the SAME falsification property
#'     S37 asserts for \code{detection_min_n_years}/
#'     \code{detection_min_n_years_mt}, mirrored here in the opposite
#'     direction because a probability, unlike a required sample size,
#'     DECREASES under a stricter multiple-testing bar).
#' }
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{sharpe}, \code{prob_sharpe_positive}, \code{prob_sharpe_positive_mt},
#'   \code{k_eff_leaderboard} columns (the output of the \code{leaderboard}
#'   target).
#' @param exemptions Tibble with \code{strategy}/\code{reason} columns.
#'   Default \code{DEFLATED_SHARPE_EXEMPTIONS} above.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_prob_sharpe_positive <- function(leaderboard, exemptions = DEFLATED_SHARPE_EXEMPTIONS) {
  required_cols <- c(
    "strategy", "period", "sharpe",
    "prob_sharpe_positive", "prob_sharpe_positive_mt", "k_eff_leaderboard"
  )
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_leaderboard_prob_sharpe_positive() (S40) requires strategy, ",
        "period, sharpe, prob_sharpe_positive, prob_sharpe_positive_mt, ",
        "k_eff_leaderboard."
      )
    ))
  }
  if (!all(c("strategy", "reason") %in% names(exemptions))) {
    cli::cli_abort(c(
      "x" = "exemptions table is missing required column(s): strategy, reason.",
      "i" = "check_leaderboard_prob_sharpe_positive() (S40) requires DEFLATED_SHARPE_EXEMPTIONS' strategy/reason columns."
    ))
  }

  positive <- !is.na(leaderboard$sharpe) & leaderboard$sharpe > 0

  # ── Check 1a: single-test coverage, with a documented-reason escape hatch ──
  single_missing <- positive & is.na(leaderboard$prob_sharpe_positive)
  if (any(single_missing)) {
    idx <- which(single_missing)
    exempted <- leaderboard$strategy[idx] %in% exemptions$strategy
    offender_idx <- idx[!exempted]

    if (length(offender_idx) > 0L) {
      offenders <- .qa_cli_escape(sprintf(
        "  %s / %s -- sharpe = %s (no declared exemption)",
        leaderboard$strategy[offender_idx], leaderboard$period[offender_idx],
        format(leaderboard$sharpe[offender_idx], digits = 3)
      ))
      cli::cli_abort(c(
        "x" = paste0(
          "Leaderboard has ", length(offender_idx),
          " row(s) with sharpe > 0 but no prob_sharpe_positive verdict AND ",
          "no declared exemption (#851):"
        ),
        setNames(offenders, rep("i", length(offenders))),
        "i" = paste0(
          "check_leaderboard_prob_sharpe_positive() (S40) requires ",
          "prob_sharpe_positive to be non-NA for every positive-Sharpe row, ",
          "or a written reason in DEFLATED_SHARPE_EXEMPTIONS (R/plan_qa_gates.R)."
        )
      ))
    }
  }

  # ── Check 1b: multiple-testing-corrected coverage, wherever k_eff_leaderboard
  # is itself usable -- SAME escape hatch (#851, mirroring S37's check 1).
  mt_applicable <- positive & !is.na(leaderboard$k_eff_leaderboard) & leaderboard$k_eff_leaderboard >= 1
  mt_missing <- mt_applicable & is.na(leaderboard$prob_sharpe_positive_mt)
  if (any(mt_missing)) {
    idx <- which(mt_missing)
    exempted <- leaderboard$strategy[idx] %in% exemptions$strategy
    offender_idx <- idx[!exempted]

    if (length(offender_idx) > 0L) {
      offenders <- .qa_cli_escape(sprintf(
        "  %s / %s -- sharpe = %s, k_eff_leaderboard = %s (no declared exemption)",
        leaderboard$strategy[offender_idx], leaderboard$period[offender_idx],
        format(leaderboard$sharpe[offender_idx], digits = 3),
        format(leaderboard$k_eff_leaderboard[offender_idx], digits = 4)
      ))
      cli::cli_abort(c(
        "x" = paste0(
          "Leaderboard has ", length(offender_idx),
          " row(s) with sharpe > 0 and a usable k_eff_leaderboard but no ",
          "multiple-testing-corrected prob_sharpe_positive_mt verdict AND ",
          "no declared exemption (#851):"
        ),
        setNames(offenders, rep("i", length(offenders))),
        "i" = paste0(
          "check_leaderboard_prob_sharpe_positive() (S40) requires ",
          "prob_sharpe_positive_mt to be non-NA whenever k_eff_leaderboard ",
          "is usable, or a written reason in DEFLATED_SHARPE_EXEMPTIONS ",
          "(R/plan_qa_gates.R)."
        )
      ))
    }
  }

  # ── Check 2: monotonicity -- corrected probability must never be GREATER
  # than the uncorrected one, wherever both are non-NA. Falsification:
  # k_eff_leaderboard = 1 makes them equal exactly (see roxygen above).
  both_present <- !is.na(leaderboard$prob_sharpe_positive) & !is.na(leaderboard$prob_sharpe_positive_mt)
  tol <- 1e-6
  greater_than <- both_present &
    (leaderboard$prob_sharpe_positive_mt > leaderboard$prob_sharpe_positive + tol)

  if (any(greater_than)) {
    idx <- which(greater_than)
    offenders <- .qa_cli_escape(sprintf(
      "  %s / %s -- prob_sharpe_positive = %s, prob_sharpe_positive_mt = %s (corrected > uncorrected)",
      leaderboard$strategy[idx], leaderboard$period[idx],
      format(leaderboard$prob_sharpe_positive[idx], digits = 4),
      format(leaderboard$prob_sharpe_positive_mt[idx], digits = 4)
    ))
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(idx),
        " row(s) where the multiple-testing-corrected P(true Sharpe > 0) is ",
        "GREATER than the uncorrected one (#851):"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "check_leaderboard_prob_sharpe_positive() (S40) requires ",
        "prob_sharpe_positive_mt <= prob_sharpe_positive for every row -- a ",
        "Bonferroni p-value correction can only WEAKLY INCREASE the ",
        "p-value, which can only WEAKLY DECREASE the reported probability. ",
        "Check for an inverted n_tests/correction, or a k_eff_leaderboard ",
        "< 1 reaching the correction in R/plan_leaderboard.R's ",
        ".prob_sharpe_positive_row()."
      )
    ))
  }

  invisible(TRUE)
}


#' Declared exemptions from deflated-Sharpe / K_eff coverage (S21, #728 item
#' 4, narrowed by #733)
#'
#' Per \code{.claude/rules/fail-loud-not-null.md}: "the absence of a reason
#' is what fails". A leaderboard strategy with a positive Full-Period Sharpe
#' but no \code{deflated_sharpe}/\code{dsr_pvalue}/\code{k_eff_leaderboard}
#' is either a genuine, documented data-coverage limit (declared here, with
#' a written reason) or a bug that \code{check_leaderboard_deflated_sharpe_coverage()}
#' (S21, below) must abort on -- never a silent NA that looks identical to
#' the exempted case.
#'
#' #728 items 1+2 widened \code{STRAT_RETURNS_WIDE_CODES} to 11 of 17
#' strategies, leaving six exemptions here: the five daily-frequency
#' strategies (CMR, OLMAR-1, TOM, Risk State, Avoid Worst) plus PSO Optimal.
#' #733 folds the five daily strategies INTO \code{STRAT_RETURNS_WIDE_CODES}
#' by monthly-resampling their return series (see
#' \code{.resample_daily_to_monthly()}, R/plan_strategy_correlation.R) --
#' they now have real \code{deflated_sharpe}/\code{dsr_pvalue}/
#' \code{k_eff_leaderboard} verdicts (computed at their own native
#' ann_factor = 252, see R/plan_leaderboard.R's \code{strat_deflated_sharpe}),
#' so they are removed from this table. PSO Optimal is the ONE remaining
#' exemption -- exactly \code{STRAT_RETURNS_WIDE_CODES}'s complement
#' (R/plan_strategy_correlation.R) among the 17 leaderboard strategies -- see
#' that constant's comment for the underlying reasoning; the \code{reason}
#' column here restates it so this table is self-contained without a second
#' file open.
#' @noRd
DEFLATED_SHARPE_EXEMPTIONS <- tibble::tibble(
  strategy = c("PSO Optimal"),
  reason = c(
    paste0(
      "PSO Optimal is not an independent data source: it is ",
      "port_optimal_weights %*% c(stk_max, stk_drif, fac_max, fac_drif) (the ",
      "'PSO Optimal' block in R/plan_leaderboard.R's leaderboard target) -- a ",
      "linear combination of four series already covered. Including a ",
      "near-collinear combination alongside its own components adds no ",
      "independent information and risks a near-singular correlation matrix ",
      "in hd_strat_keff_vertox()'s Cholesky step."
    )
  )
)


#' Assert deflated-Sharpe / K_eff coverage for every positive-Sharpe
#' leaderboard strategy, or a documented exemption (S21, #728 item 4)
#'
#' Follows the same shape as \code{check_leaderboard_detection_power_values()}
#' (S20) above: a positive Full-Period Sharpe with no
#' \code{deflated_sharpe}/\code{dsr_pvalue}/\code{k_eff_leaderboard} verdict
#' either has a written reason in \code{DEFLATED_SHARPE_EXEMPTIONS} above, or
#' the gate aborts naming the offending strategy and column. #728 found that
#' \code{deflated_sharpe} covered only 4 of 17 strategies and, of the 8
#' strategies claiming a positive Full-Period Sharpe, only 1 (Factor DRIF)
#' had any multiple-testing correction at all -- the wrong seven were
#' missing (the ones a reader is most likely to act on). #728 items 1+2
#' widened coverage to 11 of 17, and #733 widened it further to 16 of 17 by
#' folding in the five daily-frequency strategies via monthly resampling
#' (R/plan_strategy_correlation.R's STRAT_RETURNS_WIDE_CODES); this gate is
#' what keeps that count from silently regressing back down.
#'
#' Scoped to \code{period == "Full Period"}: \code{deflated_sharpe} is a
#' full-sample statistic broadcast to every period row (see the "Deflated
#' Sharpe" join comment in R/plan_leaderboard.R's \code{leaderboard} target),
#' so checking every period row would just re-check the same value once per
#' partition and produce misleading per-period "offenders" for what is
#' actually a single per-strategy gap.
#'
#' Deliberately scoped to the \code{deflated_sharpe}/\code{dsr_pvalue}/
#' \code{k_eff_leaderboard} family -- the columns #728 items 1+2 directly
#' fix -- not the full set of "rigour columns" named in #728's issue text
#' (\code{hac_sharpe}, \code{wf_corr}, \code{sharpe_ci_lo}/\code{_hi},
#' \code{incremental_sharpe}, \code{ssr} each have their own, different
#' coverage story and would need their own exemption audit; out of scope
#' for this gate, flagged as follow-up work in the #728 PR report).
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{sharpe}, \code{deflated_sharpe}, \code{dsr_pvalue},
#'   \code{k_eff_leaderboard} columns (the output of the \code{leaderboard}
#'   target).
#' @param exemptions Tibble with \code{strategy}/\code{reason} columns --
#'   \code{DEFLATED_SHARPE_EXEMPTIONS} above.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_deflated_sharpe_coverage <- function(leaderboard, exemptions = DEFLATED_SHARPE_EXEMPTIONS) {
  required_cols <- c("strategy", "period", "sharpe", "deflated_sharpe", "dsr_pvalue", "k_eff_leaderboard")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_leaderboard_deflated_sharpe_coverage() (S21) requires strategy, ",
        "period, sharpe, deflated_sharpe, dsr_pvalue, k_eff_leaderboard."
      )
    ))
  }
  if (!all(c("strategy", "reason") %in% names(exemptions))) {
    cli::cli_abort(c(
      "x" = "exemptions table is missing required column(s): strategy, reason.",
      "i" = "check_leaderboard_deflated_sharpe_coverage() (S21) requires DEFLATED_SHARPE_EXEMPTIONS' strategy/reason columns."
    ))
  }

  full_period <- leaderboard$period == "Full Period"
  positive <- full_period & !is.na(leaderboard$sharpe) & leaderboard$sharpe > 0

  missing_dsr <- positive &
    (is.na(leaderboard$deflated_sharpe) | is.na(leaderboard$dsr_pvalue) | is.na(leaderboard$k_eff_leaderboard))

  if (any(missing_dsr)) {
    idx <- which(missing_dsr)
    exempted <- leaderboard$strategy[idx] %in% exemptions$strategy
    offender_idx <- idx[!exempted]

    if (length(offender_idx) > 0L) {
      offenders <- sprintf(
        "  %s / %s -- sharpe = %s (no declared exemption in DEFLATED_SHARPE_EXEMPTIONS)",
        leaderboard$strategy[offender_idx], leaderboard$period[offender_idx],
        format(leaderboard$sharpe[offender_idx], digits = 3)
      )
      cli::cli_abort(c(
        "x" = paste0(
          "Leaderboard has ", length(offender_idx),
          " Full Period row(s) with sharpe > 0 but no deflated_sharpe/",
          "dsr_pvalue/k_eff_leaderboard verdict AND no declared exemption (#728 item 4):"
        ),
        setNames(offenders, rep("i", length(offenders))),
        "i" = paste0(
          "check_leaderboard_deflated_sharpe_coverage() (S21) requires every ",
          "positive-Sharpe Full Period row to have a non-NA deflated_sharpe/",
          "dsr_pvalue/k_eff_leaderboard verdict, or a written reason in ",
          "DEFLATED_SHARPE_EXEMPTIONS (R/plan_qa_gates.R) -- fix the offending ",
          "strategy's coverage in STRAT_RETURNS_WIDE_CODES ",
          "(R/plan_strategy_correlation.R) or add a documented exemption. ",
          "Per fail-loud-not-null.md, the absence of a reason is what fails, ",
          "not the NA itself."
        )
      ))
    }
  }

  invisible(TRUE)
}


#' Assert the leaderboard's logged trial count is one positive whole number
#' (#972 step 1, report-only)
#'
#' \code{k_trials_logged} is the per-specification trial count
#' (\code{hd_strategy_spec_trial_count()}), shown beside K_eff. It is ONE
#' scalar for the whole leaderboard, so every row must carry the same positive
#' whole number: an NA, 0, a fraction, or two different values would mean the
#' K-corrected deflated Sharpe beside it was computed with a wrong or
#' inconsistent K. The column is report-only and optional, so a leaderboard
#' without it is not checked (nothing was reported).
#'
#' @param leaderboard Tibble; the output of the \code{leaderboard} target.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_k_trials_logged <- function(leaderboard) {
  if (!"k_trials_logged" %in% names(leaderboard)) return(invisible(TRUE))
  k <- leaderboard$k_trials_logged
  if (!is.numeric(k) || length(k) == 0L || anyNA(k) || any(!is.finite(k)) ||
      any(k < 1) || any(k != round(k)) || length(unique(k)) != 1L) {
    shown <- if (is.numeric(k)) unique(k) else class(k)
    cli::cli_abort(c(
      "x" = "Leaderboard {.field k_trials_logged} must be one positive whole number on every row.",
      "i" = "Got distinct value(s): {.val {shown}} across {length(k)} row(s).",
      "i" = "check_leaderboard_k_trials_logged() (#972): K comes from {.fn hd_strategy_spec_trial_count} via the strat_deflated_sharpe target; a wrong K silently mis-deflates the K-logged Sharpe."
    ))
  }
  invisible(TRUE)
}


#' Assert leaderboard `net_cagr`, `cvar_95`, and `credible` are jointly NA or
#' jointly non-NA per row (S23, fail-loud-not-null.md)
#'
#' \code{net_cagr}, \code{cvar_95}, and \code{credible} are all produced in a
#' single pass by \code{calc_cost_metrics()} (R/plan_leaderboard.R) from the
#' SAME \code{cost_rows} join -- one matching \code{cost_rows} row (built by
#' \code{slice_portfolio()} for the 5 core strategies plus PSO Optimal)
#' produces all three columns at once; a strategy/period \code{cost_rows}
#' never covers leaves all three NA together via the
#' \code{all_metrics |> left_join(cost_rows, by = c("strategy", "period"))}
#' join. \code{docs/leaderboard.qmd}'s Rankings table renders exactly this
#' shared NA-ness as a single "not computed" verdict across all three
#' columns (the "#637 follow-up" comment there) -- this gate is what keeps
#' that assumption from silently going stale.
#'
#' Guards the \code{.claude/rules/fail-loud-not-null.md} defect class
#' (#637/#640/#641/#643): a future change that extends \code{cost_rows} (or
#' adds a second source) to populate ONE of these three columns for a new
#' strategy/period without the other two would let
#' \code{docs/leaderboard.qmd} render an internally inconsistent row -- e.g.
#' a "Credible: yes" verdict with no Net CAGR value to have been judged
#' credible about, or a Net CAGR figure with no CVaR 95% alongside it. The
#' rule's Required Pattern item 5 ("Add a QA gate, not just a test") is what
#' this target answers; the joint-presence check itself is exercised
#' directly against synthetic fixtures in
#' tests/testthat/test-leaderboard-cost-metrics-coverage.R, mirroring
#' check_leaderboard_sharpe_coherence() (S17)'s shape.
#'
#' Unlike S17/S20/S21, this check is deliberately NOT scoped to
#' \code{period == "Full Period"}: \code{cost_rows} produces a row per
#' Training/Testing/Holdout/Full Period slice for every strategy it covers
#' (\code{slice_portfolio()}), so the joint-presence property must hold on
#' every period row, not just the full-sample one.
#'
#' @param leaderboard Tibble with at least \code{strategy}, \code{period},
#'   \code{net_cagr}, \code{cvar_95}, \code{credible} columns (the output of
#'   the \code{leaderboard} target).
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_leaderboard_cost_metrics_joint_presence <- function(leaderboard) {
  required_cols <- c("strategy", "period", "net_cagr", "cvar_95", "credible")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_cost_metrics_joint_presence() (S23) requires strategy, period, net_cagr, cvar_95, credible."
    ))
  }

  has_net_cagr <- !is.na(leaderboard$net_cagr)
  has_cvar_95  <- !is.na(leaderboard$cvar_95)
  has_credible <- !is.na(leaderboard$credible)

  disagree <- !(has_net_cagr == has_cvar_95 & has_cvar_95 == has_credible)

  if (any(disagree)) {
    idx <- which(disagree)
    offenders <- sprintf(
      "  %s / %s -- net_cagr %s, cvar_95 %s, credible %s",
      leaderboard$strategy[idx], leaderboard$period[idx],
      ifelse(has_net_cagr[idx], "present", "NA"),
      ifelse(has_cvar_95[idx],  "present", "NA"),
      ifelse(has_credible[idx], "present", "NA")
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has ", length(idx),
        " row(s) where net_cagr/cvar_95/credible disagree on presence -- ",
        "these three columns come from the SAME cost_rows join and must be ",
        "jointly NA or jointly non-NA:"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "check_leaderboard_cost_metrics_joint_presence() (S23) guards the ",
        "fail-loud-not-null.md defect class (#637/#640/#641/#643): if one of ",
        "these three columns is populated for a strategy/period without the ",
        "other two, docs/leaderboard.qmd's single 'not computed' verdict for ",
        "Credible/Net CAGR/CVaR 95% no longer matches the underlying data. ",
        "Check calc_cost_metrics() and the cost_rows join in ",
        "R/plan_leaderboard.R's leaderboard target."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert the package-source digest mechanism is actually tracking something
#' (S22, #753)
#'
#' `pkg_source_files`/`pkg_source_digest` (docs/_targets.R) are the tracked
#' foundation the #753 fix rests on: `pkg_source_files` is a
#' \code{format = "file"} target, so `targets` invalidates it on real
#' content changes under `packages/historicaldata/R` -- independent of
#' `pkgload::load_all()`, which is exactly the mechanism the original defect
#' slipped past. This gate does NOT (cannot -- see below) detect cross-run
#' staleness in OTHER targets; it only guards against the digest mechanism
#' itself going quietly vacuous, e.g. a future refactor renames or moves
#' `packages/historicaldata/R` and `pkg_source_files` silently returns
#' `character(0)` -- a digest of nothing is still "a digest", and every
#' target that references it would keep passing without ever being told the
#' floor moved.
#'
#' The REAL cross-run staleness check -- "did a known package-consuming
#' target get skipped in a run where the package source actually changed" --
#' cannot be expressed as a `targets` pipeline gate at all: `tar_meta()` and
#' `tar_progress()` are BOTH documented (and confirmed empirically, 2026-08-25
#' scratch pipeline) as unsupported when called on the store belonging to
#' the pipeline currently running --
#' \verb{Error: target <name> attempted to run targets::tar_meta() to during
#' a pipeline, which is unsupported...}. A gate in THIS file physically
#' cannot read "was some other target skipped this run" about its own
#' store. That check lives in scripts/check_pkg_staleness.R instead (run as
#' a build.sh step, after tar_make() has exited and the store is no longer
#' "the pipeline currently running") -- see that script's header comment for
#' the full design and the same empirical finding, with the exact error text.
#'
#' @param pkg_source_files Character vector -- the `pkg_source_files` target
#'   value (paths to every tracked package source file).
#' @param pkg_source_digest Character scalar -- the `pkg_source_digest`
#'   target value (a single hash string).
#' @param min_files Integer, minimum number of files expected. Default 10L
#'   is well under this package's actual R/ file count (62 at the time this
#'   gate was written) but well above zero -- catches "the file list came
#'   back empty or nearly so" without being brittle to normal file-count
#'   drift as the package grows.
#' @return `TRUE` invisibly on success.
#' @noRd
check_pkg_source_tracked <- function(pkg_source_files, pkg_source_digest, min_files = 10L) {
  if (!is.character(pkg_source_files) || length(pkg_source_files) < min_files) {
    cli::cli_abort(c(
      "x" = paste0(
        "pkg_source_files returned only ", length(pkg_source_files),
        " file(s) -- expected at least ", min_files, "."
      ),
      "i" = paste0(
        "check_pkg_source_tracked() (S22) guards the #753 staleness-detection ",
        "mechanism itself: if pkg_source_files ever silently returns few/no ",
        "files (e.g. packages/historicaldata/R was renamed or moved), ",
        "pkg_source_digest keeps producing A digest, just not one that ",
        "means anything -- and every downstream check built on it would ",
        "keep passing for the wrong reason. Confirm the ",
        "packages/historicaldata/R path in docs/_targets.R's pkg_source_files ",
        "target still points at the real package source directory."
      )
    ))
  }
  if (!is.character(pkg_source_digest) || length(pkg_source_digest) != 1L ||
      is.na(pkg_source_digest) || !nzchar(pkg_source_digest)) {
    cli::cli_abort(c(
      "x" = "pkg_source_digest is not a single non-empty string.",
      "i" = "check_pkg_source_tracked() (S22) requires a well-formed digest -- see R/plan_qa_gates.R for what this guards against."
    ))
  }
  invisible(TRUE)
}


#' Assert no numeric column in a published metrics tibble is entirely NA
#' (S26, #668)
#'
#' The property-based generalisation of the two hardcoded all-NA checks that
#' used to live in `check_leaderboard_coverage()` (`ssr`, `top5pct_share`,
#' #400) -- see #668 for the running tally of why per-instance gates keep
#' missing the NEXT column with the same defect: `ltr_subperiod$sharpe` was
#' `NA, NA, NA` since the target's inception (#677 defect B) because
#' `compute_sp_metrics()` referenced a `rf_ret` column `ltr_portfolio` never
#' had -- `df$missing` returns `NULL` in R, and `mean(NULL, na.rm = TRUE)`
#' returns `NA`, so the whole column silently became `NA`. The check that
#' would have caught it already existed (the two hardcoded blocks this
#' function replaces); it was scoped to two column NAMES rather than to the
#' PROPERTY "no published metric column has zero non-NA values", so it
#' could not see the third column on a target it had never heard of.
#'
#' Checks every column for which `is.numeric()` is `TRUE`. Character,
#' logical, and Date/POSIXct columns are excluded -- they carry
#' vocabularies, flags, and calendar values, not metrics, and "entirely NA"
#' is not a meaningful defect signal for a column that is allowed to be
#' entirely `FALSE`, entirely one label, or entirely absent by design (a
#' logical flag column being all-`FALSE` is a legitimate state; an all-NA
#' NUMERIC column, by contrast, means its source computation never actually
#' ran for any row).
#'
#' A column present in `exempt` is skipped entirely -- see the caller's own
#' exemption constant (e.g. `LEADERBOARD_ALL_NA_EXEMPT` below) for the
#' documented, narrow set of columns known to be legitimately all-NA under
#' some pipeline states. An empty or `NULL` `tbl` returns `TRUE` without
#' checking anything -- this mirrors the other S* gates' treatment of an
#' unpopulated upstream target as "nothing to check yet" rather than a
#' defect in its own right (that is a separate property, guarded elsewhere
#' e.g. by S7's strategy-coverage assertion).
#'
#' @param tbl A tibble; the published target being checked.
#' @param target_label Character scalar; the target's name, used verbatim
#'   in the abort message.
#' @param exempt Character vector of column names to skip. Default: none.
#' @return `TRUE` invisibly on success.
#' @noRd
check_no_all_na_numeric_columns <- function(tbl, target_label, exempt = character(0)) {
  if (is.null(tbl) || nrow(tbl) == 0L) {
    return(invisible(TRUE))
  }

  numeric_cols <- names(tbl)[vapply(tbl, is.numeric, logical(1L))]
  numeric_cols <- setdiff(numeric_cols, exempt)

  offenders <- Filter(function(col) all(is.na(tbl[[col]])), numeric_cols)

  if (length(offenders) > 0L) {
    msgs <- sprintf("  %s", offenders)
    cli::cli_abort(c(
      "x" = paste0(
        target_label, " has ", length(offenders),
        " numeric column(s) that are entirely NA:"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "A column with zero non-NA values across the whole ", target_label,
        " usually means its source computation never ran, or its output ",
        "was never actually wired into this target (#668 -- the ",
        "ltr_subperiod$sharpe all-NA-since-inception class, #677 defect B)."
      ),
      "i" = paste0(
        "If a column is legitimately expected to be all-NA under some ",
        "pipeline states, add it to this gate's exemption constant in ",
        "R/plan_qa_gates.R, with a documented reason -- do not silence the ",
        "gate by removing the check."
      )
    ))
  }

  invisible(TRUE)
}

#' Columns exempt from the leaderboard's S26 all-NA check
#'
#' Empty by design: every current leaderboard column that reaches
#' `is.numeric()` should have a real, non-NA value for at least one row once
#' the pipeline has actually run (a column that is genuinely 100% NA today
#' is exactly the defect class #668 targets). Add an entry here ONLY with a
#' documented, specific reason -- an undocumented addition defeats the
#' point of the gate the same way a per-instance check did.
#' @noRd
LEADERBOARD_ALL_NA_EXEMPT <- character(0)

#' Assert no numeric column in `leaderboard` is entirely NA (S26, #668)
#'
#' Thin wrapper around `check_no_all_na_numeric_columns()` -- see that
#' function's roxygen for the full rationale this gate replaces.
#'
#' @param leaderboard Tibble; the `leaderboard` target.
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_no_all_na_metric <- function(leaderboard) {
  check_no_all_na_numeric_columns(leaderboard, "leaderboard", LEADERBOARD_ALL_NA_EXEMPT)
}


#' Discover subperiod-analysis targets across the plan files (S36, #668
#' deferred item 1)
#'
#' Source-level scan for `targets::tar_target(<name>_subperiod, ...)`
#' definitions in `R/plan_*.R` -- exactly the follow-up `S11_METRICS_
#' REGISTRY`'s own roxygen (`@section Why this is NOT full auto-discovery`,
#' above) flagged and deferred: "a genuinely automatic omission check would
#' need a source-level lint ... that is a scripts/ check, not a targets
#' target". Unlike `S11_METRICS_REGISTRY` (a hand-curated list of
#' registry-writer targets, each mapped to a `bt_partitions` class this
#' discovery has no way to infer), subperiod targets share one mechanical
#' naming shape that a regex CAN find reliably, so this one category is
#' discovered rather than hand-typed -- closing #668's own critique of S11
#' ("a hardcoded pair ... could not see the third target with the same
#' defect") for this category rather than repeating it.
#'
#' #691's `ltr_subperiod$sharpe` all-NA-since-inception incident (#677
#' defect B) is the motivating case (#668 comment thread, 2026-08-18):
#' `ltr_subperiod` is not a registry-writer target (S11's scope) and is not
#' consumed by `leaderboard` (S26's scope), so it sat outside every existing
#' gate. `aw_subperiod` (R/plan_avoid_worst.R) and `rsc_subperiod`
#' (R/plan_risk_state.R) share the exact same shape and the exact same
#' blind spot.
#'
#' @param plan_dir Directory containing `plan_*.R` files. Default:
#'   `here::here("R")`.
#' @return Character vector of discovered target names, sorted, deduplicated.
#'   Aborts loud if zero `plan_*.R` files are found (almost certainly a bad
#'   `plan_dir`) or if zero `*_subperiod` targets are found across them --
#'   per `fail-loud-not-null.md` Pattern 5 (#693/#694), a discovery
#'   mechanism that silently returns nothing is indistinguishable from one
#'   that ran, looked, and correctly found none; only the former is a
#'   defect, and the abort forces a human to tell them apart rather than
#'   letting the calling gate quietly check zero targets and report PASS.
#' @noRd
discover_subperiod_targets <- function(plan_dir = here::here("R")) {
  files <- list.files(plan_dir, pattern = "^plan_.*\\.R$", full.names = TRUE)

  if (length(files) == 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "discover_subperiod_targets() found zero plan_*.R files under ",
        plan_dir, "."
      ),
      "i" = paste0(
        "This almost certainly means plan_dir is wrong, not that the ",
        "project has no plan files -- verify the path before trusting an ",
        "empty result (fail-loud-not-null.md Pattern 5)."
      )
    ))
  }

  pattern <- "tar_target\\(\\s*([A-Za-z][A-Za-z0-9._]*_subperiod)\\b"

  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE)
    m <- regmatches(lines, regexec(pattern, lines))
    vapply(m, function(x) if (length(x) >= 2L) x[[2]] else NA_character_, character(1L))
  }))

  found <- sort(unique(hits[!is.na(hits)]))

  if (length(found) == 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "discover_subperiod_targets() found zero `*_subperiod` targets ",
        "across ", length(files), " plan_*.R file(s)."
      ),
      "i" = paste0(
        "This is fail-loud-not-null.md's Pattern 5 shape applied to a ",
        "discovery mechanism: silently returning nothing looks identical ",
        "to a real empty result. Known subperiod targets as of #668 ",
        "(aw_subperiod, ltr_subperiod, rsc_subperiod) should have matched."
      ),
      "i" = paste0(
        "If the naming convention genuinely changed, update the regex in ",
        "discover_subperiod_targets() (R/plan_qa_gates.R) -- do not silence ",
        "this abort or make it a warning."
      )
    ))
  }

  found
}

#' Per-target column exemptions for the metrics-registry + subperiod all-NA
#' gate (S36, #668 deferred item 1)
#'
#' Empty by design -- see `LEADERBOARD_ALL_NA_EXEMPT`'s roxygen for the same
#' rationale, applied here per-target rather than globally: a named list
#' keyed by target name, each value a character vector of column names
#' exempt for THAT target (a column legitimately all-NA on `mf_metrics` is
#' not necessarily legitimately all-NA on `ltr_subperiod`, so a flat,
#' un-keyed exemption list would be too coarse). Add an entry ONLY with a
#' documented, specific reason -- an undocumented addition defeats the point
#' of the gate the same way a per-instance check did (#668 deferred item 3
#' tracks calibrating this against real data; it starts empty).
#' @noRd
METRICS_REGISTRY_ALL_NA_EXEMPT <- list()

#' Assert no numeric column is entirely NA across the metrics-registry +
#' subperiod targets that sit outside `leaderboard`'s S26 coverage (S36,
#' #668 deferred item 1)
#'
#' Applies `check_no_all_na_numeric_columns()` -- the same property-based
#' check S26 applies to `leaderboard` -- to every target named in
#' `registry_names`. The covered set (built by the `qa_metrics_registry_
#' no_all_na` target below) is the UNION of `S11_METRICS_REGISTRY` (reused
#' as-is, not re-hand-typed -- see that constant's own roxygen for how it is
#' kept consistent with reality) and `discover_subperiod_targets()` (a real
#' source-code scan, see its roxygen). #691's `ltr_subperiod$sharpe`
#' all-NA-since-inception incident sat outside every prior gate's scope
#' precisely because it is neither an S26 leaderboard input nor an S11
#' registry-writer target -- this gate closes that gap for its whole
#' category, not for `ltr_subperiod` alone.
#'
#' Reads each target directly from the store (`.make_store_reader()`,
#' R/utils_validation.R) rather than via literal symbol references, the way
#' `dv_join_key_types` (docs/_targets.R) reads `dataset_registry()`'s
#' targets. This is what lets the covered set be computed programmatically
#' (`deps = ` on `targets::tar_target_raw()`) instead of the S11-style
#' literal `list(mf_metrics = mf_metrics, ...)` block, which would need
#' hand-editing every time this gate's coverage widens -- exactly the
#' "hardcoded pair" shape #668/#667 fault S11 for.
#'
#' A target not yet present in the store (not built this run, or broken
#' upstream) is skipped with an informational message, matching
#' `check_date_key_types()`'s treatment of a missing dependency as "nothing
#' to check yet" rather than a defect in its own right.
#'
#' @param registry_names Character vector of target names to check. Must be
#'   non-empty -- see Details.
#' @param read_fn Function `read_fn(name)` returning the target's value.
#'   Default reads RDS objects directly from `store`. Tests inject a fake to
#'   avoid touching the real targets store.
#' @param store Path to the targets store. Default `"_targets"` (the
#'   standard default when running from `docs/`; matches `check_date_key_
#'   types()`'s `store` param).
#' @return `TRUE` invisibly on success.
#'
#' @section Why `registry_names` must be non-empty:
#' Both of `registry_names`'s two sources (`S11_METRICS_REGISTRY`,
#' `discover_subperiod_targets()`) already abort loud if they would
#' otherwise be empty. This function's own empty-input abort is defence in
#' depth, not the primary guard -- if it ever fires, something upstream
#' swallowed one of those two aborts (e.g. a `tryCatch()` added later
#' without reading this section), and per `fail-loud-not-null.md` Pattern 5
#' that must not silently degrade into "0 targets checked, gate passes".
#' @noRd
check_metrics_registry_no_all_na <- function(
    registry_names,
    read_fn = NULL,
    store   = "_targets") {

  if (length(registry_names) == 0L) {
    cli::cli_abort(c(
      "x" = "check_metrics_registry_no_all_na() was called with zero registry_names.",
      "i" = paste0(
        "Both S11_METRICS_REGISTRY and discover_subperiod_targets() abort ",
        "loud when empty, so this should be unreachable -- something ",
        "upstream swallowed that abort (fail-loud-not-null.md Pattern 5)."
      )
    ))
  }

  if (is.null(read_fn)) {
    read_fn <- .make_store_reader(store)
  }

  for (nm in registry_names) {
    tbl <- tryCatch(
      read_fn(nm),
      error = function(e) {
        cli::cli_inform(c("i" = paste0(
          "qa_metrics_registry_no_all_na: skipping ", nm,
          ", not in cache (", conditionMessage(e), ")"
        )))
        NULL
      }
    )

    if (is.null(tbl)) next

    exempt <- METRICS_REGISTRY_ALL_NA_EXEMPT[[nm]]
    if (is.null(exempt)) exempt <- character(0)

    check_no_all_na_numeric_columns(tbl, nm, exempt)
  }

  invisible(TRUE)
}


#' Minimum effective breadth (n_eff) tolerated on any CMR date holding a
#' position (S27, #751 item F)
#'
#' Derived the same way \code{.HD_CMR_MIN_LEG_NAMES} (2, packages/
#' historicaldata/R/commodities_mean_reversion.R) already bounds the
#' TERCILE construction's leg size: a leg of fewer than 2 names is not a
#' diversified bet, it is a single name's return relabelled as a leg
#' return. Under \code{hd_commodity_mr_portfolio()}'s equal-weight tercile
#' legs, \code{n_eff == n_long + n_short} exactly whenever a position is
#' held (every held name carries identical \code{|weight|}, so the inverse
#' Herfindahl index collapses to a plain count) -- so the floor here is
#' \code{2 * .HD_CMR_MIN_LEG_NAMES = 4}, the same "2 names per side"
#' guarantee \code{hd_commodity_mr_portfolio()}'s own \code{min_total_names}
#' check already enforces via the position-count path. This gate checks the
#' SAME property independently, through the \code{n_eff} DIAGNOSTIC column
#' rather than the \code{n_long}/\code{n_short} construction path -- a
#' future change to the weighting scheme (e.g. a return to rank-weighting,
#' #751 item D, closed unmerged on #765 but not permanently foreclosed)
#' would make \code{n_eff} diverge from a plain headcount, at which point
#' this gate would be doing real, non-redundant work without any call-site
#' change.
#'
#' Numbered S27, not S24 or S26: this gate was originally added as S24, then
#' renumbered to S26 when #806/#668 landed S24 (check_stk_all_comparison_coverage)
#' and S25 (check_boot_monthly_returns_coverage) on \code{main} first. A
#' SECOND main-branch commit (#806/#668's own final landing, after a
#' concurrent renumber against #798) then independently took S26 for
#' \code{check_leaderboard_no_all_na_metric()} above -- so this gate is
#' renumbered again, to S27, rather than overwriting that one.
#'
#' @noRd
CMR_MIN_EFFECTIVE_BREADTH <- 4

#' Assert CMR effective breadth (n_eff) never falls below the minimum floor
#' on any date holding a position (S27, #751 item F)
#'
#' \code{n_eff} (the inverse Herfindahl index of normalised absolute
#' weight, \code{hd_commodity_mr_portfolio()}, packages/historicaldata/R/
#' commodities_mean_reversion.R) answers "how many independent bets is this
#' portfolio effectively making" -- the fundamental-law quantity #751's
#' body argues is closer to what matters than \code{held_frac} or a raw
#' position count (Grinold & Kahn; Ding & Martin 2017, cited in #751). This
#' gate salvages the diagnostic that was built (and its rank-weighted
#' rationale) on the now-closed #765 branch, wired here against the LIVE
#' tercile construction -- #751 item D (rank-weighting) was decided AGAINST
#' on #765; terciles remain the production construction.
#'
#' Checked on every date any of the three CMR lookback partitions
#' (\code{cmr_portfolio_1m}/\code{_3m}/\code{_6m}) holds a position
#' (\code{n_long + n_short > 0}): \code{n_eff} must be at least
#' \code{\link{CMR_MIN_EFFECTIVE_BREADTH}}. See that constant's roxygen for
#' the floor's derivation.
#'
#' @param cmr_portfolios Named list of CMR portfolio tibbles (one per
#'   lookback partition), each with columns \code{date}, \code{n_long},
#'   \code{n_short}, \code{n_eff}.
#' @return \code{TRUE} invisibly on success.
#' @noRd
check_cmr_effective_breadth <- function(cmr_portfolios) {
  required_cols <- c("date", "n_long", "n_short", "n_eff")
  combined <- purrr::map2(
    cmr_portfolios, names(cmr_portfolios),
    function(port, lookback) {
      missing_cols <- setdiff(required_cols, names(port))
      if (length(missing_cols) > 0L) {
        cli::cli_abort(c(
          "x" = paste0(
            "CMR portfolio {.val {lookback}} is missing ",
            "{length(missing_cols)} required column(s): {missing_cols}."
          ),
          "i" = "check_cmr_effective_breadth() (S27) requires date, n_long, n_short, n_eff."
        ))
      }
      dplyr::mutate(port[, required_cols], lookback = lookback)
    }
  ) |>
    dplyr::bind_rows()

  held      <- combined |> dplyr::filter(.data$n_long + .data$n_short > 0L)
  offenders <- held |> dplyr::filter(.data$n_eff < CMR_MIN_EFFECTIVE_BREADTH)

  if (nrow(offenders) > 0L) {
    worst <- offenders[order(offenders$n_eff), , drop = FALSE][1L, ]
    cli::cli_abort(c(
      "x" = paste0(
        "CMR effective breadth (n_eff) fell below the minimum floor (",
        CMR_MIN_EFFECTIVE_BREADTH, ") on ", nrow(offenders),
        " date(s) holding a position."
      ),
      "i" = paste0(
        "Worst offender: ", worst$lookback, " ", format(worst$date),
        " -- n_eff=", round(worst$n_eff, 3),
        ", n_long=", worst$n_long, ", n_short=", worst$n_short, "."
      ),
      "i" = paste0(
        "check_cmr_effective_breadth() (S27, #751 item F) guards the ",
        "fundamental-law breadth floor -- see CMR_MIN_EFFECTIVE_BREADTH's ",
        "roxygen (R/plan_qa_gates.R) for the derivation."
      )
    ))
  }

  invisible(TRUE)
}


#' Mapping from strat_returns_daily_native's code_names to STRATEGY_OBS_
#' ANN_FACTOR's display `strategy` labels (S28, #719 Layer 3)
#'
#' `strat_returns_daily_native` (R/plan_strategy_correlation.R) keys its
#' list by the STRAT_RETURNS_WIDE_CODES code_name vocabulary ("cmr",
#' "cmr_conditioned", "olmar_1", "tom", "risk_state", "avoid_worst" -- note
#' "olmar_1" there, matching that file's own documented vocabulary, vs
#' "olmar" in `hd_strategy_names_tbl()`; "cmr_conditioned" matches exactly).
#' `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R) keys by the display
#' `strategy` column (`short_name`). This table bridges the two so
#' `check_strategy_periodicity_reconciliation()` below can look up each
#' series' declared `ann_factor` without a third hand-maintained copy of the
#' strategy roster.
#'
#' Every RHS literal here must exactly match `hd_strategy_names_tbl()`'s
#' `short_name` for the corresponding strategy (R/plan_strategy_names.R) --
#' this file cannot call `hd_strategy_names_tbl()` directly at source time
#' without breaking two contexts that source this file WITHOUT
#' R/plan_strategy_names.R: root `_targets.R`'s `tar_source("R/plan_qa_
#' gates.R")` (the small sandbox pipeline) and this gate's own test file's
#' standalone `source()` calls. tests/testthat/test-strategy-periodicity-
#' reconciliation.R therefore cross-checks every value here against
#' `hd_strategy_names_tbl()$short_name` directly, so a typo or future drift
#' still fails loudly even though this vector itself stays a static literal.
#'
#' `cmr_conditioned` added in #901 (originally missing -- caught by a real
#' `scripts/build.sh` run against the main store, not by any test; see the
#' companion structural test below that now derives its expected set from
#' `STRAT_RETURNS_DAILY_NATIVE_CODES` (R/plan_strategy_correlation.R) instead
#' of a hand-typed literal, specifically to catch the next such omission in
#' verify.sh rather than a 40-minute build).
#'
#' @noRd
PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY <- c(
  cmr             = "CMR",
  cmr_conditioned = "CMR Conditioned",
  olmar_1         = "OLMAR-1",
  tom             = "TOM",
  risk_state      = "Risk State",
  avoid_worst     = "Avoid Worst"
)

#' Known, documented periodicity exceptions for the S28 coverage gate
#'
#' #738 found `cmr_portfolio_1m`/`_3m`/`_6m` (the source of
#' `strat_returns_daily_native`'s `cmr` entry) mixes ~12 obs/year before
#' 2000 with ~255 obs/year after, declared daily throughout -- the SAME
#' defect class this gate exists to catch, already discovered, already
#' tracked on #738, and already staged to `"warn"` at CMR's own production
#' call sites (`.compute_cmr_metrics()`'s `periodicity_check` argument,
#' R/plan_commodities_mean_reversion.R). Re-aborting the pipeline on a
#' known, open issue here would not surface new information -- it would
#' just block every build until #738 is separately resolved.
#'
#' Per fail-loud-not-null.md Required Pattern 2 (an explicit, documented
#' default, with a test asserting it holds -- see
#' tests/testthat/test-strategy-periodicity-reconciliation.R), this table
#' lists every `code_name` allowed to run in `"warn"` mode instead of
#' `"abort"`, with the issue tracking its resolution. Any `code_name` NOT
#' listed here runs in full `"abort"` mode -- this is an exemption list, not
#' a default, and adding a row to it requires a cited, open issue.
#'
#' `cmr_conditioned` (#751/#901) was checked empirically against the main
#' store when its mapping was added to `PERIODICITY_RECONCILIATION_CODE_TO_
#' STRATEGY` above and deliberately NOT added here: unlike the base `cmr`
#' row, `cmr_portfolio_1m/3m/6m_conditioned` has NO pre-2000 data at all
#' (its regime-conditioning signal only exists from 2000-07-06 onward) and
#' is uniformly business-daily (~250-255 obs/year every calendar year,
#' 2000-2026) throughout its entire history -- the #738 mixed-frequency
#' defect does not exist in this series, so it correctly runs in the
#' default `"abort"` mode, not `"warn"`.
#'
#' @noRd
PERIODICITY_RECONCILIATION_EXEMPT <- tibble::tibble(
  code_name = c("cmr"),
  reason = c(paste(
    "Mixed-frequency series (12 obs/yr pre-2000, ~255 obs/yr after),",
    "declared daily throughout -- tracked and staged to warn-mode at",
    "source (#738); re-aborting here duplicates a known, open issue",
    "rather than catching a new one."
  ))
)

#' Reconcile each daily-native strategy's declared ann_factor against its
#' own observed date frequency (S28, #719 Layer 3)
#'
#' The pipeline-wide coverage backstop #719 Layer 3 option (a) asks for:
#' "A QA target comparing each strategy's declared ann_factor against the
#' median gap between its own observation dates ... covers everything at
#' once." `.assert_cmr_ann_factor()` (R/plan_commodities_mean_reversion.R,
#' #717/#720/#738) already does this for CMR, at the point CMR's own
#' `.compute_cmr_metrics()` receives `ann_factor` -- but that guard fires
#' only if a new call site remembers to call it, exactly the "guard scoped
#' to the known path" gap fail-loud-not-null.md Required Pattern 5 warns
#' about. This gate is the backstop: it does not rely on any individual
#' strategy's own code calling anything, it reconciles the DATA independent
#' of whether a guard was wired in.
#'
#' Scope: the six DAILY-native strategies (CMR, CMR Conditioned, OLMAR-1,
#' TOM, Risk State, Avoid Worst) collected in one place by
#' `strat_returns_daily_native` (R/plan_strategy_correlation.R, #733/#751)
#' -- this is the one existing target where a strategy's own
#' per-observation dates are available centrally.
#' The eleven MONTHLY-native strategies are NOT covered by this gate: each
#' is built inside its own plan file and collapses onto a monthly `ym`
#' spine (`format(date, "%Y-%m")`) before reaching any shared target, which
#' structurally forecloses the specific defect shape CMR hit (a `nrow()` of
#' daily rows fed straight into `ann_factor = 12`) -- there is no `ym`-spine
#' analogue of "6852 rows silently treated as 6852 months". A monthly
#' strategy could still in principle carry a genuine periodicity error (its
#' own upstream date derivation is wrong), but that is a different defect
#' shape this gate does not claim to catch; extending centralised raw-date
#' collection to the monthly cohort is a documented follow-up, not silently
#' assumed to be covered here.
#'
#' Uses `PERIODICITY_RECONCILIATION_EXEMPT` to run known, already-tracked
#' issues (currently only CMR/#738) in `"warn"` mode instead of `"abort"` --
#' see that table's roxygen. Every other strategy runs in full `"abort"`
#' mode: a NEW mismatch here is a NEW defect, not a known one.
#'
#' @param daily_native Named list of tibbles, one per daily-native strategy,
#'   each with `date` and `ret` columns -- `strat_returns_daily_native`
#'   (R/plan_strategy_correlation.R).
#' @param obs_ann_factor_tbl Tibble with `strategy`, `obs_ann_factor`
#'   columns -- `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R).
#' @param code_to_strategy Named character vector mapping
#'   `names(daily_native)` to `obs_ann_factor_tbl$strategy`. Defaults to
#'   `PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY`.
#' @param exempt_tbl Tibble with `code_name`, `reason` columns naming known,
#'   documented exceptions run in `"warn"` mode instead of `"abort"`.
#'   Defaults to `PERIODICITY_RECONCILIATION_EXEMPT`.
#' @return `TRUE` invisibly on success (including when the only failures
#'   were exempted down to warnings).
#' @noRd
check_strategy_periodicity_reconciliation <- function(
    daily_native, obs_ann_factor_tbl,
    code_to_strategy = PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY,
    exempt_tbl = PERIODICITY_RECONCILIATION_EXEMPT) {

  required_obs_cols <- c("strategy", "obs_ann_factor")
  missing_obs_cols <- setdiff(required_obs_cols, names(obs_ann_factor_tbl))
  if (length(missing_obs_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "obs_ann_factor_tbl is missing {length(missing_obs_cols)} required column(s): {missing_obs_cols}.",
      "i" = "check_strategy_periodicity_reconciliation() (S28) requires STRATEGY_OBS_ANN_FACTOR's strategy, obs_ann_factor columns."
    ))
  }

  code_names <- names(daily_native)
  unmapped <- setdiff(code_names, names(code_to_strategy))
  if (length(unmapped) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        length(unmapped), " strat_returns_daily_native entr",
        if (length(unmapped) == 1L) "y has" else "ies have",
        " no PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY mapping:"
      ),
      setNames(sprintf("  %s", unmapped), rep("i", length(unmapped))),
      "i" = "Add a row to PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY (R/plan_qa_gates.R)."
    ))
  }

  errors  <- character(0)
  exempt_used <- character(0)

  for (cn in code_names) {
    strategy <- code_to_strategy[[cn]]
    declared_row <- obs_ann_factor_tbl[obs_ann_factor_tbl$strategy == strategy, , drop = FALSE]
    if (nrow(declared_row) != 1L) {
      errors <- c(errors, sprintf(
        "%s (code_name %s): no matching row in STRATEGY_OBS_ANN_FACTOR for strategy %s",
        strategy, cn, strategy
      ))
      next
    }
    declared <- declared_row$obs_ann_factor[[1]]

    is_exempt <- cn %in% exempt_tbl$code_name
    mode <- if (is_exempt) "warn" else "abort"

    caught <- tryCatch({
      .assert_periodicity_reconciles(
        dates = daily_native[[cn]]$date,
        ann_factor = declared,
        label = strategy,
        on_violation = mode
      )
      NULL
    }, error = function(e) conditionMessage(e))

    if (!is.null(caught)) {
      errors <- c(errors, sprintf("%s (code_name %s): %s", strategy, cn, caught))
    } else if (is_exempt) {
      exempt_used <- c(exempt_used, strategy)
    }
  }

  if (length(errors) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        length(errors), " strategy/strategies failed periodicity reconciliation ",
        "(S28, #719 Layer 3):"
      ),
      setNames(sprintf("  %s", errors), rep("i", length(errors))),
      "i" = paste0(
        "A declared ann_factor must match the OBSERVED frequency of the ",
        "series it annualises -- see .claude/rules/fail-loud-not-null.md ",
        "Required Pattern 5 and issue #719. Known, documented exceptions go ",
        "in PERIODICITY_RECONCILIATION_EXEMPT (R/plan_qa_gates.R), not a ",
        "code change here."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert leaderboard metrics are not PHYSICALLY IMPOSSIBLE (S29, #719
#' Layer 1 -- Red tier)
#'
#' #719's "traffic light" plausibility design has three tiers: red
#' (physically impossible -- abort), amber (peer-relative outlier --
#' requires acknowledgement, see `check_leaderboard_plausibility_amber()`
#' below), green (within band -- silent). This is the RED tier, checked
#' exactly as #719 specifies it:
#'
#' \itemize{
#'   \item `vol <= 0` -- a return series with zero or negative annualised
#'     volatility is not a real return series.
#'   \item `max_dd < -1` -- a drawdown cannot exceed -100% of peak equity.
#'   \item `abs(sharpe) > 5` -- an annualised Sharpe this extreme has never
#'     been documented for a real, investable strategy over any meaningful
#'     sample (see #726's detection-power finding that even a 0.62 Sharpe
#'     needs 16 years of data to be distinguishable from zero -- a Sharpe
#'     of 5 implies an effect size no real market has produced).
#'   \item implied years (`months / obs_ann_factor`) `> 100` -- #717's own
#'     defect produced exactly this shape: `n / ann_factor` = 565.75
#'     "years" from a 27-year series wrongly annualised.
#' }
#'
#' Two of these four (`vol <= 0`, `max_dd < -1`) overlap the RANGE already
#' checked by `check_leaderboard_metric_ranges()` (S9) -- deliberately: S9
#' is a wide, generous SCALE-ERROR gate (bounds `vol` in `[0, 2]`, `max_dd`
#' in `[-1, 0]`, built to catch a percent-vs-fraction unit bug, #637) and
#' its `vol` lower bound is INCLUSIVE of zero, which this gate closes. The
#' other two checks (`sharpe`, implied years) are not checked by S9 at all.
#' Both gates are kept side by side rather than merged: they answer
#' different questions ("is this the right scale" vs "is this physically
#' possible at any scale") and a future change to one's bounds should not
#' require reasoning about the other.
#'
#' The implied-years check needs each row's TRUE annualisation factor,
#' joined from `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R) the same
#' way S19/S20/S29 (this gate) all do -- `months` alone is ambiguous, since
#' five strategies' `months` column actually holds a DAILY observation
#' count (see the `STRATEGY_OBS_ANN_FACTOR` comment block).
#'
#' @param leaderboard Tibble with `strategy`, `period`, `vol`, `max_dd`,
#'   `sharpe`, `months` columns (the output of the `leaderboard` target).
#' @param obs_ann_factor_tbl Tibble with `strategy`, `obs_ann_factor`
#'   columns -- `STRATEGY_OBS_ANN_FACTOR` (R/plan_leaderboard.R).
#' @return `TRUE` invisibly on success.
#' @noRd
check_leaderboard_plausibility_red <- function(leaderboard, obs_ann_factor_tbl) {
  required_cols <- c("strategy", "period", "vol", "max_dd", "sharpe", "months")
  missing_cols <- setdiff(required_cols, names(leaderboard))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "Leaderboard is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = "check_leaderboard_plausibility_red() (S29) requires strategy, period, vol, max_dd, sharpe, months."
    ))
  }
  if (!all(c("strategy", "obs_ann_factor") %in% names(obs_ann_factor_tbl))) {
    cli::cli_abort(c(
      "x" = "obs_ann_factor_tbl is missing required column(s): strategy, obs_ann_factor.",
      "i" = "check_leaderboard_plausibility_red() (S29) requires STRATEGY_OBS_ANN_FACTOR's strategy, obs_ann_factor columns."
    ))
  }

  joined <- dplyr::left_join(
    leaderboard, obs_ann_factor_tbl[, c("strategy", "obs_ann_factor")],
    by = "strategy"
  )
  implied_years <- joined$months / joined$obs_ann_factor

  flag <- function(bad, metric, value, bound_desc) {
    if (!any(bad, na.rm = TRUE)) return(NULL)
    idx <- which(bad)
    tibble::tibble(
      strategy = joined$strategy[idx], period = joined$period[idx],
      metric = metric, value = value[idx], bound_desc = bound_desc
    )
  }

  offenders <- dplyr::bind_rows(
    flag(!is.na(joined$vol) & joined$vol <= 0, "vol", joined$vol, "> 0"),
    flag(!is.na(joined$max_dd) & joined$max_dd < -1, "max_dd", joined$max_dd, ">= -1"),
    flag(!is.na(joined$sharpe) & abs(joined$sharpe) > 5, "sharpe", joined$sharpe, "abs() <= 5"),
    flag(!is.na(implied_years) & implied_years > 100, "implied_years", implied_years, "<= 100")
  )

  if (nrow(offenders) > 0L) {
    msgs <- purrr::pmap_chr(
      offenders[, c("strategy", "period", "metric", "value", "bound_desc")],
      function(strategy, period, metric, value, bound_desc) {
        sprintf("  %s / %s -- %s = %s (expected %s)",
                strategy, period, metric, format(value, digits = 4), bound_desc)
      }
    )
    cli::cli_abort(c(
      "x" = paste0(
        "Leaderboard has {nrow(offenders)} physically impossible metric ",
        "value(s) (#719 Layer 1 Red tier):"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "These are RED-tier: not a peer-relative outlier judgement, a value ",
        "that cannot be true under any correct computation. See #717 for the ",
        "worked case (566 implied years from a mis-annualised daily series)."
      )
    ))
  }

  invisible(TRUE)
}


#' Documented acknowledgements for peer-relative plausibility AMBER flags
#' (#719 Layer 1)
#'
#' Empty by design at this gate's introduction. #719 explicitly asks for
#' the amber gate to be "run once across the full leaderboard as intended"
#' BEFORE any row is acknowledged here -- populating this table today, from
#' this dispatch, without having seen a real run's output, would be a
#' guess wearing the shape of a decision. See
#' `check_leaderboard_plausibility_amber()`'s roxygen for the staging plan
#' this leaves for the next run against real data.
#'
#' Schema, once populated: `strategy`, `metric`, `reason` -- e.g. exactly
#' #719's own worked example, `strategy = "Managed Futures", metric =
#' "vol", reason = "vol-targeted at 6%, by construction"`.
#'
#' @noRd
LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED <- tibble::tibble(
  strategy = character(0),
  metric   = character(0),
  reason   = character(0)
)

#' Modified z-score threshold for the AMBER tier (Iglewicz & Hoya 1993)
#'
#' `0.6745 * (x - median(x)) / mad(x)`, flagged when its absolute value
#' exceeds this threshold. 3.5 is the standard citable choice for this
#' statistic (Iglewicz, B. & Hoya, D. C. (1993), "How to Detect and Handle
#' Outliers", ASQC), not a value invented for this gate -- a defensible,
#' peer-reviewed default in place of an arbitrary "k standard deviations"
#' pick, and consistent with this project's own `robust-statistics` skill
#' (median/MAD over mean/SD for outlier-prone financial return data).
#'
#' @noRd
PLAUSIBILITY_AMBER_Z_THRESHOLD <- 3.5

#' Compute peer-relative modified-z outlier flags for one or more leaderboard
#' metrics, scoped to Full Period rows (#719 Layer 1 -- Amber tier)
#'
#' For each metric, computes the cross-sectional median and MAD across every
#' strategy's `period == "Full Period"` value (scoped the same way S21's
#' `check_leaderboard_deflated_sharpe_coverage()` scopes deflated_sharpe --
#' a full-sample statistic should be compared against full-sample peers, not
#' mixed with sub-period rows), then flags any strategy whose modified
#' z-score exceeds `PLAUSIBILITY_AMBER_Z_THRESHOLD` in either direction.
#' `mad() == 0` (every peer identical) is treated as "no flags possible for
#' this metric" rather than a division-by-zero Inf, since a modified z-score
#' is undefined, not infinite, when the reference distribution has zero
#' spread.
#'
#' Split out as a plain, unit-testable function (rather than left inline in
#' `check_leaderboard_plausibility_amber()` below) for the same reason as
#' `.build_wide_corr_matrix()` (R/plan_strategy_correlation.R) -- the
#' peer-statistic computation is the part most likely to need independent
#' verification against a hand-computed example.
#'
#' @param leaderboard Tibble with `strategy`, `period`, plus each column
#'   named in `metrics`.
#' @param metrics Character vector of leaderboard column names to check.
#'   Defaults to `c("vol", "sharpe")` -- `vol` is #719's own worked example
#'   (CMR's understated vol was "the second-lowest of seventeen" against
#'   peer median); `sharpe` is the other headline ranking metric.
#' @param period Character. Which `period` value to scope the peer
#'   comparison to. Default `"Full Period"`.
#' @param z_threshold Numeric. Defaults to `PLAUSIBILITY_AMBER_Z_THRESHOLD`.
#' @return Tibble with `strategy`, `metric`, `value`, `peer_median`,
#'   `peer_mad`, `modified_z` -- one row per flagged (strategy, metric)
#'   pair. Zero rows (not an error) if nothing is flagged.
#' @noRd
.leaderboard_peer_amber_flags <- function(leaderboard, metrics = c("vol", "sharpe"),
                                           period = "Full Period",
                                           z_threshold = PLAUSIBILITY_AMBER_Z_THRESHOLD) {
  scoped <- leaderboard[leaderboard$period == period, , drop = FALSE]

  dplyr::bind_rows(lapply(metrics, function(m) {
    vals <- scoped[[m]]
    peer_median <- stats::median(vals, na.rm = TRUE)
    # constant = 1: Iglewicz & Hoya's 0.6745 below already IS the
    # normal-consistency scaling factor (1/1.4826); stats::mad()'s default
    # constant = 1.4826 would double-apply it (historical#9941 / #726 roborev).
    peer_mad    <- stats::mad(vals, na.rm = TRUE, constant = 1)

    if (is.na(peer_mad) || peer_mad == 0) {
      return(tibble::tibble(
        strategy = character(0), metric = character(0), value = double(0),
        peer_median = double(0), peer_mad = double(0), modified_z = double(0)
      ))
    }

    modified_z <- 0.6745 * (vals - peer_median) / peer_mad
    flagged <- !is.na(modified_z) & abs(modified_z) > z_threshold

    tibble::tibble(
      strategy = scoped$strategy[flagged], metric = m, value = vals[flagged],
      peer_median = peer_median, peer_mad = peer_mad,
      modified_z = modified_z[flagged]
    )
  }))
}

#' Assert every peer-relative AMBER outlier is acknowledged, or escalate
#' (S30, #719 Layer 1 -- Amber tier)
#'
#' #719's design point: "Amber must be acknowledged, not displayed. A
#' dashboard column that goes amber and sits there is noise within a
#' fortnight ... amber demands a row in a declaration table ... converts an
#' anomaly into a documented decision, and it means the ABSENCE of a reason
#' is what fails." This gate is that mechanism: it computes every amber
#' flag via `.leaderboard_peer_amber_flags()` above, always reports the
#' full list (never silent -- distinguishes red/amber/green per the parent
#' issue), and treats an unacknowledged flag as a failure once enforcement
#' is turned on.
#'
#' STAGED, not enforcing, by default -- mirroring two precedents already in
#' this codebase for the exact same situation (a new check landing before
#' it has been run against real leaderboard data even once): #738's
#' `.compute_cmr_metrics(periodicity_check = "warn")` staging lever
#' (R/plan_commodities_mean_reversion.R), and
#' `scripts/check_dashboard_freshness.R`'s `HD_FAIL_ON_STALE_DASHBOARDS`
#' escalation env var. #719 itself asks for this gate to be "run once
#' across the full leaderboard as intended" -- that first run is what
#' populates `LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED` (currently empty by
#' design, see that table's roxygen), and only after real amber flags have
#' been reviewed and either acknowledged or fixed does enforcing on every
#' `tar_make()` become the right default. Escalate by setting
#' `HD_ENFORCE_PLAUSIBILITY_AMBER=1` (or passing `enforce = TRUE` directly).
#'
#' @param leaderboard Tibble -- the `leaderboard` target.
#' @param acknowledged_tbl Tibble with `strategy`, `metric`, `reason`
#'   columns -- `LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED` above.
#' @param metrics,period,z_threshold Passed through to
#'   `.leaderboard_peer_amber_flags()`.
#' @param enforce Logical. `TRUE` aborts on any unacknowledged amber flag;
#'   `FALSE` (default) reports them via `cli::cli_warn()` and returns
#'   `TRUE`. Defaults to reading `HD_ENFORCE_PLAUSIBILITY_AMBER` and
#'   comparing it to the literal string `"1"` -- NOT `as.logical()` on the
#'   env var, per `.claude/rules/fail-loud-not-null.md`'s own warning that
#'   `as.logical("1")` returns `NA`, not `TRUE`.
#' @return `TRUE` invisibly.
#' @noRd
check_leaderboard_plausibility_amber <- function(
    leaderboard, acknowledged_tbl = LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED,
    metrics = c("vol", "sharpe"), period = "Full Period",
    z_threshold = PLAUSIBILITY_AMBER_Z_THRESHOLD,
    enforce = Sys.getenv("HD_ENFORCE_PLAUSIBILITY_AMBER", "0") == "1") {

  if (!all(c("strategy", "metric", "reason") %in% names(acknowledged_tbl))) {
    cli::cli_abort(c(
      "x" = "acknowledged_tbl is missing required column(s): strategy, metric, reason.",
      "i" = "check_leaderboard_plausibility_amber() (S30) requires LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED's strategy, metric, reason columns."
    ))
  }

  flags <- .leaderboard_peer_amber_flags(leaderboard, metrics, period, z_threshold)

  if (nrow(flags) > 0L) {
    is_ack <- vapply(seq_len(nrow(flags)), function(i) {
      any(acknowledged_tbl$strategy == flags$strategy[i] & acknowledged_tbl$metric == flags$metric[i])
    }, logical(1))

    flag_msgs <- sprintf(
      "  %s -- %s = %s (peer median %s, modified z = %s)%s",
      flags$strategy, flags$metric, format(flags$value, digits = 4),
      format(flags$peer_median, digits = 4), format(flags$modified_z, digits = 3),
      ifelse(is_ack, " [acknowledged]", " [NOT acknowledged]")
    )
    cli::cli_inform(c(
      "i" = paste0(
        "qa_leaderboard_plausibility_amber: {nrow(flags)} peer-relative amber ",
        "flag(s) (#719 Layer 1):"
      ),
      setNames(flag_msgs, rep("i", length(flag_msgs)))
    ))

    unacked <- flags[!is_ack, , drop = FALSE]
    if (nrow(unacked) > 0L) {
      if (isTRUE(enforce)) {
        msgs <- sprintf(
          "  %s / %s -- value = %s, peer median = %s, modified z = %s",
          unacked$strategy, unacked$metric, format(unacked$value, digits = 4),
          format(unacked$peer_median, digits = 4), format(unacked$modified_z, digits = 3)
        )
        cli::cli_abort(c(
          "x" = paste0(
            "{nrow(unacked)} peer-relative amber outlier(s) have no written ",
            "acknowledgement (#719 Layer 1, S30, HD_ENFORCE_PLAUSIBILITY_AMBER=1):"
          ),
          setNames(msgs, rep("i", length(msgs))),
          "i" = paste0(
            "Add a row to LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED (R/plan_qa_gates.R) ",
            "naming strategy, metric, and a written reason the outlier is genuine -- ",
            "or fix the underlying data if it is not. Per fail-loud-not-null.md, the ",
            "absence of a reason is what fails, not the outlier value itself."
          )
        ))
      } else {
        cli::cli_warn(c(
          "!" = paste0(
            "{nrow(unacked)} peer-relative amber outlier(s) have no written ",
            "acknowledgement (#719 Layer 1, S30) -- STAGED (report-only): set ",
            "HD_ENFORCE_PLAUSIBILITY_AMBER=1 to make this abort the pipeline."
          )
        ))
      }
    }
  }

  invisible(TRUE)
}


#' Assert Markov diagonal dominance: each state's persistence probability
#' exceeds a naive random baseline (S32, #838)
#'
#' A regime/vol-state classifier whose transition matrix is close to
#' uniform (each state persists no better than chance) is not detecting
#' persistence -- it is noise wearing a regime label. This asserts, for
#' every declared state with at least one observed transition FROM it
#' (`n_from > 0`), that its diagonal persistence probability
#' (`P(state_t+1 = i | state_t = i)`, from `hd_markov_transition()`)
#' exceeds the naive random baseline `1 / n_states` -- the persistence a
#' state would show if the next state were drawn uniformly at random,
#' independent of the current one.
#'
#' A state with `n_from == 0` (never observed as an origin -- e.g. an
#' extremely rare "hostile" regime in a short sample) is excluded from the
#' check rather than treated as a failure: `hd_markov_transition()` already
#' reports `NA` for such a row, and per `fail-loud-not-null.md` an
#' unobserved case is a distinct, disclosed condition, not silently folded
#' into either PASS or FAIL.
#'
#' @param state Character or factor vector, in time order -- the classified
#'   state series to check (e.g. `rsc_regime$regime`).
#' @param label Character scalar used in the `cli_abort()` message to name
#'   the series being checked. Defaults to `deparse(substitute(state))`.
#' @return `TRUE` invisibly on success.
#' @noRd
check_markov_diagonal_dominance <- function(state, label = deparse(substitute(state))) {
  mt <- hd_markov_transition(state)
  n_states <- length(mt$states)
  baseline <- 1 / n_states

  checkable <- mt$persistence[mt$persistence$n_from > 0L, , drop = FALSE]
  offenders <- checkable[
    is.na(checkable$p_stay) | checkable$p_stay <= baseline, , drop = FALSE
  ]

  if (nrow(offenders) > 0L) {
    msgs <- sprintf(
      "  %s -- p_stay = %s (baseline = %.3f, n_from = %d)",
      offenders$state,
      ifelse(is.na(offenders$p_stay), "NA", sprintf("%.3f", offenders$p_stay)),
      baseline, offenders$n_from
    )
    cli::cli_abort(c(
      "x" = paste0(
        "{nrow(offenders)} state(s) in ", label, " show no better persistence than a ",
        "1/{n_states} random baseline ({round(baseline, 3)}) -- the classifier is not ",
        "detecting real persistence for these state(s) (S32, #838):"
      ),
      setNames(msgs, rep("i", length(msgs)))
    ))
  }

  invisible(TRUE)
}


#' Declared overrides for the leverage-allocator detection-power gate (S31,
#' #626/#719 Layer 2 narrow slice)
#'
#' Per `.claude/rules/detection-power-required.md`'s allocation-gating rule:
#' "A strategy may not receive gross above 1.0x while
#' `detection_underpowered` is TRUE or NA." This is Layer 2's core rule from
#' #719 -- NOT the full provenance checklist (the remaining Layer 2 items
#' stay separately scoped). Empty by design at this gate's introduction: the
#' backstop LEVEL itself is provisional (#626 D1) and no override has been
#' reviewed against real leaderboard data yet. Schema: `strategy`, `reason`.
#' @noRd
LEVERAGE_GROSS_DETECTION_OVERRIDE <- tibble::tibble(
  strategy = character(0),
  reason   = character(0)
)

#' Assert no strategy receives allocator gross above 1.0x while its
#' detection-power verdict is underpowered or missing (S31, #626/#719 Layer
#' 2 narrow slice, detection-power-required.md)
#'
#' A strategy whose own sample cannot distinguish its Sharpe from zero
#' (`detection_underpowered == TRUE`) -- or whose verdict was never computed
#' at all (`NA`, which S20 already treats as a defect on the leaderboard
#' itself) -- must not be handed MORE than 1.0x gross by the allocator,
#' however the vol-normalised arithmetic alone would size it.
#' `detection_underpowered = NA` is deliberately treated the SAME as `TRUE`
#' here (`fail-loud-not-null.md`: an unknown verdict must not silently
#' permit what a known-bad verdict would forbid) -- distinct from S20's own
#' handling of NA, which requires every positive-Sharpe leaderboard row to
#' HAVE a verdict in the first place; this gate additionally refuses to
#' lever on the absence of one.
#'
#' `G_capped`, not `G_implied`, is the column checked: the backstop-capped
#' figure is what the allocator would actually assign. `G_implied` may
#' exceed 1.0x for a strategy the backstop itself brings back under it, and
#' that case is not an offence.
#'
#' @param allocator_gross Tibble -- the `leverage_allocator_gross` target
#'   (needs `strategy`, `G_capped`).
#' @param leaderboard Tibble -- the `leaderboard` target (needs `strategy`,
#'   `period`, `detection_underpowered`).
#' @param override_tbl Tibble with `strategy`, `reason` columns --
#'   `LEVERAGE_GROSS_DETECTION_OVERRIDE` above.
#' @return `TRUE` invisibly on success.
#' @noRd
check_leverage_gross_detection_gate <- function(allocator_gross, leaderboard,
                                                 override_tbl = LEVERAGE_GROSS_DETECTION_OVERRIDE) {
  required_alloc_cols <- c("strategy", "G_capped")
  missing_alloc <- setdiff(required_alloc_cols, names(allocator_gross))
  if (length(missing_alloc) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg allocator_gross} is missing required column{?s}: {.field {missing_alloc}}.",
      "i" = "check_leverage_gross_detection_gate() (S31) needs {.field {required_alloc_cols}} (see compute_allocator_gross())."
    ))
  }
  required_lb_cols <- c("strategy", "period", "detection_underpowered")
  missing_lb <- setdiff(required_lb_cols, names(leaderboard))
  if (length(missing_lb) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg leaderboard} is missing required column{?s}: {.field {missing_lb}}.",
      "i" = "check_leverage_gross_detection_gate() (S31) needs {.field {required_lb_cols}}."
    ))
  }
  if (!all(c("strategy", "reason") %in% names(override_tbl))) {
    cli::cli_abort(c(
      "x" = "{.arg override_tbl} is missing required column(s): strategy, reason.",
      "i" = "check_leverage_gross_detection_gate() (S31) requires LEVERAGE_GROSS_DETECTION_OVERRIDE's strategy, reason columns."
    ))
  }

  det_full <- leaderboard[leaderboard$period == "Full Period",
                           c("strategy", "detection_underpowered"), drop = FALSE]
  joined <- dplyr::left_join(allocator_gross, det_full, by = "strategy")

  # NA detection_underpowered is treated the same as TRUE -- see roxygen.
  blocked <- is.na(joined$detection_underpowered) | (joined$detection_underpowered %in% TRUE)

  offenders <- joined[
    !is.na(joined$G_capped) & joined$G_capped > 1.0 & blocked &
      !(joined$strategy %in% override_tbl$strategy),
    , drop = FALSE
  ]

  if (nrow(offenders) > 0L) {
    msgs <- sprintf(
      "  %s -- G_capped = %.2fx, detection_underpowered = %s",
      offenders$strategy, offenders$G_capped,
      ifelse(is.na(offenders$detection_underpowered), "NA (not computed)",
             as.character(offenders$detection_underpowered))
    )
    cli::cli_abort(c(
      "x" = paste0(
        "{nrow(offenders)} strategy/strategies would receive allocator gross ",
        "above 1.0x while detection-underpowered or unverified (#626/#719 ",
        "Layer 2, detection-power-required.md):"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "A strategy that cannot be distinguished from a zero Sharpe (or has ",
        "no verdict at all) must not be levered above 1.0x gross. Either fix ",
        "the underlying detection verdict, lower the strategy's allocator ",
        "input (leverage_gross_backstop / HD_LEVERAGE_GROSS_BACKSTOP), or add ",
        "a written row to LEVERAGE_GROSS_DETECTION_OVERRIDE (R/plan_qa_gates.R) ",
        "with an explicit reason."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert every composite (leg_count > 1) registry strategy has a
#' manufactured-Sharpe calibration annotation (S33, #839)
#'
#' Companion gate to S20 (`check_leaderboard_detection_power_values`,
#' #726) and S21 (`check_leaderboard_deflated_sharpe_coverage`) -- those
#' gate the trial-count / multiple-testing axis of Sharpe inflation
#' (`hd_strat_keff_vertox()`, `hd_deflated_sharpe()`,
#' `hd_detection_power()`). This gate is for the DISTINCT leg-blending
#' axis those do not cover (#839): a strategy blending `leg_count > 1`
#' correlated legs into one reported book manufactures additional Sharpe
#' via variance reduction, and neither S20 nor S21 would ever flag it,
#' because both operate at the strategy level, not the leg-within-a-book
#' level.
#'
#' Operates on the REGISTRY (`bt.strategy`/`bt.diagnostic`), not the
#' `leaderboard` target -- deliberately: this is a bounded first slice
#' (#839), and threading `leg_count` through the full leaderboard-building
#' pipeline (`R/plan_leaderboard.R`) and any dashboard table that renders
#' `leaderboard`'s columns is out of scope (per
#' `.claude/rules/dashboard-output-first.md`, this PR adds no new
#' dashboard-visible output). `hd_zero_alpha_calibration()` (packages/
#' historicaldata/R/zero_alpha_calibration.R) is the harness a caller
#' points at their own leg-blended book to produce the annotation this
#' gate looks for; recording it is via
#' `hd_diagnostic_record(con, run_uuid, tibble::tibble(diagnostic_name =
#' "leg_blend_manufactured_sharpe", value_num = <sharpe>))`.
#'
#' @param status Tibble with columns `strategy_id`, `leg_count`,
#'   `has_leg_calibration` -- the output of
#'   [historicaldata::hd_registry_leg_count_status()].
#' @return `TRUE` invisibly on success (including when `status` has zero
#'   rows -- no composite strategy registered yet is not a defect).
#' @noRd
check_registry_leg_count_calibration <- function(status) {
  required_cols <- c("strategy_id", "leg_count", "has_leg_calibration")
  missing_cols <- setdiff(required_cols, names(status))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg status} is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_registry_leg_count_calibration() (S33) requires strategy_id, ",
        "leg_count, has_leg_calibration -- the output of ",
        "hd_registry_leg_count_status()."
      )
    ))
  }

  if (nrow(status) == 0L) {
    return(invisible(TRUE))
  }

  bad <- !status$has_leg_calibration
  if (any(bad)) {
    idx <- which(bad)
    offenders <- sprintf(
      "  %s -- leg_count = %d",
      status$strategy_id[idx], status$leg_count[idx]
    )
    cli::cli_abort(c(
      "x" = paste0(
        length(idx), " composite (leg_count > 1) registry strateg",
        if (length(idx) == 1L) "y has" else "ies have",
        " no manufactured-Sharpe calibration annotation (#839):"
      ),
      setNames(offenders, rep("i", length(offenders))),
      "i" = paste0(
        "Record a 'leg_blend_manufactured_sharpe' diagnostic via ",
        "hd_diagnostic_record() -- see hd_zero_alpha_calibration() (#839)."
      )
    ))
  }

  invisible(TRUE)
}

#' Run S33 against the live registry, tolerating an absent registry file
#'
#' A fresh checkout (or `scripts/verify.sh` run without a prior full
#' `tar_make()`) has no `registry.duckdb` file yet -- that is a genuinely
#' not-yet-applicable state, not a defect, and per
#' `.claude/rules/checks-must-distinguish-unknown.md` it must be reported
#' as such (loudly, via `cli::cli_inform()`), not silently coerced into
#' either a pass or a fail. Once the registry exists (which most full
#' pipeline runs create via the many `hd_registry_init()` sentinel targets
#' across `R/plan_*.R`), this delegates straight to
#' [check_registry_leg_count_calibration()].
#'
#' @return `TRUE` invisibly.
#' @noRd
.run_qa_registry_leg_count_calibration <- function() {
  path <- hd_registry_path()
  if (!file.exists(path)) {
    cli::cli_inform(c(
      "i" = paste0(
        "qa_registry_leg_count_calibration: S33 skipped -- no registry file ",
        "at ", path, " yet (no strategies registered in this checkout/run)."
      )
    ))
    return(invisible(TRUE))
  }

  # Apply the idempotent schema migration first (#839): a registry file
  # written before leg_count existed would otherwise be read read-only with
  # a stale schema ("Binder Error: ... no column named leg_count").
  # hd_registry_init() is a no-op on an up-to-date file.
  hd_registry_init(path)

  con <- hd_registry_open(path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  status <- hd_registry_leg_count_status(con)
  check_registry_leg_count_calibration(status)
  invisible(TRUE)
}


#' Assert bdbb_tail_predict() never scores a return at or before window_end (S34, #868)
#'
#' Companion to the 4 look-ahead scanners (S1-S4) above, but targeted: those
#' pattern-match SOURCE CODE for forbidden constructs; this asserts a
#' RUNTIME property directly against the join bdbb_tail_predict()
#' (packages/historicaldata/R/bdbb.R) actually performs, via the
#' "bdbb_scored_windows" attribute it attaches to its return value. #868
#' found that join scoring the SAME bar that ends the rolling estimation
#' window (a same-clock, contemporaneous association), which no source-
#' pattern scanner could have caught -- the defect was in the JOIN KEY
#' choice, not in any of the 4 forbidden syntactic patterns S1-S4 look for.
#'
#' @param scored Tibble attached via
#'   attr(bdbb_tail_predict(...), "bdbb_scored_windows") -- columns
#'   window_end, next_time (POSIXct; NA when window_end is the last bar in
#'   the series -- not scoreable, not a violation).
#' @return TRUE invisibly on success (including when scored has zero
#'   scoreable rows -- nothing to score is not a defect).
#' @noRd
check_bdbb_no_lookahead <- function(scored) {
  required_cols <- c("window_end", "next_time")
  missing_cols <- setdiff(required_cols, names(scored))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg scored} is missing {length(missing_cols)} required column(s): {missing_cols}.",
      "i" = paste0(
        "check_bdbb_no_lookahead() (S34) requires window_end, next_time -- ",
        "the bdbb_scored_windows attribute attached by bdbb_tail_predict()."
      )
    ))
  }

  scoreable <- dplyr::filter(scored, !is.na(next_time))
  if (nrow(scoreable) == 0L) {
    return(invisible(TRUE))
  }

  bad <- scoreable$next_time <= scoreable$window_end
  if (any(bad)) {
    idx   <- which(bad)
    n_bad <- length(idx)
    cli::cli_abort(c(
      "x" = paste0(
        n_bad, " row", if (n_bad == 1L) "" else "s",
        " in bdbb_tail_predict() scored windows score a return at or ",
        "before window_end (#868 look-ahead bias):"
      ),
      "i" = paste0(
        "First offender: window_end = ", format(scoreable$window_end[idx[1]]),
        ", next_time = ", format(scoreable$next_time[idx[1]]), "."
      ),
      "i" = paste0(
        "The scored return must be strictly AFTER window_end -- see ",
        "bdbb_tail_predict() row-order lead() join (packages/",
        "historicaldata/R/bdbb.R)."
      )
    ))
  }

  invisible(TRUE)
}


#' Assert every mom_prepeak-gauntlet return-series recomputation charges the
#' same borrow cost as the published targets (S35, #800)
#'
#' #676 made the three PUBLISHED mom_prepeak/postpeak/12-2 targets borrow-
#' aware (`mom_prepeak_params$borrow_rate_annual`, #664/#665) but its own
#' commit message flagged that every OTHER `.mom_prepeak_compute_returns()`
#' caller was deliberately left at the function's zero default, INCLUDING
#' `R/plan_mom_prepeak_gauntlet.R` -- "the walk-forward gauntlet ... still
#' evaluates on the pre-#665 zero-borrow cost basis -- an apples-to-oranges
#' gap of the #624/#664 class, deliberately left for a separate decision
#' rather than silently widened in scope." The gauntlet RECOMPUTES the
#' mom_prepeak short-leg return series at different `n_quantiles` (WFC, B1),
#' on a random-peak null (B2), and on IS/OOS CPCV folds (B4) rather than
#' reusing the published `mom_prepeak_returns` target -- each of those
#' recomputations must charge the identical borrow rate, or the gauntlet's
#' verdicts (WFC pass/fail, null-dominance, PBO) are silently computed on an
#' easier cost basis than the strategy they are meant to validate
#' (fail-loud-not-null.md: an unstated behaviour difference between "the
#' strategy" and "the thing being gauntlet-tested" is exactly the defect
#' class that rule targets).
#'
#' Static source scan, same family as the S1-S4 look-ahead scanners above:
#' every `.mom_prepeak_compute_returns(` call site in the gauntlet file must
#' mention `borrow_rate_annual` within its call block, or carry the
#' `# zero-borrow-intentional` opt-out marker with a comment explaining why
#' that specific recomputation is exempt. The call block is found by
#' balancing parentheses across lines (comments stripped before counting),
#' NOT a fixed line window -- S2's fixed-window approach is too narrow once
#' an explanatory comment (like this fix's own #800 comments) sits inside
#' the call.
#'
#' @param file Absolute path to `R/plan_mom_prepeak_gauntlet.R` (or a
#'   fixture file, for testing).
#' @return `TRUE` invisibly on success.
#' @noRd
check_mom_prepeak_gauntlet_borrow_consistency <- function(file) {
  if (length(file) != 1L || !file.exists(file)) {
    cli::cli_abort(c(
      "x" = "check_mom_prepeak_gauntlet_borrow_consistency(): file not found.",
      "i" = "Got: {.val {file}}."
    ))
  }

  lines <- readLines(file, warn = FALSE)
  call_starts <- grep("\\.mom_prepeak_compute_returns\\s*\\(", lines)
  # Exclude commented-out call sites (docstrings/dead code) -- nothing
  # executes on those lines, so there is no cost basis to check.
  call_starts <- call_starts[!grepl("^\\s*#", lines[call_starts])]

  offenders <- purrr::map_dfr(call_starts, function(i) {
    # Walk forward from the call's opening paren, tracking paren balance on
    # the CODE portion of each line (comments stripped) until the call's
    # closing paren is reached. This reads a multi-line call -- including
    # one with interleaved explanatory comments -- as a single block,
    # rather than truncating it at an arbitrary fixed number of lines.
    depth <- 0L
    end   <- i
    for (j in seq(i, length(lines))) {
      code_only <- sub("#.*$", "", lines[j])
      n_open  <- length(regmatches(code_only, gregexpr("\\(", code_only))[[1]])
      n_close <- length(regmatches(code_only, gregexpr("\\)", code_only))[[1]])
      depth <- depth + n_open - n_close
      end <- j
      if (depth <= 0L) break
    }
    block_code  <- paste(sub("#.*$", "", lines[i:end]), collapse = " ")
    block_raw   <- paste(lines[i:end], collapse = " ")
    has_borrow  <- grepl("borrow_rate_annual", block_code)
    has_opt_out <- grepl("# zero-borrow-intentional", block_raw, fixed = TRUE)
    if (has_borrow || has_opt_out) return(NULL)
    tibble::tibble(file = file, line = i, code = trimws(lines[i]))
  })

  if (nrow(offenders) > 0L) {
    msgs <- .qa_cli_escape(purrr::pmap_chr(offenders, function(file, line, code) {
      sprintf("  %s:%d -- %s", basename(file), line, code)
    }))
    cli::cli_abort(c(
      "x" = paste0(
        nrow(offenders), " .mom_prepeak_compute_returns() call(s) in ",
        basename(file), " omit borrow_rate_annual (#800):"
      ),
      setNames(msgs, rep("i", length(msgs))),
      "i" = paste0(
        "Pass borrow_rate_annual = mom_prepeak_params$borrow_rate_annual ",
        "to match the published mom_prepeak/mom_postpeak/mom_combined ",
        "targets' cost basis (#665), or add a trailing ",
        "'# zero-borrow-intentional' comment explaining why this specific ",
        "recomputation is exempt."
      )
    ))
  }

  invisible(TRUE)
}

#' Half-width of the dense parameter neighbourhood checked by S39 (#849)
#'
#' Matches Bollinger's own stated practice exactly: "16, 17, 18, 19, 21, 22,
#' 23 and 24" around a chosen 20 is +/-4 integer steps -- 8 neighbours
#' total. See [HD_PARAM_NEIGHBOURHOOD_MIN_N] (packages/historicaldata/R/
#' param_neighbourhood.R) for the SEPARATE, looser indeterminate-vs-
#' computable floor (4) this half-width comfortably clears: a half-width of
#' 4 always produces exactly 8 neighbours, twice that floor.
#' @noRd
HD_S39_NEIGHBOURHOOD_HALF_WIDTH <- 4L

#' Strategies exempted from S39's hard-abort consequence, with a documented
#' reason (S39, #849)
#'
#' Empty by design, mirroring `METRICS_REGISTRY_ALL_NA_EXEMPT` / `LEADERBOARD_
#' PLAUSIBILITY_ACKNOWLEDGED`'s own empty-by-design rationale (see either's
#' roxygen above): add a strategy label here ONLY after a human has looked
#' at its actual neighbourhood verdict (`min_retention_ratio`, `cv`,
#' `reason`) printed by the gate and made an explicit, documented Class C
#' decision (`human-in-the-loop-decision-points.md`) to ship it anyway --
#' never to make a genuinely fragile parameter choice silently pass. This
#' is the escalation issue #849 item 2 asks for: a hard gate by default,
#' with room for an explicit human override rather than a `cli_warn()`
#' nobody reads.
#' @noRd
HD_S39_ACKNOWLEDGED_PEAKS <- character(0)

#' Compute OLMAR-1's dense window-neighbourhood Sharpe ratios (S39, #849)
#'
#' Re-runs `historicaldata::olmar_backtest()` at every window in the dense
#' neighbourhood around the production `window` (see `HD_S39_NEIGHBOURHOOD_
#' HALF_WIDTH`), using the SAME `epsilon`/`leverage`/`cost_bps`/`prices`
#' the production `olmar_portfolio` target uses (R/plan_olmar.R) -- only
#' `window` varies. Sharpe is computed the same way `olmar_metrics`
#' computes its "Full Period" row: `sharpe_ratio_rf()` (R/utils_metrics.R)
#' on the daily net returns joined to `daily_rf` by date. Cheap: 8 extra
#' backtests over the ~20-30 ticker OLMAR-1 universe, not a full pipeline
#' rebuild.
#'
#' @param prices `olmar_prices` target (wide price matrix, date + one
#'   column per ticker).
#' @param params `olmar_params` target (list with `window`, `epsilon`,
#'   `leverage`, `cost_bps`).
#' @param rf `daily_rf` target (tibble with `date`, `rf_ret`).
#' @param half_width Integer half-width of the neighbourhood. Default
#'   [HD_S39_NEIGHBOURHOOD_HALF_WIDTH].
#' @return Named numeric vector of Sharpe ratios, names = window values
#'   (as character), in ascending window order. `NA_real_` for a window
#'   with fewer than 20 valid joined observations (mirrors `olmar_metrics`'
#'   own `n < 20L` guard) -- surfaced, not silently dropped, so
#'   `hd_param_neighbourhood()`'s NA handling (`fail-loud-not-null.md`)
#'   sees it.
#' @noRd
compute_olmar_window_neighbourhood_sharpes <- function(
    prices, params, rf, half_width = HD_S39_NEIGHBOURHOOD_HALF_WIDTH) {

  windows <- (params$window - half_width):(params$window + half_width)

  sharpes <- vapply(windows, function(w) {
    port <- olmar_backtest(
      prices   = prices,
      window   = w,
      epsilon  = params$epsilon,
      leverage = params$leverage,
      cost_bps = params$cost_bps
    )
    port$date <- as.Date(port$date)
    joined <- dplyr::inner_join(port, rf, by = "date")
    keep   <- !is.na(joined$net_ret) & !is.na(joined$rf_ret)
    if (sum(keep) < 20L) return(NA_real_)
    sr <- sharpe_ratio_rf(joined$net_ret[keep], joined$rf_ret[keep],  # basis: total (OLMAR-1)
                           periods_per_year = 252L, na.rm = TRUE)
    sr$sharpe
  }, numeric(1L))

  names(sharpes) <- as.character(windows)
  sharpes
}

#' Assert (or report) a strategy's dense parameter neighbourhood is a
#' plateau, not a peak (S39, #849)
#'
#' Wraps `historicaldata::hd_param_neighbourhood()` with this repo's
#' abort/warn/inform consequence policy, per issue #849 item 2: a PEAK
#' verdict is a HARD ABORT by default (not the two-point sweep's
#' `cli_warn()`-only consequence) unless `strategy_label` is explicitly
#' listed in `HD_S39_ACKNOWLEDGED_PEAKS` with a written reason (Class C
#' human override, `human-in-the-loop-decision-points.md`). An
#' INDETERMINATE verdict is reported loudly via `cli_warn()` -- it is
#' explicitly NOT treated as a pass (`checks-must-distinguish-unknown.md`).
#' A PLATEAU verdict returns quietly; the caller (the `tar_target` command
#' block) is responsible for its own success `cli_inform()`, matching every
#' other gate in this file.
#'
#' @param windows Integer vector of the parameter values tested.
#' @param sharpes Numeric vector of the metric (Sharpe) at each `windows`
#'   entry, same length and order.
#' @param centre The production parameter value (must appear in `windows`).
#' @param strategy_label Character scalar identifying the strategy in
#'   messages and in `HD_S39_ACKNOWLEDGED_PEAKS` lookups.
#' @param acknowledged Character vector of acknowledged-peak strategy
#'   labels. Default [HD_S39_ACKNOWLEDGED_PEAKS].
#' @return The verdict list from `hd_param_neighbourhood()`, invisibly, on
#'   every non-aborting path (plateau, indeterminate, or acknowledged
#'   peak).
#' @noRd
check_param_neighbourhood <- function(windows, sharpes, centre, strategy_label,
                                       acknowledged = HD_S39_ACKNOWLEDGED_PEAKS) {

  verdict <- hd_param_neighbourhood(
    param_values = windows, metric_values = sharpes, centre = centre
  )

  if (identical(verdict$verdict, "peak") && !(strategy_label %in% acknowledged)) {
    cli::cli_abort(c(
      "x" = paste0(
        strategy_label, ": dense parameter-neighbourhood check found a PEAK, ",
        "not a plateau (reason: ", verdict$reason, ")."
      ),
      "i" = paste0(
        "Sharpe at centre=", verdict$centre, " is ", round(verdict$centre_metric, 3),
        "; min_retention_ratio=", round(verdict$min_retention_ratio, 3),
        " (floor ", verdict$min_retention, "); cv=", round(verdict$cv, 3),
        " (max ", verdict$max_cv, ") across ", verdict$n_neighbours, " neighbour(s)."
      ),
      "i" = paste0(
        "Per Bollinger's stated practice (#849, backtest-robustness.md): a ",
        "parameter whose dense neighbourhood does not behave broadly ",
        "similarly should be DISCARDED, not hand-tuned toward the best point."
      ),
      "i" = paste0(
        "To override with an explicit, documented human decision, add ",
        "\"", strategy_label, "\" to HD_S39_ACKNOWLEDGED_PEAKS (R/plan_qa_gates.R) ",
        "with a written reason -- see that constant's roxygen."
      )
    ))
  }

  if (identical(verdict$verdict, "peak")) {
    cli::cli_warn(c(
      "!" = paste0(
        strategy_label, ": dense parameter-neighbourhood check found a PEAK ",
        "(reason: ", verdict$reason, "), but is listed in HD_S39_ACKNOWLEDGED_PEAKS."
      ),
      "i" = paste0(
        "min_retention_ratio=", round(verdict$min_retention_ratio, 3),
        ", cv=", round(verdict$cv, 3), ". Acknowledged, not fixed -- see ",
        "HD_S39_ACKNOWLEDGED_PEAKS's roxygen for what an acknowledgement means."
      )
    ))
    return(invisible(verdict))
  }

  if (identical(verdict$verdict, "indeterminate")) {
    cli::cli_warn(c(
      "!" = paste0(
        strategy_label, ": dense parameter-neighbourhood check is ",
        "INDETERMINATE (", verdict$reason, ")."
      ),
      "i" = paste0(
        "This is NOT evidence the parameter is a plateau -- it means the ",
        "neighbourhood could not be assessed (checks-must-distinguish-",
        "unknown.md). n_neighbours=", verdict$n_neighbours, "."
      )
    ))
    return(invisible(verdict))
  }

  invisible(verdict)
}

#' Strategy-family trial-population registry for the search-funnel QA gate
#' (S38, #558 Gap G5)
#'
#' Maps each strategy family that currently has a multiverse/specification-
#' curve trial population -- R/plan_drif_v2.R's \code{drif_multiverse},
#' R/plan_avoid_worst_v2.R's \code{aw_multiverse} -- to the column names
#' \code{build_search_funnel_table()} needs from that family's tibble, plus
#' the annualisation factor its Sharpe column uses. This is what "where
#' trial populations are actually assembled" (#558 Gap G2's own wording)
#' resolves to today. A THIRD multiverse family added later (the pattern
#' #157/#490 Gap 2 generalised) registers a new entry here rather than
#' re-deriving the mapping ad hoc at the call site.
#'
#' \code{n_obs_col} is deliberately NOT always the same kind of count
#' across families -- see \code{drif_multiverse_trial_var}/
#' \code{aw_multiverse_trial_var}'s own comments (R/plan_drif_v2.R,
#' R/plan_avoid_worst_v2.R) for why DRIF uses \code{n_months} (one
#' rebalance IS one round of trades for that family) while Avoid Worst uses
#' \code{n_switches} (position-change count, since every spec there shares
#' one fixed-length OOS window regardless of how often it actually traded).
#'
#' @noRd
QA_SEARCH_FUNNEL_FAMILIES <- list(
  drif = list(
    sharpe_col = "oos_sharpe",
    n_obs_col  = "n_months",
    ann_factor = 12L
  ),
  avoid_worst = list(
    sharpe_col = "oos_sharpe",
    n_obs_col  = "n_switches",
    ann_factor = 252L
  )
)

#' Build the (tried -> min-trades-passed -> deflation-survivor) funnel table
#' for every registered strategy-family trial population (S38, #558 Gap G5)
#'
#' Issue #558 Gap G5: "so the search size behind every published Sharpe is
#' visible." Three stages, one row per family:
#' \enumerate{
#'   \item \strong{n_tried} -- how many specifications/variants the
#'     family's multiverse runner tried (\code{nrow()} of its trial table).
#'   \item \strong{n_min_trades_pass} -- how many of those survive
#'     \code{\link{hd_trial_sharpe_var}}'s \code{min_trades} screen (#558
#'     Gap G2) -- the trials that actually inform \code{trial_sharpe_var}.
#'   \item \strong{n_deflation_survivors} -- of the min-trades survivors,
#'     how many still test significant (one-sided, \code{alpha}) once
#'     deflated against the population's own \code{K}/\code{V} hurdle. See
#'     the "Deflation-survival approximation" section below -- this stage
#'     is a documented approximation, not an exact
#'     \code{\link{hd_deflated_sharpe}} call.
#' }
#'
#' @section Deflation-survival approximation:
#' \code{\link{hd_deflated_sharpe}}'s \code{var_sr} line needs RAW returns
#' to estimate the trial's own sample skewness/kurtosis (Lo, 2002). The
#' multiverse runners this gate reads (\code{drif_multiverse},
#' \code{aw_multiverse}) discard per-spec raw returns and keep only summary
#' \code{oos_sharpe}/observation-count columns, so this function cannot
#' call \code{\link{hd_deflated_sharpe}} directly. It instead substitutes
#' the SAME normal-returns simplification \code{\link{hd_detection_power}}
#' already uses for the identical reason ("no data exists yet from which to
#' estimate skew/kurtosis"):
#' \eqn{Var(SR_{period}) \approx (1 + SR_{period}^2/2) / T}, combined with
#' the exact \eqn{E[\max Z]} from \code{\link{hd_expected_max_normal}}
#' (\code{K = n_min_trades_pass} survivors) scaled by \eqn{\sqrt{V}}, with
#' \code{V = trial_sharpe_var} just computed by
#' \code{\link{hd_trial_sharpe_var}} on ANNUALISED Sharpes and converted to
#' the per-period statistic's units (\code{V / ann_factor}, #933). This is a diagnostic
#' approximation for funnel REPORTING ONLY -- it is not a substitute for a
#' real \code{\link{hd_deflated_sharpe}} call against raw returns, which is
#' left to a follow-up (#558 Gaps G3/G4).
#'
#' @param trial_tables Named list of trial-population tibbles, one per
#'   family, keyed by the SAME family names as \code{families}. Each
#'   tibble must have the columns that family's config in \code{families}
#'   names via \code{sharpe_col}/\code{n_obs_col}.
#' @param families Named list of per-family configs: \code{sharpe_col},
#'   \code{n_obs_col}, \code{ann_factor}. Default
#'   \code{QA_SEARCH_FUNNEL_FAMILIES}.
#' @param alpha Numeric scalar in `(0, 1)`. One-sided significance level
#'   for the deflation-survival stage. Default `0.05`, matching
#'   \code{\link{hd_deflated_sharpe}}'s own convention.
#'
#' @return Tibble, one row per family, columns: \code{family}, \code{n_tried},
#'   \code{n_min_trades_pass}, \code{n_deflation_survivors} (\code{NA_integer_}
#'   when fewer than 2 trials pass the min-trades screen -- a variance needs
#'   at least 2 points, per \code{\link{hd_trial_sharpe_var}}), \code{min_trades},
#'   \code{trial_sharpe_var}, \code{n_excluded_na}, \code{n_excluded_min_trades}.
#'
#' @noRd
build_search_funnel_table <- function(trial_tables,
                                       families = QA_SEARCH_FUNNEL_FAMILIES,
                                       alpha = 0.05) {
  if (length(families) == 0L) {
    cli::cli_abort(c(
      "x" = "QA_SEARCH_FUNNEL_FAMILIES (or the {.arg families} override) is empty.",
      "i" = "build_search_funnel_table() (S38) needs at least one registered strategy family."
    ))
  }
  missing_tables <- setdiff(names(families), names(trial_tables))
  if (length(missing_tables) > 0L) {
    cli::cli_abort(c(
      "x" = paste0(
        "{.arg trial_tables} is missing ", length(missing_tables),
        " registered famil", if (length(missing_tables) == 1L) "y" else "ies",
        ": ", paste(missing_tables, collapse = ", "), "."
      )
    ))
  }

  rows <- lapply(names(families), function(fam) {
    cfg    <- families[[fam]]
    tbl    <- trial_tables[[fam]]
    sharpe <- tbl[[cfg$sharpe_col]]
    n_obs  <- tbl[[cfg$n_obs_col]]

    v <- hd_trial_sharpe_var(sharpe = sharpe, n_obs = n_obs)
    n_tried           <- v$n_total
    n_min_trades_pass <- v$n_included

    n_deflation_survivors <- NA_integer_
    if (n_min_trades_pass >= 2L && is.finite(v$trial_sharpe_var) &&
        v$trial_sharpe_var > 0) {
      keep       <- v$included
      sr_annual  <- sharpe[keep]
      T_obs      <- n_obs[keep]
      ann_factor <- cfg$ann_factor
      K          <- n_min_trades_pass

      sr_period     <- sr_annual / sqrt(ann_factor)
      var_sr_period <- (1 + 0.5 * sr_period^2) / T_obs
      if (K > 1L) {
        # v$trial_sharpe_var is the variance of the ANNUALISED trial Sharpes,
        # but sr_period is per period: convert V to the statistic's units
        # (V / ann_factor) and scale E[max Z] by its sd (Bailey et al. 2014,
        # E[max SR] = sqrt(V) * E[max Z]). No extra 1/sqrt(T): V already is
        # the dispersion of the trials' estimated Sharpes (#933). E[max Z]
        # comes from the one shared exact helper (#931).
        e_max_sr <- hd_expected_max_normal(K) *
          sqrt(v$trial_sharpe_var / ann_factor)
      } else {
        e_max_sr <- 0
      }
      z_stat  <- (sr_period - e_max_sr) / sqrt(var_sr_period)
      p_value <- 1 - stats::pnorm(z_stat)
      n_deflation_survivors <- as.integer(sum(p_value < alpha, na.rm = TRUE))
    }

    tibble::tibble(
      family                = fam,
      n_tried               = n_tried,
      n_min_trades_pass     = n_min_trades_pass,
      n_deflation_survivors = n_deflation_survivors,
      min_trades            = v$min_trades,
      trial_sharpe_var      = v$trial_sharpe_var,
      n_excluded_na         = v$n_excluded_na,
      n_excluded_min_trades = v$n_excluded_min_trades
    )
  })

  dplyr::bind_rows(rows)
}

#' Assert the search funnel is internally consistent (S38, #558 Gap G5)
#'
#' Each stage must be no larger than the stage before it:
#' \code{n_deflation_survivors <= n_min_trades_pass <= n_tried}. A violation
#' means the funnel's own construction is broken (e.g. a screen that grew
#' the population instead of shrinking it) -- this is a defect in the
#' REPORTING, not a finding about any strategy, so it aborts rather than
#' silently reporting an impossible number.
#'
#' @param funnel Tibble as returned by \code{\link{build_search_funnel_table}}.
#' @return `TRUE` invisibly on success.
#' @noRd
check_search_funnel <- function(funnel) {
  if (nrow(funnel) == 0L) {
    cli::cli_abort(c(
      "x" = "check_search_funnel() (S38) received a zero-row funnel table.",
      "i" = "build_search_funnel_table() already aborts on an empty families registry -- this should be unreachable."
    ))
  }

  bad <- funnel$n_min_trades_pass > funnel$n_tried |
    (!is.na(funnel$n_deflation_survivors) &
       funnel$n_deflation_survivors > funnel$n_min_trades_pass)

  if (any(bad)) {
    offenders <- funnel$family[bad]
    cli::cli_abort(c(
      "x" = paste0(
        "Internally inconsistent search funnel for famil",
        if (length(offenders) == 1L) "y" else "ies", ": ",
        paste(offenders, collapse = ", "), "."
      ),
      "i" = "Each stage must be <= the stage before it (tried >= min-trades-pass >= deflation-survivors)."
    ))
  }

  invisible(TRUE)
}

#' Walk-forward strategies verified PASS-by-construction for the selection-
#' before-OOS gate (S41, #910 item 1)
#'
#' "From Alpha Signals to Portfolio" (#910)'s single most important rule:
#' a feature/factor/parameter set must be selected on data that STRICTLY
#' PREDATES the first out-of-sample bar. A walk-forward refit that re-selects
#' at every step using only data before that step's own OOS bar satisfies
#' this by construction -- there is no fixed "selection cutoff date" to
#' compare against a fixed "first OOS date" because the cutoff moves with
#' every refit and is, by the loop's own construction, always one step
#' behind the bar it predicts.
#'
#' Each row below is verified by READING the cited training-window
#' construction, not by re-executing it inside this gate: every citation
#' shows a `train <- filter(ym/date < <the value being predicted>)` (or the
#' `months[1:(m_idx - 1)]` equivalent) immediately followed by
#' `test <- filter(ym/date == <that same value>)`. Re-deriving this
#' generically from the live store (e.g. by re-running each walk-forward
#' loop and checking every step's date arithmetic) is not attempted here --
#' #910 item 1 itself frames the requirement as "knowable from the code/store",
#' and a walk-forward loop's strict-precedence property is a structural fact
#' about its code, not a data-dependent one. If a future edit to any of the
#' cited files changes the training-window construction, this registry's
#' PASS verdict becomes stale until a human updates it -- there is no
#' automated re-verification of the code shape itself, only of the
#' single-shot cutoff/first-OOS DATES for the strategies in
#' \code{single_shot} passed to \code{\link{build_selection_before_oos_table}}.
#' @noRd
SELECTION_WALK_FORWARD_REGISTRY <- tibble::tibble(
  strategy = c(
    "DRIF factor rotation (drif_signal)",
    "DRIF multiverse (drif_multiverse, 16 specs)",
    "DRIF stock-level (stk_drif_signal)",
    "ETF replication elastic-net signal (etf_a_signal)",
    "Avoid Worst walk-forward VIX threshold (aw_walkforward)",
    "LTR cross-sectional momentum XGBoost (scripts/compute_ltr_model.R, offline precompute)"
  ),
  evidence = c(
    "R/plan_drif.R:143-148 -- train_months <- months[1:(m_idx - 1)]; test <- filter(ym == m)",
    "R/plan_drif_v2.R:83-90 -- train_yms <- months[seq_len(m_idx - 1L)]; test <- filter(ym == m)",
    "R/plan_stock_backtest.R:1210-1213 -- train_months <- months[1:(m_idx - 1)]; test <- filter(ym == m)",
    "R/plan_etf_replication.R:144-147 -- train <- filter(ym %in% months[1:(m_idx - 1)]); test <- filter(ym == m)",
    "R/plan_avoid_worst.R:848-850 -- train <- filter(date < paste0(yr, \"-01-01\")); test <- filter(date in [yr-01-01, (yr+1)-01-01))",
    "scripts/compute_ltr_model.R:77-79 -- train_cutoff <- paste0(yr, \"-01\"); train_data <- filter(ym < train_cutoff); predicts months in year yr. Runs OUTSIDE targets (offline precompute, not re-verified by tar_make) -- see check_selection_before_oos()'s roxygen note on this residual provenance gap."
  )
)

#' Strategies exempted from S41's hard-abort consequence, with a documented
#' reason (S41, #910)
#'
#' Empty by design, mirroring \code{HD_S39_ACKNOWLEDGED_PEAKS}'s own
#' empty-by-design rationale (see that constant's roxygen above): add a
#' strategy label here ONLY after a human has looked at its actual verdict
#' and detail (printed by \code{\link{check_selection_before_oos}}) and made
#' an explicit, documented Class C decision
#' (\code{human-in-the-loop-decision-points.md}) to ship it anyway.
#' @noRd
SELECTION_BEFORE_OOS_ACKNOWLEDGED <- character(0)

#' Build the selection-before-OOS verdict table (S41, #910 item 1)
#'
#' Combines two evidence sources into one three-state verdict table:
#' \enumerate{
#'   \item \strong{Walk-forward strategies} (\code{walk_forward}, default
#'     \code{\link{SELECTION_WALK_FORWARD_REGISTRY}}): PASS by construction --
#'     see that constant's roxygen for why these are verified via static
#'     code citation rather than live re-computation.
#'   \item \strong{Single-shot strategies} (\code{single_shot}): a caller-
#'     supplied tibble of strategies that select ONCE from data (not
#'     re-selected at every step), each with a LIVE
#'     \code{cutoff_date}/\code{first_oos_date} pair read from the current
#'     store by the calling target.
#' }
#'
#' Verdict logic per checks-must-distinguish-unknown.md's three-state
#' discipline -- INDETERMINATE is NEVER folded into PASS:
#' \itemize{
#'   \item \code{cutoff_date} or \code{first_oos_date} is \code{NA} ->
#'     \strong{INDETERMINATE} (the cutoff could not be established at all).
#'   \item \code{cutoff_date < first_oos_date} -> \strong{PASS} (selection
#'     strictly predates the first OOS bar).
#'   \item otherwise -> \strong{FAIL} (selection used data at or after the
#'     first OOS bar -- the article's "full-sample selection trap", #910).
#' }
#'
#' @param single_shot Tibble with columns \code{strategy} (character),
#'   \code{cutoff_date} (Date or \code{NA}), \code{first_oos_date} (Date or
#'   \code{NA}), \code{evidence} (character).
#' @param walk_forward Tibble as \code{\link{SELECTION_WALK_FORWARD_REGISTRY}}.
#' @return Tibble: \code{strategy}, \code{mechanism}
#'   (\code{"walk_forward"}|\code{"single_shot"}), \code{verdict}
#'   (\code{"PASS"}|\code{"FAIL"}|\code{"INDETERMINATE"}), \code{detail}
#'   (character, includes the evidence citation and the compared dates).
#' @noRd
build_selection_before_oos_table <- function(
    single_shot, walk_forward = SELECTION_WALK_FORWARD_REGISTRY) {

  if (!all(c("strategy", "evidence") %in% names(walk_forward)) ||
      nrow(walk_forward) == 0L) {
    cli::cli_abort(c(
      "x" = "SELECTION_WALK_FORWARD_REGISTRY (or the {.arg walk_forward} override) is empty or malformed.",
      "i" = "build_selection_before_oos_table() (S41) needs at least one registered walk-forward strategy."
    ))
  }
  if (!all(c("strategy", "cutoff_date", "first_oos_date", "evidence") %in% names(single_shot))) {
    cli::cli_abort(c(
      "x" = "{.arg single_shot} is missing required column(s): strategy, cutoff_date, first_oos_date, evidence.",
      "i" = "build_selection_before_oos_table() (S41, #910 item 1)."
    ))
  }

  wf_rows <- tibble::tibble(
    strategy  = walk_forward$strategy,
    mechanism = "walk_forward",
    verdict   = "PASS",
    detail    = paste0(
      "Walk-forward: each refit trains only on data strictly before the ",
      "step's own OOS bar, verified from source (", walk_forward$evidence, ")."
    )
  )

  n <- nrow(single_shot)
  ss_verdict <- character(n)
  for (i in seq_len(n)) {
    cd <- single_shot$cutoff_date[[i]]
    fo <- single_shot$first_oos_date[[i]]
    ss_verdict[i] <- if (is.na(cd) || is.na(fo)) {
      "INDETERMINATE"
    } else if (cd < fo) {
      "PASS"
    } else {
      "FAIL"
    }
  }

  ss_rows <- tibble::tibble(
    strategy  = single_shot$strategy,
    mechanism = "single_shot",
    verdict   = ss_verdict,
    detail    = paste0(
      single_shot$evidence,
      " [selection_cutoff=", ifelse(is.na(single_shot$cutoff_date), "NA",
                                     as.character(single_shot$cutoff_date)),
      ", first_oos=", ifelse(is.na(single_shot$first_oos_date), "NA",
                              as.character(single_shot$first_oos_date)), "]."
    )
  )

  dplyr::bind_rows(wf_rows, ss_rows)
}

#' Assert (or report) selection-before-OOS status for every registered
#' strategy (S41, #910 item 1)
#'
#' STAGED, report-only by default (mirrors S30's
#' \code{HD_ENFORCE_PLAUSIBILITY_AMBER} precedent, see
#' \code{check_leaderboard_plausibility_amber()}'s roxygen above): this is
#' the FIRST run of this gate against the real pipeline, and #910's CMR
#' finding (a genuine full-sample selection trap -- see the
#' \code{qa_selection_before_oos} target's own comment) is a design decision
#' that needs human review before it hard-aborts \code{main} for every
#' contributor. A FAIL or INDETERMINATE verdict is ALWAYS reported loudly via
#' \code{cli_warn()} (STAGED) or \code{cli_abort()} (enforced) -- never
#' silently folded into a passing build (checks-must-distinguish-unknown.md).
#' Set \code{HD_ENFORCE_SELECTION_BEFORE_OOS=1} to escalate to a hard abort
#' once the flagged strategies have been triaged.
#'
#' @param verdict_tbl Tibble as returned by
#'   \code{\link{build_selection_before_oos_table}}.
#' @param acknowledged Character vector of strategy labels with a written
#'   human override. Default \code{\link{SELECTION_BEFORE_OOS_ACKNOWLEDGED}}.
#' @param enforce Logical. Default reads \code{HD_ENFORCE_SELECTION_BEFORE_OOS}.
#' @return \code{verdict_tbl}, invisibly, on every non-aborting path.
#' @noRd
check_selection_before_oos <- function(
    verdict_tbl, acknowledged = SELECTION_BEFORE_OOS_ACKNOWLEDGED,
    enforce = Sys.getenv("HD_ENFORCE_SELECTION_BEFORE_OOS", "0") == "1") {

  if (nrow(verdict_tbl) == 0L) {
    cli::cli_abort(c(
      "x" = "check_selection_before_oos() (S41) received a zero-row verdict table.",
      "i" = "build_selection_before_oos_table() already aborts on an empty registry -- this should be unreachable."
    ))
  }

  msgs <- .qa_cli_escape(sprintf("  %s [%s] -- %s: %s",
                  verdict_tbl$strategy, verdict_tbl$mechanism,
                  verdict_tbl$verdict, verdict_tbl$detail))
  cli::cli_inform(c(
    "i" = paste0(
      "qa_selection_before_oos: ", nrow(verdict_tbl), " strategy/mechanism ",
      "row(s) checked (S41, #910 item 1):"
    ),
    stats::setNames(msgs, rep("i", length(msgs)))
  ))

  bad <- verdict_tbl[verdict_tbl$verdict %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad <- bad[!(bad$strategy %in% acknowledged), , drop = FALSE]

  if (nrow(bad) > 0L) {
    bad_msgs <- .qa_cli_escape(sprintf("  %s -- %s: %s", bad$strategy, bad$verdict, bad$detail))
    if (isTRUE(enforce)) {
      cli::cli_abort(c(
        "x" = paste0(
          nrow(bad), " strategy/mechanism row(s) FAILED or are INDETERMINATE ",
          "on the selection-before-OOS gate (S41, #910 item 1, ",
          "HD_ENFORCE_SELECTION_BEFORE_OOS=1):"
        ),
        stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
        "i" = paste0(
          "A selection procedure must use only data strictly before the ",
          "first OOS bar (look-ahead-bias-prevention.md, #910). FAIL means ",
          "it did not; INDETERMINATE means the cutoff/first-OOS date could ",
          "not be established -- never treated as a pass ",
          "(checks-must-distinguish-unknown.md). Fix the underlying ",
          "selection, or add the strategy to ",
          "SELECTION_BEFORE_OOS_ACKNOWLEDGED (R/plan_qa_gates.R) with a ",
          "written reason after an explicit human review."
        )
      ))
    } else {
      cli::cli_warn(c(
        "!" = paste0(
          nrow(bad), " strategy/mechanism row(s) FAILED or are INDETERMINATE ",
          "on the selection-before-OOS gate (S41, #910 item 1) -- STAGED ",
          "(report-only): set HD_ENFORCE_SELECTION_BEFORE_OOS=1 to make ",
          "this abort the pipeline."
        ),
        stats::setNames(bad_msgs, rep("i", length(bad_msgs)))
      ))
    }
  }

  invisible(verdict_tbl)
}

#' Registry of leaderboard strategies whose row must trace to a specific,
#' named return-series target, plus the decoy series a mis-wiring would
#' silently fall back to (S42, Refs #813)
#'
#' One entry today: "Avoid Worst" (#813 -- the leaderboard's Avoid Worst row
#' was, for a period, sourced from `aw_metrics`' "Remove 10 Worst" hindsight
#' scenario -- plain SPY buy-and-hold with its worst 10 days deleted after
#' the fact -- rather than from `aw_practical_backtest`'s `ret_strategy`,
#' the VIX-triggered protection strategy's own returns; #813 itself fixed
#' only the bt.* registry writer, `.avoid_worst_register_runs()`, not the
#' leaderboard assembly).
#'
#' @section Why a scoped registry, not a fully generic mechanism:
#' A fully generic version -- every leaderboard row declares its own source
#' target, and this gate recomputes it automatically for all ~18 strategies
#' -- would need a source-target column threaded through every `.norm_*()`
#' helper in `R/plan_leaderboard.R` (`.norm_ltr()`, `.norm_olmar()`,
#' `.norm_tom()`, `.norm_cmr()`, `.norm_rsc()`, `.norm_mom_sibling()`,
#' `.norm_mf()`, `.norm_value()`, and the 6 direct `add_meta()` calls with
#' no `.norm_*()` at all) -- a materially larger schema change than this
#' fix's scope. This registry is instead extensible one entry at a time:
#' add a row here, plus the matching recompute branch in
#' `build_leaderboard_traceability_table()`.
#' @noRd
S42_TRACEABILITY_REGISTRY <- c("Avoid Worst")

#' Build the S42 verdict table: does the leaderboard's Avoid Worst Full
#' Period row trace to the strategy's OWN return series? (Refs #813)
#'
#' Recomputes Avoid Worst's Full Period sharpe/cagr directly from
#' `aw_practical_backtest$ret_strategy` via `.aw_strategy_period_metrics()`
#' (R/plan_avoid_worst.R) -- the SAME helper both the `aw_strategy_metrics`
#' target (leaderboard source) and `.avoid_worst_register_runs()` (registry
#' writer) call -- and compares the result against the value the
#' leaderboard actually publishes. Also compares against `aw_metrics`'
#' "Remove 10 Worst" / "Full Period" row -- the decoy series #813's bug
#' silently fell back to -- so a future re-wiring mistake that lands on
#' that scenario again is caught even if, by coincidence, it were ever
#' numerically close to the correct value.
#'
#' @param leaderboard Tibble from the `leaderboard` target.
#' @param aw_practical_backtest Tibble from the `aw_practical_backtest`
#'   target (the VIX-timed strategy's own returns).
#' @param aw_daily_rf Tibble from the `aw_daily_rf` target (date, rf_ret).
#' @param aw_metrics Tibble from the `aw_metrics` target (the decoy source
#'   -- SPY buy-and-hold hindsight scenarios).
#' @param tol Numeric. Absolute tolerance for the sharpe/cagr match
#'   (default 0.02, matching S17's coherence-gate tolerance derivation --
#'   see `check_leaderboard_sharpe_coherence()`'s roxygen "Tolerance"
#'   section -- both compare a rounded, published figure against a
#'   recomputed one).
#' @return Tibble: strategy, metric, published, recomputed, decoy, verdict
#'   ("PASS"/"FAIL").
#' @noRd
build_leaderboard_traceability_table <- function(leaderboard, aw_practical_backtest,
                                                  aw_daily_rf, aw_metrics,
                                                  tol = 0.02) {
  d    <- aw_practical_backtest
  dts  <- as.Date(d$date)
  ret  <- d$ret_strategy
  keep <- !is.na(ret) & !is.na(dts)

  recomputed <- .aw_strategy_period_metrics(dts[keep], ret[keep], aw_daily_rf, "Full Period")
  if (is.null(recomputed)) {
    cli::cli_abort(c(
      "x" = "build_leaderboard_traceability_table() (S42): could not recompute Avoid Worst's Full Period metrics from aw_practical_backtest.",
      "i" = "aw_practical_backtest$ret_strategy has fewer than 20 non-NA observations -- check upstream targets (Refs #813)."
    ))
  }

  published <- leaderboard[leaderboard$strategy == "Avoid Worst" &
                              leaderboard$period == "Full Period", , drop = FALSE]
  if (nrow(published) != 1L) {
    cli::cli_abort(c(
      "x" = "build_leaderboard_traceability_table() (S42): expected exactly one Avoid Worst / Full Period leaderboard row, found {nrow(published)}.",
      "i" = "Check R/plan_leaderboard.R's .norm_aw() / aw_strategy_metrics wiring (Refs #813)."
    ))
  }

  decoy <- aw_metrics[aw_metrics$scenario == "Remove 10 Worst" &
                         aw_metrics$period == "Full Period", , drop = FALSE]
  if (nrow(decoy) != 1L) {
    cli::cli_abort(c(
      "x" = "build_leaderboard_traceability_table() (S42): expected exactly one aw_metrics 'Remove 10 Worst' / Full Period row, found {nrow(decoy)}.",
      "i" = "Check R/plan_avoid_worst.R's aw_metrics target (Refs #813)."
    ))
  }

  tbl <- tibble::tibble(
    strategy   = "Avoid Worst",
    metric     = c("sharpe", "cagr"),
    published  = c(published$sharpe, published$cagr),
    recomputed = c(recomputed$sharpe, recomputed$cagr / 100),
    decoy      = c(decoy$sharpe, decoy$cagr / 100)
  )
  tbl$matches_recomputed <- abs(tbl$published - tbl$recomputed) < tol
  tbl$matches_decoy      <- abs(tbl$published - tbl$decoy) < tol
  tbl$verdict <- ifelse(tbl$matches_recomputed & !tbl$matches_decoy, "PASS", "FAIL")
  tbl
}

#' Abort if any S42 leaderboard-traceability row is not PASS (Refs #813)
#'
#' @param verdict_tbl Output of `build_leaderboard_traceability_table()`.
#' @return Invisibly, `verdict_tbl`.
#' @noRd
check_leaderboard_strategy_traceability <- function(verdict_tbl) {
  required_cols <- c("strategy", "metric", "published", "recomputed", "decoy", "verdict")
  missing_cols <- setdiff(required_cols, names(verdict_tbl))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "check_leaderboard_strategy_traceability() (S42) received a table missing {length(missing_cols)} required column{?s}: {.field {missing_cols}}.",
      "i" = "Expected the output of build_leaderboard_traceability_table()."
    ))
  }

  bad <- verdict_tbl[verdict_tbl$verdict != "PASS", , drop = FALSE]
  if (nrow(bad) > 0L) {
    decoy_hit <- abs(bad$published - bad$decoy) < 0.02
    detail <- .qa_cli_escape(sprintf(
      "  %s / %s -- published=%.4f, recomputed=%.4f, decoy=%.4f%s",
      bad$strategy, bad$metric, bad$published, bad$recomputed, bad$decoy,
      ifelse(decoy_hit, " (MATCHES THE DECOY -- #813 regression)", "")
    ))
    cli::cli_abort(c(
      "x" = "qa_leaderboard_strategy_traceability (S42): {nrow(bad)} leaderboard metric{?s} failed to trace to the strategy's own return series.",
      stats::setNames(detail, rep("i", length(detail))),
      "i" = paste0(
        "Refs #813 -- a leaderboard strategy row must be computed from that ",
        "strategy's own tradeable return series, never from another ",
        "target's illustrative/hindsight scenario."
      )
    ))
  }
  invisible(verdict_tbl)
}

# ---- S43 / S44: DSR path vs leaderboard consistency (Refs #937, #919) ------

#' Leaderboard strategies with NO strat_deflated_sharpe row, by design
#'
#' PSO Optimal is a linear combination of the other strategies' series, so a
#' deflated Sharpe for it would be circular (documented at
#' STRAT_RETURNS_WIDE_CODES in R/plan_strategy_correlation.R). It has no DSR
#' row, hence no \code{dsr_pvalue} and no \code{T_obs}: for S43/S44 it is
#' EXCLUDED (and the exclusion is a visible argument, not a silent NA pass).
#' @noRd
QA_DSR_EXCLUDED_STRATEGIES <- c("PSO Optimal")

#' S43 allow-list: strategies whose DSR \code{T_obs} legitimately differs
#' from the leaderboard Full-Period \code{months}
#'
#' Derived from a read-only simulation against the rebuilt store (2026-10-08):
#' with Stock MAX / Factor MAX / Factor DRIF sourced from their own series, 12
#' of 17 strategies matched EXACTLY (tolerance 0) and 5 did not; since #937
#' only the TOTAL-basis row (Avoid Worst) remains. Every
#' entry states why and carries a relative bound (|T_obs - months| / months),
#' so drift BEYOND the observed offset still FAILs; an entry whose strategy
#' now matches exactly is reported as STALE.
#' @noRd
S43_DSR_WINDOW_ALLOWLIST <- tibble::tibble(
  strategy = c("Avoid Worst"),
  max_rel_diff = c(0.005),
  reason = c(
    "TOTAL-basis row: strat_deflated_sharpe drops observations with no matching rf (29 of 8353 on 2026-10-08, warned in-target); the leaderboard months counts all of them. Offset -29 (0.35%)."
  )
)
# Mom Pre-Peak / Mom Post-Peak / Mom 12-2 / CMR were allow-listed here
# (+1 month, +53 days) until #937: the leaderboard path trimmed their trailing
# rows for lack of an rf that an EXCESS-basis strategy never uses. They are
# no longer trimmed (.join_rf_series(basis_strategy=)), so they must now match
# T_obs exactly -- no exemption.

.s43_check_allowlist <- function(allowlist) {
  req <- c("strategy", "max_rel_diff", "reason")
  miss <- setdiff(req, names(allowlist))
  if (length(miss) > 0L) {
    cli::cli_abort(c(
      "x" = "S43 allow-list is missing required column{?s}: {.field {miss}}.",
      "i" = "Every entry needs strategy, max_rel_diff and a written reason."
    ))
  }
  blank <- is.na(allowlist$reason) | !nzchar(trimws(allowlist$reason))
  if (any(blank)) {
    cli::cli_abort(c(
      "x" = "S43 allow-list entr{?y/ies} without a written reason: {.val {allowlist$strategy[blank]}}.",
      "i" = "An exemption without a reason is indistinguishable from an oversight (Refs #937)."
    ))
  }
  invisible(allowlist)
}

#' S43: per-strategy comparison of the DSR path's T_obs with the leaderboard
#' Full-Period months (Refs #937)
#'
#' @param leaderboard Tibble with \code{strategy}, \code{period}, \code{months}.
#' @param dsr \code{strat_deflated_sharpe}: \code{strategy}, \code{T_obs}.
#' @param allowlist See \code{S43_DSR_WINDOW_ALLOWLIST}.
#' @param excluded Strategies with no DSR row by design.
#' @param tol_abs Absolute tolerance on |T_obs - months| for a plain PASS.
#'   Default 0: 12 of 17 strategies match exactly, so no slack is needed and
#'   any new offset is visible.
#' @return Tibble: strategy, months, T_obs, diff, verdict (PASS,
#'   PASS_ALLOWLISTED, FAIL, INDETERMINATE), detail.
#' @noRd
build_dsr_coverage_table <- function(leaderboard, dsr,
                                     allowlist = S43_DSR_WINDOW_ALLOWLIST,
                                     excluded = QA_DSR_EXCLUDED_STRATEGIES,
                                     tol_abs = 0) {
  .s43_check_allowlist(allowlist)
  need_lb  <- setdiff(c("strategy", "period", "months"), names(leaderboard))
  need_dsr <- setdiff(c("strategy", "T_obs"), names(dsr))
  if (length(need_lb) > 0L || length(need_dsr) > 0L) {
    cli::cli_abort(c(
      "x" = "build_dsr_coverage_table() (S43): input is missing required column(s).",
      "i" = "leaderboard needs strategy/period/months (missing: {paste(need_lb, collapse = ', ')}); strat_deflated_sharpe needs strategy/T_obs (missing: {paste(need_dsr, collapse = ', ')})."
    ))
  }

  fp  <- leaderboard[leaderboard$period %in% "Full Period" &
                       !(leaderboard$strategy %in% excluded), , drop = FALSE]
  dsr <- dsr[!(dsr$strategy %in% excluded), , drop = FALSE]
  strategies <- unique(c(fp$strategy, dsr$strategy))

  rows <- lapply(strategies, function(s) {
    n_lb  <- sum(fp$strategy == s)
    n_dsr <- sum(dsr$strategy == s)
    months <- if (n_lb == 1L) as.numeric(fp$months[fp$strategy == s]) else NA_real_
    t_obs  <- if (n_dsr == 1L) as.numeric(dsr$T_obs[dsr$strategy == s]) else NA_real_
    out <- function(verdict, detail) {
      tibble::tibble(strategy = s, months = months, T_obs = t_obs,
                     diff = t_obs - months, verdict = verdict, detail = detail)
    }
    if (n_lb == 0L)  return(out("INDETERMINATE", "missing_in_leaderboard: no Full Period row for this strategy"))
    if (n_dsr == 0L) return(out("INDETERMINATE", "missing_in_dsr: no strat_deflated_sharpe row for this strategy"))
    if (n_lb > 1L || n_dsr > 1L) return(out("INDETERMINATE", "duplicate: more than one row for this strategy"))
    if (is.na(months) || is.na(t_obs)) return(out("INDETERMINATE", "na_value: months or T_obs is NA"))
    d <- t_obs - months
    if (abs(d) <= tol_abs) return(out("PASS", "T_obs equals leaderboard months"))
    al <- allowlist[allowlist$strategy == s, , drop = FALSE]
    if (nrow(al) == 1L && abs(d) / months <= al$max_rel_diff) {
      return(out("PASS_ALLOWLISTED", sprintf("offset %+g (%.2f%%) within allow-list bound %.2f%%: %s",
                                             d, 100 * abs(d) / months, 100 * al$max_rel_diff, al$reason)))
    }
    out("FAIL", sprintf("DSR path scored %g observations, leaderboard row %g (offset %+g)", t_obs, months, d))
  })
  if (length(rows) == 0L) {
    return(tibble::tibble(strategy = character(0), months = numeric(0), T_obs = numeric(0),
                          diff = numeric(0), verdict = character(0), detail = character(0)))
  }
  dplyr::bind_rows(rows)
}

#' S43: abort unless every strategy's DSR window matches its leaderboard row
#'
#' Three outcomes, never collapsed: FAIL (counts differ beyond tolerance /
#' allow-list), INDETERMINATE (a count or a row is missing, or nothing was
#' examined) and PASS. FAIL aborts with class \code{qa_s43_fail}; with no FAIL
#' but any INDETERMINATE, abort with class \code{qa_s43_indeterminate}.
#'
#' @param verdict_tbl Output of \code{build_dsr_coverage_table()}.
#' @param allowlist Same allow-list given to the builder (for stale detection).
#' @return \code{verdict_tbl} with attribute \code{summary} (named integer:
#'   pass, fail, indeterminate, examined, stale).
#' @noRd
check_dsr_coverage <- function(verdict_tbl, allowlist = S43_DSR_WINDOW_ALLOWLIST) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v %in% c("PASS", "PASS_ALLOWLISTED"))
  n_fail <- sum(v == "FAIL")
  n_ind  <- sum(v == "INDETERMINATE")
  stale  <- allowlist$strategy[vapply(allowlist$strategy, function(s) {
    !any(verdict_tbl$strategy == s & verdict_tbl$verdict %in% c("PASS_ALLOWLISTED", "FAIL", "INDETERMINATE"))
  }, logical(1))]
  summary <- c(pass = n_pass, fail = n_fail, indeterminate = n_ind,
               examined = n_pass + n_fail, stale = length(stale))
  summary <- vapply(summary, as.integer, integer(1))

  if (length(stale) > 0L && nrow(verdict_tbl) > 0L) {
    cli::cli_warn(c(
      "!" = "S43: {length(stale)} stale allow-list entr{?y/ies} (no offset any more, or strategy absent): {.val {stale}}.",
      "i" = "Remove the stale entries from S43_DSR_WINDOW_ALLOWLIST (R/plan_qa_gates.R)."
    ))
  }

  head_line <- sprintf("%d fail, %d indeterminate, %d pass of %d row(s)", n_fail, n_ind, n_pass, nrow(verdict_tbl))
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s -- %s: %s", bad$strategy, bad$verdict, bad$detail))

  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_dsr_window_coverage (S43) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "strat_deflated_sharpe must score each strategy over the SAME observations as its leaderboard Full-Period row (Refs #937, #919)."
    ), class = "qa_s43_fail")
  }
  if (nrow(verdict_tbl) == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_dsr_window_coverage (S43) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = if (nrow(verdict_tbl) == 0L) "Zero rows were examined -- a gate that checked nothing cannot report a pass." else
        "A row or count could not be compared; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s43_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

#' S44: compare 1 - dsr_pvalue with prob_sharpe_positive per Full-Period row
#'
#' The deflated Sharpe benchmarks against the best of K trials (>= 0), so
#' \code{1 - dsr_pvalue} can never exceed the plain probabilistic Sharpe
#' \code{prob_sharpe_positive} computed on the same Sharpe and n (#919
#' symptom). Verdicts: PASS, FAIL (ordering violated), NOT_COMPUTED (NA prob
#' on a positive-Sharpe row: a defect per detection-power-required.md req. 3),
#' NOT_APPLICABLE (NA prob on a non-positive-Sharpe row), INDETERMINATE
#' (dsr_pvalue or sharpe missing, or duplicate rows).
#'
#' @param leaderboard Tibble with strategy, period, sharpe, dsr_pvalue,
#'   prob_sharpe_positive.
#' @param excluded Strategies with no DSR row by design.
#' @param eps Numeric tolerance on the ordering.
#' @return Tibble: strategy, sharpe, dsr_pvalue, prob_sharpe_positive,
#'   verdict, detail.
#' @noRd
build_psr_vs_dsr_table <- function(leaderboard, excluded = QA_DSR_EXCLUDED_STRATEGIES,
                                   eps = 1e-6) {
  need <- setdiff(c("strategy", "period", "sharpe", "dsr_pvalue", "prob_sharpe_positive"),
                  names(leaderboard))
  if (length(need) > 0L) {
    cli::cli_abort(c(
      "x" = "build_psr_vs_dsr_table() (S44): leaderboard is missing column{?s}: {.field {need}}."
    ))
  }
  fp <- leaderboard[leaderboard$period %in% "Full Period" &
                      !(leaderboard$strategy %in% excluded), , drop = FALSE]
  if (nrow(fp) == 0L) {
    return(tibble::tibble(strategy = character(0), sharpe = numeric(0), dsr_pvalue = numeric(0),
                          prob_sharpe_positive = numeric(0), verdict = character(0),
                          detail = character(0)))
  }
  n_per <- table(fp$strategy)
  rows <- lapply(seq_len(nrow(fp)), function(i) {
    s <- fp$strategy[i]; sh <- fp$sharpe[i]; p <- fp$dsr_pvalue[i]; q <- fp$prob_sharpe_positive[i]
    out <- function(verdict, detail) {
      tibble::tibble(strategy = s, sharpe = sh, dsr_pvalue = p, prob_sharpe_positive = q,
                     verdict = verdict, detail = detail)
    }
    if (n_per[[s]] > 1L) return(out("INDETERMINATE", "duplicate: more than one Full Period row"))
    if (is.na(p))  return(out("INDETERMINATE", "dsr_pvalue_missing: no DSR p-value to compare against"))
    if (is.na(sh)) return(out("INDETERMINATE", "sharpe_missing: cannot tell whether prob_sharpe_positive applies"))
    if (is.na(q)) {
      if (sh <= 0) return(out("NOT_APPLICABLE", "non-positive Sharpe: prob_sharpe_positive is NA by design"))
      return(out("NOT_COMPUTED", "positive Sharpe but prob_sharpe_positive is NA (not computed)"))
    }
    if ((1 - p) <= q + eps) return(out("PASS", "1 - dsr_pvalue <= prob_sharpe_positive"))
    out("FAIL", sprintf("1 - dsr_pvalue = %.4f exceeds prob_sharpe_positive = %.4f", 1 - p, q))
  })
  dplyr::bind_rows(rows)
}

#' S44: abort on an ordering violation, an uncomputed value, or nothing examined
#'
#' @param verdict_tbl Output of \code{build_psr_vs_dsr_table()}.
#' @return \code{verdict_tbl} with attribute \code{summary} (named integer:
#'   pass, fail, not_computed, not_applicable, indeterminate, examined).
#'   FAIL/NOT_COMPUTED abort with class \code{qa_s44_fail}; otherwise
#'   INDETERMINATE (or zero rows examined) aborts with
#'   \code{qa_s44_indeterminate}.
#' @noRd
check_psr_vs_dsr <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL")
  n_nc <- sum(v == "NOT_COMPUTED"); n_na <- sum(v == "NOT_APPLICABLE")
  n_ind <- sum(v == "INDETERMINATE")
  examined <- n_pass + n_fail + n_nc
  summary <- vapply(c(pass = n_pass, fail = n_fail, not_computed = n_nc, not_applicable = n_na,
                      indeterminate = n_ind, examined = examined), as.integer, integer(1))
  head_line <- sprintf("%d pass, %d fail, %d NOT_COMPUTED, %d not applicable, %d indeterminate; %d row(s) examined",
                       n_pass, n_fail, n_nc, n_na, n_ind, examined)
  bad <- verdict_tbl[v %in% c("FAIL", "NOT_COMPUTED", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s -- %s: %s", bad$strategy, bad$verdict, bad$detail))

  if (n_fail + n_nc > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_psr_vs_dsr (S44) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The DSR can never be more confident than the plain probabilistic Sharpe on the same Sharpe and n (Refs #919, #937)."
    ), class = "qa_s44_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_psr_vs_dsr (S44) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = if (examined == 0L) "Zero Full-Period rows were examined -- a gate that checked nothing cannot report a pass." else
        "A row could not be compared; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s44_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S49: leaderboard Sharpe vs DSR-path Sharpe on the same basis (Refs #937) -

#' S49: per-strategy basis consistency of the leaderboard and DSR Sharpe
#'
#' The leaderboard \code{sharpe} is geometric, \code{(CAGR - rf) / vol}; the
#' DSR path's \code{naive_sharpe} is the arithmetic ANNUALISED excess Sharpe
#' (\code{hd_deflated_sharpe()}: annual mean / annual vol).
#' On one series and one rf basis, CAGR <= arithmetic mean (AM-GM), so the
#' geometric Sharpe cannot exceed the arithmetic one beyond sampling noise.
#' \code{sharpe > naive_sharpe + tol} therefore means the two paths deduct rf differently (the #919
#' shape). One-sided on purpose: a geometric Sharpe BELOW the arithmetic one is
#' the normal variance drag. (The hurdle SR0 >= 0 is already enforced by S44's
#' \code{1 - dsr_pvalue <= prob_sharpe_positive}, and window equality by S43.)
#' Verdicts: PASS, FAIL, INDETERMINATE (NA input, strategy in one table only,
#' duplicates).
#'
#' @param leaderboard Tibble with strategy, period, sharpe.
#' @param dsr Tibble with strategy, naive_sharpe (strat_deflated_sharpe).
#' @param excluded Strategies with no DSR row by design.
#' @param tol Absolute tolerance on the Sharpe (observed lb - naive on the 2026-11 build: max +0.054).
#' @return Tibble: strategy, sharpe, naive_sharpe_ann, verdict, detail.
#' @noRd
build_sharpe_basis_table <- function(leaderboard, dsr, excluded = QA_DSR_EXCLUDED_STRATEGIES,
                                     tol = 0.1) {
  miss_lb <- setdiff(c("strategy", "period", "sharpe"), names(leaderboard))
  miss_dsr <- setdiff(c("strategy", "naive_sharpe"), names(dsr))
  if (length(miss_lb) > 0L || length(miss_dsr) > 0L) {
    cli::cli_abort(c(
      "x" = "build_sharpe_basis_table() (S49): input is missing required column(s).",
      "i" = "Leaderboard missing: {.field {miss_lb}}; DSR table missing: {.field {miss_dsr}}."
    ))
  }
  fp <- leaderboard[leaderboard$period %in% "Full Period" &
                      !(leaderboard$strategy %in% excluded), , drop = FALSE]
  strategies <- union(fp$strategy, dsr$strategy)
  strategies <- setdiff(strategies, excluded)
  rows <- lapply(strategies, function(s) {
    lb <- fp[fp$strategy == s, , drop = FALSE]
    d <- dsr[dsr$strategy == s, , drop = FALSE]
    out <- function(verdict, detail, sh = NA_real_, na = NA_real_) {
      tibble::tibble(strategy = s, sharpe = sh, naive_sharpe_ann = na,
                     verdict = verdict, detail = detail)
    }
    if (nrow(lb) == 0L) return(out("INDETERMINATE", "missing_in_leaderboard: no Full Period row"))
    if (nrow(d) == 0L) return(out("INDETERMINATE", "missing_in_dsr: no strat_deflated_sharpe row"))
    if (nrow(lb) > 1L || nrow(d) > 1L) return(out("INDETERMINATE", "duplicate: more than one row"))
    sh <- lb$sharpe; na <- d$naive_sharpe
    if (anyNA(c(sh, na))) return(out("INDETERMINATE", "na_value: sharpe or naive_sharpe is NA", sh, na))
    if (sh <= na + tol) return(out("PASS", "geometric Sharpe <= annualised arithmetic Sharpe", sh, na))
    out("FAIL", sprintf(
      "leaderboard sharpe %.3f exceeds annualised DSR-path Sharpe %.3f by more than %.2f (rf basis differs?)",
      sh, na, tol
    ), sh, na)
  })
  if (length(rows) == 0L) {
    return(tibble::tibble(strategy = character(0), sharpe = numeric(0),
                          naive_sharpe_ann = numeric(0), verdict = character(0),
                          detail = character(0)))
  }
  dplyr::bind_rows(rows)
}

#' S49: abort on a basis mismatch, or when nothing could be decided
#'
#' @param verdict_tbl Output of \code{build_sharpe_basis_table()}.
#' @return \code{verdict_tbl} with attribute \code{summary} (named integer:
#'   pass, fail, indeterminate, examined). FAIL aborts with class
#'   \code{qa_s49_fail}; INDETERMINATE (or zero rows) with
#'   \code{qa_s49_indeterminate}.
#' @noRd
check_sharpe_basis <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL"); n_ind <- sum(v == "INDETERMINATE")
  examined <- n_pass + n_fail
  summary <- vapply(c(pass = n_pass, fail = n_fail, indeterminate = n_ind, examined = examined),
                    as.integer, integer(1))
  head_line <- sprintf("%d pass, %d fail, %d indeterminate; %d strateg%s examined",
                       n_pass, n_fail, n_ind, examined, ifelse(examined == 1L, "y", "ies"))
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s -- %s: %s", bad$strategy, bad$verdict, bad$detail))
  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_sharpe_basis (S49) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The leaderboard and the DSR path must deduct rf on the same basis (Refs #937, #919)."
    ), class = "qa_s49_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_sharpe_basis (S49) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = if (examined == 0L) "Zero strategies were examined -- a gate that checked nothing cannot report a pass." else
        "A strategy could not be compared; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s49_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S45: every emitted vocabulary label resolves via the glossary (Refs #668) -

#' Glossary entity -> published column carrying that entity's vocabulary (S45)
#'
#' Registry-driven scope of S45: an entity listed here, with the column name it
#' appears under, is checked on every surface that has that column. Adding an
#' entity to `data/glossary.yaml` and a pair here widens the gate with no other
#' code change. Entities not listed are not checked (nothing to claim about
#' them). `metric_unit` is listed but no current surface publishes a
#' `metric_unit` column, so today only `period_label` is exercised on real data.
#' @noRd
S45_VOCAB_COLUMNS <- c(period_label = "period", metric_unit = "metric_unit")

#' S45: resolve every distinct vocabulary label on every surface
#'
#' For each (surface, entity, column) it resolves each DISTINCT observed value
#' through `resolve_entity()` and checks the resolved value is in the entity's
#' allowed `values` in the glossary. Unlike S10 (which requires the label to
#' already be canonical), S45 asks the registry question: "can the registry
#' resolve this label?".
#'
#' Verdicts per row: PASS, FAIL (resolved value is not in the allowed set, NA
#' counted as unresolved), INDETERMINATE (the surface is NULL/zero-row, has none
#' of the registered columns, or the entity has no allowed `values` in the
#' glossary, so nothing could be decided).
#'
#' Out of scope on purpose: calendar sub-period labels such as "2008-2019"
#' (`*_subperiod` targets) are a different vocabulary than `period_label`; they
#' are not passed to this gate.
#'
#' @param surfaces Named list of tibbles (NULL allowed, meaning unreadable).
#' @param glossary Output of `load_glossary()`.
#' @param resolution Output of `load_entity_resolution()`.
#' @param columns Named character vector entity -> column (`S45_VOCAB_COLUMNS`).
#' @return Tibble: surface, entity, column, value, resolved, verdict, detail.
#' @noRd
build_vocab_resolution_table <- function(surfaces, glossary, resolution,
                                         columns = S45_VOCAB_COLUMNS) {
  empty <- tibble::tibble(surface = character(0), entity = character(0),
                          column = character(0), value = character(0),
                          resolved = character(0), verdict = character(0),
                          detail = character(0))
  row1 <- function(surface, entity, column, value, resolved, verdict, detail) {
    tibble::tibble(surface = surface, entity = entity, column = column,
                   value = value, resolved = resolved, verdict = verdict,
                   detail = detail)
  }
  if (length(surfaces) == 0L || is.null(names(surfaces)) || anyNA(names(surfaces)) ||
        any(!nzchar(names(surfaces)))) {
    return(empty)
  }
  rows <- list()
  for (sn in names(surfaces)) {
    tbl <- surfaces[[sn]]
    if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) == 0L) {
      rows[[length(rows) + 1L]] <- row1(sn, NA_character_, NA_character_, NA_character_,
                                        NA_character_, "INDETERMINATE",
                                        "surface is NULL, not a data frame, or has zero rows")
      next
    }
    present <- columns[unname(columns) %in% names(tbl)]
    if (length(present) == 0L) {
      rows[[length(rows) + 1L]] <- row1(sn, NA_character_, NA_character_, NA_character_,
                                        NA_character_, "INDETERMINATE",
                                        paste0("surface has none of the registered vocabulary columns (",
                                               paste(unname(columns), collapse = ", "), ")"))
      next
    }
    for (entity in names(present)) {
      col <- unname(present[[entity]])
      allowed <- glossary[[entity]]$values
      vals <- unique(as.character(tbl[[col]]))
      if (is.null(allowed) || length(allowed) == 0L) {
        rows[[length(rows) + 1L]] <- row1(sn, entity, col, NA_character_, NA_character_,
                                          "INDETERMINATE",
                                          "glossary has no allowed `values` for this entity")
        next
      }
      resolved <- resolve_entity(vals, entity, resolution)
      ok <- !is.na(resolved) & resolved %in% allowed
      rows[[length(rows) + 1L]] <- tibble::tibble(
        surface = sn, entity = entity, column = col, value = vals,
        resolved = resolved,
        verdict = ifelse(ok, "PASS", "FAIL"),
        detail = ifelse(ok, "resolves to an allowed value",
                        "does not resolve to any allowed value (unregistered label)")
      )
    }
  }
  dplyr::bind_rows(rows)
}

#' S45: abort on an unresolved label, or when nothing could be decided
#'
#' Three outcomes, never collapsed. FAIL aborts with class `qa_s45_fail`;
#' INDETERMINATE (any undecidable row, or zero PASS/FAIL rows examined) aborts
#' with `qa_s45_indeterminate`; otherwise PASS returns `verdict_tbl` with a
#' `summary` attribute (pass, fail, indeterminate, examined, surfaces).
#' A gate that examined nothing cannot report a pass.
#'
#' @param verdict_tbl Output of `build_vocab_resolution_table()`.
#' @noRd
check_vocab_resolution <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL"); n_ind <- sum(v == "INDETERMINATE")
  examined <- n_pass + n_fail
  surfaces <- length(unique(verdict_tbl$surface[v %in% c("PASS", "FAIL")]))
  summary <- vapply(c(pass = n_pass, fail = n_fail, indeterminate = n_ind,
                      examined = examined, surfaces = surfaces), as.integer, integer(1))
  head_line <- sprintf("%d pass, %d fail, %d indeterminate; %d label(s) examined on %d surface(s)",
                       n_pass, n_fail, n_ind, examined, surfaces)
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s / %s: %s -- %s", bad$surface, bad$column,
                                     ifelse(is.na(bad$value), "(no value)", bad$value), bad$detail))
  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_vocab_resolution (S45) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "Register the label as an alias in data/entity_resolution.yaml or as an allowed value in data/glossary.yaml, or fix the source (Refs #668)."
    ), class = "qa_s45_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_vocab_resolution (S45) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = if (examined == 0L) "Zero labels were examined -- a gate that checked nothing cannot report a pass." else
        "A surface could not be checked; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s45_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S48: OLMAR-1 declared universe == tested universe (Refs #976, #977) ----

#' S48: one verdict per ticker in the union of declared and tested universes
#'
#' PASS: ticker is both declared (`olmar_params$tickers`) and a column of the
#' price matrix. FAIL: declared but absent from the matrix (the #976 shape: a
#' ticker returning no rows is dropped silently by `olmar_prices`), tested but
#' never declared, a duplicated declared ticker, or an NA declared ticker.
#' INDETERMINATE: either side is NULL / not character / empty.
#'
#' @param declared Character vector, `olmar_params$tickers`.
#' @param tested Character vector, price-matrix columns without `date`.
#' @return Tibble: ticker, verdict, detail.
#' @noRd
build_olmar_universe_table <- function(declared, tested) {
  row1 <- function(ticker, verdict, detail) {
    tibble::tibble(ticker = ticker, verdict = verdict, detail = detail)
  }
  ok <- function(x) is.character(x) && length(x) > 0L
  if (!ok(declared) || !ok(tested)) {
    return(row1(NA_character_, "INDETERMINATE",
                "declared or tested universe is NULL, not character, or empty"))
  }
  out <- tibble::tibble(ticker = unique(c(declared[!is.na(declared)], tested)))
  in_decl <- out$ticker %in% declared
  in_test <- out$ticker %in% tested
  out$verdict <- ifelse(in_decl & in_test, "PASS", "FAIL")
  out$detail <- ifelse(in_decl & in_test, "declared and tested",
                       ifelse(in_decl, "declared but absent from the price matrix",
                              "in the price matrix but not declared"))
  extra <- list()
  dup <- unique(declared[duplicated(declared) & !is.na(declared)])
  if (length(dup) > 0L) {
    extra[[length(extra) + 1L]] <- row1(dup, "FAIL", "declared more than once")
  }
  if (anyNA(declared)) {
    extra[[length(extra) + 1L]] <- row1(NA_character_, "FAIL", "declared ticker is NA")
  }
  dplyr::bind_rows(c(list(out), extra))
}

#' S48: abort on any declared/tested mismatch, or when nothing could be decided
#'
#' FAIL aborts with class `qa_s48_fail`; INDETERMINATE with
#' `qa_s48_indeterminate`; PASS returns the table with a `summary` attribute.
#' @param verdict_tbl Output of `build_olmar_universe_table()`.
#' @noRd
check_olmar_universe <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL"); n_ind <- sum(v == "INDETERMINATE")
  examined <- n_pass + n_fail
  summary <- vapply(c(pass = n_pass, fail = n_fail, indeterminate = n_ind,
                      examined = examined), as.integer, integer(1))
  head_line <- sprintf("%d pass, %d fail, %d indeterminate; %d ticker(s) examined",
                       n_pass, n_fail, n_ind, examined)
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s: %s",
                                     ifelse(is.na(bad$ticker), "(none)", bad$ticker), bad$detail))
  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_olmar_universe (S48) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The declared universe must equal the tested one (Refs #976). Fix the declaration or the data; never drop tickers silently."
    ), class = "qa_s48_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_olmar_universe (S48) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The universes could not be compared; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s48_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S46: research-log hypotheses uuid must not repeat (Refs #968) ----------

#' Known historical repeated hypotheses uuids (S46 allow-list)
#'
#' Every entry is an explicit, reasoned exception: `max_rows` caps how many
#' rows that uuid may hold, so any NEW repeat (or growth of an old one) still
#' FAILS. The research log is append-only, so these rows cannot be edited away.
#' Scope: the log at `hd_rlog_path()` (tracked rows; in the main checkout also
#' untracked working rows, which hold the same 7 rows today).
#'
#' d2ccd873: 7 hypotheses rows, 2026-05-23 .. 2026-09-21 12:20:05 UTC, all written
#' before commit a12524c (#888, 2026-09-23). Until then `hd_rlog_uuid()` drew
#' from R's RNG, which `targets` seeds per target name, so each rebuild of
#' `olmar_research_log` emitted the same id (#968 owner comment, fixed in #973).
#'
#' c0e60522 (BTC) and e9357c9b (SOL): 2 rows each, by design (#869, #443). The
#' bdbb R-sizing hypotheses were sealed at inception with status "proposed"
#' (2026-09-19 22:16:32 UTC), then explorations/bdbb_r_sizing/close_hypotheses.R
#' appended one status-update row per uuid ("inconclusive-underpowered",
#' 2026-09-19 22:44:55 UTC) through the append-only `hd_rlog_append()`. All
#' times here are the stored `timestamp` column, in UTC; the parquet file names
#' carry local BST time, one hour ahead of the UTC timestamps (231632 / 234455).
#' Same uuid; among the claim and seal fields only `status` differs.
#' `timestamp` and `git_commit` also differ by design: close_hypotheses.R sets
#' them to NA so that `hd_rlog_append()` restamps them (the "cleared to NA"
#' comment in that script). The writer is working as documented.
#' @noRd
S46_RLOG_DUP_ALLOWLIST <- tibble::tibble(
  uuid     = c("d2ccd873-41ab-4e6b-8486-78e33053834e",
               "c0e60522-5a51-4563-a619-14b4a557779c",
               "e9357c9b-d162-4317-bd6e-960736809c69"),
  max_rows = c(7L, 2L, 2L),
  reason   = c(
    paste0("pre-a12524c seeded-RNG uuid reuse across OLMAR-1 rebuilds ",
           "(7 rows, last 2026-09-21 UTC); append-only log, #968"),
    paste0("bdbb BTC hypothesis: sealed 'proposed' row + one close row appended by ",
           "explorations/bdbb_r_sizing/close_hypotheses.R (2 rows, 2026-09-19 UTC); #869"),
    paste0("bdbb SOL hypothesis: sealed 'proposed' row + one close row appended by ",
           "explorations/bdbb_r_sizing/close_hypotheses.R (2 rows, 2026-09-19 UTC); #869")
  )
)

#' S46: one verdict per distinct hypotheses uuid
#'
#' PASS: uuid occurs once, or repeats within its allow-list `max_rows`
#' (detail names the reason). FAIL: any other repeat, or a missing (NA) uuid.
#' INDETERMINATE: `hypotheses` is NULL / not a data frame / has no `uuid`
#' column / has zero rows, so nothing could be decided.
#'
#' @param hypotheses Tibble from `hd_rlog_query("hypotheses")` (NULL allowed).
#' @param allowlist Tibble with uuid, max_rows, reason (`S46_RLOG_DUP_ALLOWLIST`).
#' @return Tibble: uuid, n_rows, verdict, detail.
#' @noRd
build_rlog_uuid_table <- function(hypotheses, allowlist = S46_RLOG_DUP_ALLOWLIST) {
  row1 <- function(uuid, n, verdict, detail) {
    tibble::tibble(uuid = uuid, n_rows = as.integer(n), verdict = verdict, detail = detail)
  }
  if (is.null(hypotheses) || !is.data.frame(hypotheses) || !"uuid" %in% names(hypotheses)) {
    return(row1(NA_character_, NA_integer_, "INDETERMINATE",
                "hypotheses is NULL, not a data frame, or has no uuid column"))
  }
  if (nrow(hypotheses) == 0L) {
    return(row1(NA_character_, 0L, "INDETERMINATE", "hypotheses table has zero rows"))
  }
  n_na <- sum(is.na(hypotheses$uuid))
  counts <- table(hypotheses$uuid[!is.na(hypotheses$uuid)])
  out <- tibble::tibble(uuid = names(counts), n_rows = as.integer(counts))
  allowed_max <- allowlist$max_rows[match(out$uuid, allowlist$uuid)]
  reason <- allowlist$reason[match(out$uuid, allowlist$uuid)]
  repeats <- out$n_rows > 1L
  in_cap <- repeats & !is.na(allowed_max) & out$n_rows <= allowed_max
  out$verdict <- ifelse(repeats & !in_cap, "FAIL", "PASS")
  out$detail <- ifelse(
    !repeats, "unique",
    ifelse(in_cap, paste0("allow-listed repeat: ", reason),
           ifelse(is.na(allowed_max),
                  "uuid repeats and is not on the allow-list",
                  paste0("uuid repeats beyond its allow-list cap of ", allowed_max))))
  if (n_na > 0L) {
    out <- dplyr::bind_rows(out, row1(NA_character_, n_na, "FAIL",
                                      "hypotheses rows with a missing uuid"))
  }
  out
}

#' S46: abort on a repeated/missing uuid, or when nothing could be decided
#'
#' FAIL aborts with class `qa_s46_fail`; INDETERMINATE (undecidable, or zero
#' PASS/FAIL rows examined) with `qa_s46_indeterminate`; PASS returns the table
#' with a `summary` attribute (pass, fail, indeterminate, examined, allowed).
#' @param verdict_tbl Output of `build_rlog_uuid_table()`.
#' @noRd
check_rlog_uuid_unique <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL"); n_ind <- sum(v == "INDETERMINATE")
  n_allowed <- sum(grepl("^allow-listed repeat", verdict_tbl$detail))
  examined <- n_pass + n_fail
  summary <- vapply(c(pass = n_pass, fail = n_fail, indeterminate = n_ind,
                      examined = examined, allowed = n_allowed), as.integer, integer(1))
  head_line <- sprintf("%d pass (%d allow-listed), %d fail, %d indeterminate; %d distinct uuid(s) examined",
                       n_pass, n_allowed, n_fail, n_ind, examined)
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_msgs <- .qa_cli_escape(sprintf("  %s (%s rows): %s",
                                     ifelse(is.na(bad$uuid), "(no uuid)", bad$uuid),
                                     ifelse(is.na(bad$n_rows), "?", bad$n_rows), bad$detail))
  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_rlog_hypothesis_uuid (S46) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "A hypotheses uuid must name one row. Never edit the append-only log; fix the writer (Refs #968)."
    ), class = "qa_s46_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_rlog_hypothesis_uuid (S46) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The log could not be checked; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s46_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S47: build code must not call a research-log writer (Refs #968) --------

#' Functions that append to the research log (S47)
#'
#' `hd_rlog_append()` is the only function that writes the log's parquet;
#' `hd_strategy_idea_append()` and `hd_admission_preregister()` call it;
#' `write_parquet` is the underlying writer. A build target must never reach any of
#' them (option (c) of #968: only explicit, owner-run seed scripts write).
#' @noRd
S47_RLOG_WRITERS <- c("hd_rlog_append", "hd_strategy_idea_append",
                      "hd_admission_preregister", "write_parquet")

#' Build-code functions allowed to write the log, with the reason (S47)
#'
#' Such a function may contain a writer call, but no OTHER function in the
#' scanned files may name it, so it is reachable only from a script that is
#' not part of any target.
#' @noRd
S47_RLOG_COMMIT_ALLOW <- tibble::tibble(
  fn     = ".olmar_research_log_commit",
  reason = paste0("explicit writer; called only by scripts/seed_olmar_research_log.R ",
                  "and tests, never by a target (#968 option c)")
)

#' S47: static scan for research-log writer calls in build code
#'
#' Parses each file and, per top-level expression, lists every function name
#' and every string literal used (so `do.call("hd_rlog_append", ...)` is also
#' caught). Limits, stated plainly: it is a name scan, not data-flow; a writer
#' reached through a function defined outside the scanned files, or through a
#' name built at run time, is invisible. The scanned files are the build code
#' (`R/*.R`, `docs/_targets.R`), not the package library, where the writers are
#' defined. It cannot show that a build left the tracked log byte-identical;
#' that is not checkable inside `tar_make()`.
#'
#' Per file: PASS (no writer reference), or FAIL with one row per offending
#' top-level function. INDETERMINATE: no files, a file missing, or a parse
#' error.
#'
#' @param files Character vector of R file paths to scan.
#' @param writers Writer function names (`S47_RLOG_WRITERS`).
#' @param allow Tibble `fn`, `reason` (`S47_RLOG_COMMIT_ALLOW`).
#' @return Tibble: file, fn, verdict, detail.
#' @noRd
build_rlog_writer_table <- function(files, writers = S47_RLOG_WRITERS,
                                    allow = S47_RLOG_COMMIT_ALLOW) {
  row1 <- function(file, fn, verdict, detail) {
    tibble::tibble(file = file, fn = fn, verdict = verdict, detail = detail)
  }
  if (length(files) == 0L) {
    return(row1(NA_character_, NA_character_, "INDETERMINATE", "no files to scan"))
  }
  strings_of <- function(e) {
    if (is.character(e)) return(e)
    if (is.call(e) || is.expression(e) || is.pairlist(e)) {
      return(unlist(lapply(as.list(e), strings_of), use.names = FALSE))
    }
    character(0)
  }
  out <- lapply(files, function(f) {
    if (!file.exists(f)) {
      return(row1(f, NA_character_, "INDETERMINATE", "file does not exist"))
    }
    exprs <- tryCatch(parse(f, keep.source = FALSE), error = function(e) e)
    if (inherits(exprs, "error")) {
      return(row1(f, NA_character_, "INDETERMINATE",
                  paste0("parse error: ", conditionMessage(exprs))))
    }
    bad <- list()
    for (e in as.list(exprs)) {
      own <- if (is.call(e) && length(e) >= 3L &&
                 as.character(e[[1L]])[1L] %in% c("<-", "=") && is.name(e[[2L]])) {
        as.character(e[[2L]])
      } else NA_character_
      # The gate's own configuration lists the writer names as strings.
      if (!is.na(own) && own %in% c("S47_RLOG_WRITERS", "S47_RLOG_COMMIT_ALLOW")) next
      used <- unique(c(all.names(e), strings_of(e)))
      hit_writer <- intersect(used, writers)
      hit_commit <- setdiff(intersect(used, allow$fn), own)
      if (!is.na(own) && own %in% allow$fn) hit_writer <- character(0)
      if (length(hit_writer) + length(hit_commit) > 0L) {
        bad[[length(bad) + 1L]] <- row1(
          f, if (is.na(own)) "(top-level expression)" else own, "FAIL",
          paste0("names ", paste(c(hit_writer, hit_commit), collapse = ", "))
        )
      }
    }
    if (length(bad) == 0L) row1(f, NA_character_, "PASS", "no research-log writer referenced")
    else dplyr::bind_rows(bad)
  })
  dplyr::bind_rows(out)
}

#' S47: abort on a build-code writer call, or when nothing could be decided
#'
#' FAIL aborts with class `qa_s47_fail`; INDETERMINATE (or zero PASS/FAIL rows)
#' with `qa_s47_indeterminate`; PASS returns the table with a `summary`
#' attribute (pass, fail, indeterminate, examined).
#' @param verdict_tbl Output of `build_rlog_writer_table()`.
#' @noRd
check_rlog_build_readonly <- function(verdict_tbl) {
  v <- verdict_tbl$verdict
  n_pass <- sum(v == "PASS"); n_fail <- sum(v == "FAIL"); n_ind <- sum(v == "INDETERMINATE")
  examined <- n_pass + n_fail
  summary <- vapply(c(pass = n_pass, fail = n_fail, indeterminate = n_ind,
                      examined = examined), as.integer, integer(1))
  head_line <- sprintf("%d file(s) clean, %d offending function(s), %d indeterminate",
                       n_pass, n_fail, n_ind)
  bad <- verdict_tbl[v %in% c("FAIL", "INDETERMINATE"), , drop = FALSE]
  bad_file <- as.character(ifelse(is.na(bad$file), "(none)", bad$file))
  bad_fn   <- as.character(ifelse(is.na(bad$fn), "-", bad$fn))
  bad_msgs <- .qa_cli_escape(sprintf("  %s :: %s: %s",
                                     basename(bad_file), bad_fn, bad$detail))
  if (n_fail > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_rlog_build_readonly (S47) FAILED: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "A build must not write the research log; use an explicit seed script (Refs #968)."
    ), class = "qa_s47_fail")
  }
  if (examined == 0L || n_ind > 0L) {
    cli::cli_abort(c(
      "x" = paste0("qa_rlog_build_readonly (S47) is INDETERMINATE: ", head_line, "."),
      stats::setNames(bad_msgs, rep("i", length(bad_msgs))),
      "i" = "The build code could not be scanned; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s47_indeterminate")
  }
  structure(verdict_tbl, summary = summary)
}

# ---- S50: source-level bare-source-URL gate (Refs #631) ----

#' Scan one .qmd text for source links lacking / mis-anchoring `#L<n>` (S50)
#'
#' Render-independent (works on `.qmd` source, so it runs in `verify.sh`).
#' Two violation kinds, never collapsed:
#' * `bare`: a markdown `[text](.../blob/<ref>/<path>.R)` or HTML
#'   `<a href='...'>text</a>` link with NO `#L<n>`, whatever its text. There is
#'   no whole-file carve-out (option 1 of #631; mermaid-click-anchors rule):
#'   a file-level reference anchors to the file's first `tar_target(`/
#'   `tar_plan(` line or header comment.
#' * `stale`: ANY `.../blob/<ref>/<path>.R#L<n>` (links, sprintf templates)
#'   whose file is missing from `repo_root` or has fewer than `n` lines.
#'   A path containing `%` (a format placeholder) cannot be resolved and is
#'   skipped, not passed silently-as-checked.
#' @param text Single string, the whole file contents.
#' @param repo_root Absolute path of the repository root.
#' @param file Label used in the `file` column.
#' @return A tibble: file, line, kind, url, text, anchor_line, max_line.
#' @noRd
scan_source_links_text <- function(text, repo_root, file = "<text>") {
  empty <- tibble::tibble(file = character(), line = integer(), kind = character(),
                          url = character(), text = character(),
                          anchor_line = integer(), max_line = integer())
  nl <- gregexpr("\n", text, fixed = TRUE)[[1]]
  nl <- if (nl[1] == -1L) integer(0) else as.integer(nl)
  line_of <- function(pos) findInterval(pos, nl) + 1L
  repo <- "https://github\\.com/JohnGavin/historical/blob/[^/\\s\"')]+/"
  rows <- list()

  # markdown links: [text](URL)
  md <- gregexpr(
    paste0("\\[([^\\]]{1,300})\\]\\((", repo, "[^)\\s\"']+?\\.R)(#L[0-9]+)?\\)"),
    text, perl = TRUE)[[1]]
  # html links: <a ... href='URL'>text</a> (quotes may be \-escaped in R strings)
  ht <- gregexpr(
    paste0("(?s)<a\\s[^>]*?href=\\\\?[\"'](", repo, "[^\"'\\\\\\s]+?\\.R)(#L[0-9]+)?\\\\?[\"'][^>]*>(.*?)</a>"),
    text, perl = TRUE)[[1]]

  add_hits <- function(m, pat_text_first) {
    if (m[1] == -1L) return(invisible(NULL))
    starts <- as.integer(m)
    lens <- attr(m, "match.length")
    cs <- attr(m, "capture.start"); cl <- attr(m, "capture.length")
    for (i in seq_along(starts)) {
      grp <- function(k) substr(text, cs[i, k], cs[i, k] + cl[i, k] - 1L)
      if (pat_text_first) { lt <- grp(1); url <- grp(2); anc <- grp(3) }
      else { url <- grp(1); anc <- grp(2); lt <- grp(3) }
      if (!nzchar(anc)) {
        rows[[length(rows) + 1L]] <<- tibble::tibble(
          file = file, line = line_of(starts[i]), kind = "bare", url = url,
          text = trimws(gsub("\\s+", " ", lt)),
          anchor_line = NA_integer_, max_line = NA_integer_)
      }
    }
  }
  add_hits(md, TRUE)
  add_hits(ht, FALSE)

  # staleness: every #L<n> anchor on a project .R file
  an <- gregexpr("blob/[^/\\s\"')]+/([^\\s\"'#)%]+\\.R)#L([0-9]+)", text, perl = TRUE)[[1]]
  if (an[1] != -1L) {
    cs <- attr(an, "capture.start"); cl <- attr(an, "capture.length")
    for (i in seq_along(an)) {
      rel <- substr(text, cs[i, 1], cs[i, 1] + cl[i, 1] - 1L)
      n <- as.integer(substr(text, cs[i, 2], cs[i, 2] + cl[i, 2] - 1L))
      abs_path <- file.path(repo_root, rel)
      mx <- if (file.exists(abs_path)) length(readLines(abs_path, warn = FALSE)) else NA_integer_
      if (is.na(mx) || n > mx) {
        rows[[length(rows) + 1L]] <- tibble::tibble(
          file = file, line = line_of(as.integer(an[i])), kind = "stale",
          url = paste0(rel, "#L", n), text = NA_character_,
          anchor_line = n, max_line = mx)
      }
    }
  }
  if (length(rows) == 0L) empty else dplyr::bind_rows(rows)
}

#' Scan every docs/*.qmd for bare / stale source links (S50, Refs #631)
#'
#' @param docs_dir Directory holding the `.qmd` files.
#' @param repo_root Absolute repository root (resolves `#L<n>` targets).
#' @return A tibble as from `scan_source_links_text()`, one row per violation.
#'   Aborts with class `qa_s50_indeterminate` when no `.qmd` is found (an empty
#'   scan is not a pass).
#' @noRd
check_no_bare_source_urls <- function(docs_dir, repo_root = dirname(docs_dir)) {
  files <- list.files(docs_dir, pattern = "\\.qmd$", full.names = TRUE, recursive = TRUE)
  files <- files[!grepl("_files/", files, fixed = TRUE)]
  if (length(files) == 0L) {
    cli::cli_abort(c(
      "x" = "qa_no_bare_source_urls (S50) is INDETERMINATE: no .qmd files under {.path {docs_dir}}.",
      "i" = "Nothing was scanned; this is NOT a pass (checks-must-distinguish-unknown)."
    ), class = "qa_s50_indeterminate")
  }
  dplyr::bind_rows(lapply(files, function(f) {
    scan_source_links_text(paste(readLines(f, warn = FALSE), collapse = "\n"),
                           repo_root, file = f)
  }))
}

# ---- QA gate plan ----

plan_qa_gates <- function() {
  # #668 deferred item 1 / S36: computed once here, at plan-definition time,
  # rather than hand-typed -- see discover_subperiod_targets() and
  # S11_METRICS_REGISTRY's own roxygen for why each half of this union is
  # sourced the way it is. Both halves abort loud if they would otherwise be
  # empty, so this line itself never silently produces an empty deps vector.
  qa_metrics_registry_all_na_deps <- sort(unique(c(
    names(S11_METRICS_REGISTRY),
    discover_subperiod_targets()
  )))

  list(
    # QA gate: look-ahead bias — 4 forbidden patterns
    #
    # Runs on EVERY tar_make() via cue = "always". Aborts the pipeline on any
    # match, printing file:line:code for each violation.
    #
    # Opt-out for legitimate uses: add `# look-ahead-safe` to the offending line
    # and document why the pattern is safe (e.g. join-key construction where
    # the lead-shifted column is never used as a return series).
    targets::tar_target(
      qa_look_ahead_bias,
      command = {
        files <- list.files(here::here("R"), pattern = "\\.R$",
                            full.names = TRUE, recursive = TRUE)
        files <- files[basename(files) != "plan_qa_gates.R"]

        s1 <- check_no_lead_ym(files)
        s2 <- check_no_unleaded_slider(files)
        s3 <- check_no_na_approx(files)
        s4 <- check_no_forward_cumulative(files)

        all_hits <- dplyr::bind_rows(
          if (nrow(s1) > 0L) dplyr::mutate(s1, check = "S1: lead(ym)") else NULL,
          if (nrow(s2) > 0L) dplyr::mutate(s2, check = "S2: slide_dbl forward without _lead") else NULL,
          if (nrow(s3) > 0L) dplyr::mutate(s3, check = "S3: na.approx (forbidden)") else NULL,
          if (nrow(s4) > 0L) dplyr::mutate(s4, check = "S4: cumulative of forward_*") else NULL
        )

        if (nrow(all_hits) > 0L) {
          msgs <- .qa_look_ahead_bias_msgs(all_hits)
          cli::cli_abort(c(
            "x" = "Look-ahead bias patterns detected in {nrow(all_hits)} place(s):",
            setNames(msgs, rep("i", length(msgs)))
          ))
        }

        cli::cli_inform(c("v" = "qa_look_ahead_bias: all 4 checks passed (0 patterns detected)"))
        nrow(all_hits)  # 0 on success; downstream gates can depend on this value target
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: diagram click URLs must have #L<n> anchors (S5)
    #
    # Runs whenever docs/ HTML changes. Aborts if any GitHub blob URL for
    # a .R file lacks a #L<n> anchor — which means diagram_node_links.R
    # has a missing or NA line number entry.
    targets::tar_target(
      qa_no_bare_diagram_urls,
      command = {
        html_dir <- here::here("docs")
        hits <- check_no_bare_diagram_urls(html_dir)
        if (nrow(hits) > 0L) {
          msgs <- purrr::pmap_chr(
            hits[, c("file", "line", "url")],
            function(file, line, url) {
              sprintf("  S5: %s:%d -- %s", basename(file), line, url)
            }
          )
          cli::cli_abort(c(
            "x" = "Diagram click URLs without #L<n> anchors in {nrow(hits)} place(s):",
            "i" = "Add line numbers to R/diagram_node_links.R for each node.",
            setNames(msgs, rep("i", length(msgs)))
          ))
        }
        cli::cli_inform(c("v" = "qa_no_bare_diagram_urls: S5 passed (0 bare URLs detected)"))
        nrow(hits)
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every #L<n> anchor must be within the target file's line count (S6)
    #
    # Catches stale line numbers after code edits. Aborts if any anchor points
    # beyond the file's actual line count.
    targets::tar_target(
      qa_anchor_in_range,
      command = {
        html_dir  <- here::here("docs")
        repo_root <- here::here()
        hits <- check_anchor_in_range(html_dir, repo_root)
        if (nrow(hits) > 0L) {
          msgs <- purrr::pmap_chr(
            hits[, c("file", "line", "url", "anchor_line", "max_line")],
            function(file, line, url, anchor_line, max_line) {
              if (is.na(max_line)) {
                sprintf("  S6: %s:%d -- target file not found -- %s",
                        basename(file), line, url)
              } else {
                sprintf("  S6: %s:%d -- #L%d exceeds file max %d -- %s",
                        basename(file), line, anchor_line, max_line, url)
              }
            }
          )
          cli::cli_abort(c(
            "x" = "Stale #L<n> anchors in {nrow(hits)} place(s):",
            "i" = "Update line numbers in R/diagram_node_links.R.",
            setNames(msgs, rep("i", length(msgs)))
          ))
        }
        cli::cli_inform(c("v" = "qa_anchor_in_range: S6 passed (all anchors in range)"))
        nrow(hits)
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every strategy in strategy_names must appear in the leaderboard (S7)
    #
    # strategy_names$short_name holds the canonical display labels.
    # leaderboard$strategy holds the labels set by add_meta(name = ...).
    # Both sets MUST match; missing strategies indicate a wiring gap in
    # plan_leaderboard.R. (#345)
    targets::tar_target(
      qa_leaderboard_coverage,
      command = {
        check_leaderboard_coverage(strategy_names, leaderboard)
        cli::cli_inform(c(
          "v" = paste0(
            "qa_leaderboard_coverage: S7 passed — all ",
            length(strategy_names$short_name), " strategies present in leaderboard"
          )
        ))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every vignette has a Related Vignettes section (S8)
    #
    # Ensures inter-vignette navigation is present in all published .qmd files.
    # Scans docs/*.qmd for a '## Related vignettes' or '#### Related Vignettes'
    # section marker. Skips index.qmd (homepage has site-level navigation).
    # See issue #339 for convention details.
    targets::tar_target(
      qa_vignette_cross_refs,
      command = {
        check_vignette_cross_refs(here::here("docs"))
        cli::cli_inform(c("v" = "qa_vignette_cross_refs: S8 passed (all vignettes have Related Vignettes section)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: leaderboard cagr/vol/max_dd are within a plausible fractional
    # range (S9) — guards against the #637 percent-vs-fraction unit defect
    # class where a strategy's source metrics target stores cagr/vol/max_dd
    # as PERCENT (x * 100) but its .norm_* helper in R/plan_leaderboard.R
    # forgets to convert to the leaderboard's canonical FRACTION convention.
    targets::tar_target(
      qa_leaderboard_metric_ranges,
      command = {
        check_leaderboard_metric_ranges(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_metric_ranges: S9 passed (all cagr/vol/max_dd within fractional range)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: leaderboard period labels are canonical (S10) — guards against
    # the #643 defect class where a strategy's source metrics target uses a
    # non-canonical period label (e.g. "Full" instead of "Full Period") that
    # silently drops the strategy from every period == "Full Period" filter.
    targets::tar_target(
      qa_leaderboard_period_vocab,
      command = {
        check_leaderboard_period_vocab(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_period_vocab: S10 passed (canonical period vocabulary, all strategies have a Full Period row)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: no automatically-computed metric window extends past
    # `test_end` unless its partition is explicitly "Validation" (S11) --
    # guards against the #645 defect class where a strategy's bespoke OOS
    # window is unbounded above and silently includes the sealed Validation
    # partition on every tar_make(). #667 widened this from an enumerated
    # pair (mf_metrics, ev_metrics) to the S11_METRICS_REGISTRY list above
    # -- every metrics target with strategy/period/window_end columns is
    # checked. The literal `list(mf_metrics = mf_metrics, ...)` below is
    # required (not `get(nm)` in a loop over the registry's names) so
    # targets' static dependency analysis can see each metrics target as a
    # real dependency edge -- see S11_METRICS_REGISTRY's roxygen for why a
    # fully dynamic lookup can't do this from inside a target's command.
    targets::tar_target(
      qa_metric_window_bounds,
      command = {
        metrics_by_name <- list(
          mf_metrics       = mf_metrics,
          ev_metrics       = ev_metrics,
          rsc_metrics      = rsc_metrics,
          aw_metrics       = aw_metrics,
          mr_metrics       = mr_metrics,
          rafi_metrics     = rafi_metrics,
          fip_comparison   = fip_comparison,
          eur_results      = eur_results,
          eur_comparison   = eur_comparison,
          eur_ciss_results = eur_ciss_results
        )

        check_s11_registry_consistency(names(S11_METRICS_REGISTRY), names(metrics_by_name))

        for (nm in names(S11_METRICS_REGISTRY)) {
          partition <- S11_METRICS_REGISTRY[[nm]]
          check_metric_window_bounds(
            metrics_by_name[[nm]],
            bt_partitions[[partition]]$test_end,
            nm
          )
        }

        cli::cli_inform(c("v" = paste0(
          "qa_metric_window_bounds: S11 passed (", length(S11_METRICS_REGISTRY),
          " registered targets, no non-Validation window extends past test_end)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: stk_drif_portfolio has complete calendar-month coverage (S12) —
    # guards against the #641 defect class where a lookback/rebalance window
    # confined to a single calendar month silently drops an entire month
    # (March, fed by a structurally-short February) from every year.
    targets::tar_target(
      qa_stk_drif_month_coverage,
      command = {
        check_month_coverage(stk_drif_portfolio, "stk_drif_portfolio")
        cli::cli_inform(c("v" = "qa_stk_drif_month_coverage: S12 passed (all 12 calendar months present in stk_drif_portfolio)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: port_returns has no calendar-month gaps, thin-coverage months
    # are flagged (S13) — guards against the #641 defect class where a
    # 4-way inner_join chain in R/plan_portfolio_opt.R silently deleted any
    # month missing from ONE constituent strategy for ALL FOUR (128 of an
    # expected ~190+ rows, including every March). port_returns is now built
    # from a calendar-complete spine with everything left-joined onto it, so
    # a missing constituent surfaces as an explicit NA rather than a deleted
    # row; this gate asserts that guarantee holds.
    targets::tar_target(
      qa_portfolio_join_coverage,
      command = {
        check_portfolio_join_coverage(port_returns)
        cli::cli_inform(c("v" = "qa_portfolio_join_coverage: S13 passed (no calendar-month gaps in port_returns)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: leaderboard never emits an automatically-computed Validation
    # row (S14) — guards against the #648 defect class where
    # `slice_portfolio()` in R/plan_leaderboard.R and several source metrics
    # targets (fm_metrics, drif_metrics, stk_max_metrics, stk_drif_metrics,
    # xgb_drif_metrics, ltr_metrics, port_metrics) fed a "Validation" period
    # row into the leaderboard on every tar_make() — an automatic-computation
    # violation of the sealed-partition rule (backtest-partitions.md).
    targets::tar_target(
      qa_leaderboard_no_validation,
      command = {
        check_leaderboard_no_validation_rows(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_no_validation: S14 passed (no automatically-computed Validation row in leaderboard)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: no published document reads the sealed Validation partition
    # (S15) — guards against the #660 defect class where docs/stock-backtest.qmd
    # read `period == "Validation"` directly from source-metrics targets in
    # prose and unfiltered metrics tables, bypassing the leaderboard target
    # (and its S14 gate) entirely. Extends S14's leaderboard-only scope to
    # every published .qmd/.R, per the sealed-Validation requirement in
    # backtest-partitions.md. See check_no_published_validation_reads()
    # roxygen for the two required exclusions (this file; scripts/evaluate_validation.R).
    targets::tar_target(
      qa_no_published_validation_reads,
      command = {
        scan_dirs <- c(here::here("docs"), here::here("R"), here::here("scripts"))
        scan_dirs <- scan_dirs[dir.exists(scan_dirs)]
        files <- unlist(lapply(scan_dirs, function(d) {
          list.files(d, pattern = "\\.(qmd|R)$", full.names = TRUE, recursive = TRUE)
        }))
        files <- files[basename(files) != "plan_qa_gates.R"]
        files <- files[basename(files) != "evaluate_validation.R"]

        hits <- check_no_published_validation_reads(files)
        if (nrow(hits) > 0L) {
          msgs <- .qa_validation_reads_msgs(hits)
          cli::cli_abort(c(
            "x" = paste0(
              "Published document(s) read the sealed Validation partition in ",
              nrow(hits), " place(s), #660:"
            ),
            setNames(msgs, rep("i", length(msgs))),
            "i" = paste0(
              "Validation is sealed for display AND reasoning ",
              "(.claude/rules/backtest-partitions.md) -- remove the read, or use ",
              "scripts/evaluate_validation.R for the sanctioned one-shot evaluation."
            )
          ))
        }
        cli::cli_inform(c("v" = "qa_no_published_validation_reads: S15 passed (no published document reads Validation)"))
        nrow(hits)
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: strategy_cost_convention's borrow_status is derivable, in the
    # allowed vocabulary, and consistent with borrow_rate_annual (S16) --
    # guards against the #664 defect class where borrow_rate_annual == NA
    # conflated "no short leg" with "short leg exists, borrow genuinely
    # unmodelled" into a single value that nothing could filter, sort,
    # count, or gate on.
    targets::tar_target(
      qa_borrow_status_registry,
      command = {
        check_borrow_status_registry(strategy_cost_convention)
        cli::cli_inform(c("v" = "qa_borrow_status_registry: S16 passed (all borrow_status values derivable, in vocabulary, and consistent with borrow_rate_annual)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: strategy_cost_convention's lending_status is derivable and in
    # the allowed vocabulary (S18) -- sibling to S16, not an extension of it
    # (see check_lending_status_registry() roxygen for why). Guards against
    # the #665 defect class where securities-lending income was modelled
    # nowhere, with no decision recorded either way.
    targets::tar_target(
      qa_lending_status_registry,
      command = {
        check_lending_status_registry(strategy_cost_convention)
        cli::cli_inform(c("v" = "qa_lending_status_registry: S18 passed (all lending_status values derivable and in vocabulary)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: strategy_realised_turnover is complete and never silently blank
    # (#663 Phase 1) -- every strategy_names row is either measured or carries
    # an explicit na_reason, and the derived columns match their definitions.
    targets::tar_target(
      qa_strategy_realised_turnover,
      command = {
        check_strategy_realised_turnover(strategy_realised_turnover, strategy_names)
        cli::cli_inform(c("v" = "qa_strategy_realised_turnover: passed (every strategy measured or explained; derived columns consistent)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: leaderboard sharpe is coherent with cagr/vol/ann_rf (S17) --
    # guards against the #677 defect class where sharpe was computed by at
    # least FOUR distinct mathematical bases across ~13 source metrics
    # targets (geometric vs arithmetic numerator; risk-free deducted or
    # not), so strategies were ranked against each other on a statistic
    # that was not actually comparable. #677 slices 1-3b migrated every
    # leaderboard-feeding source metrics target onto the canonical
    # sharpe_ratio_rf() (R/utils_metrics.R) and required each to publish
    # the ann_rf it used; this gate asserts
    # sharpe == (cagr - ann_rf) / vol exactly (within a documented
    # rounding tolerance), never a "plausible band" -- see
    # check_leaderboard_sharpe_coherence() roxygen for the full rationale
    # and tolerance derivation.
    targets::tar_target(
      qa_leaderboard_sharpe_coherence,
      command = {
        check_leaderboard_sharpe_coherence(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_sharpe_coherence: S17 passed (sharpe coherent with cagr/vol/ann_rf for every row)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every leaderboard strategy has a declared observation
    # periodicity for the detection-power diagnostic (S19) -- guards against
    # a new strategy silently getting NA detection_min_n_years/
    # detection_underpowered forever if STRATEGY_OBS_ANN_FACTOR
    # (R/plan_leaderboard.R) isn't updated alongside it. #711 Gap 1.
    targets::tar_target(
      qa_leaderboard_detection_power_coverage,
      command = {
        check_leaderboard_detection_power_coverage(leaderboard, STRATEGY_OBS_ANN_FACTOR)
        cli::cli_inform(c("v" = "qa_leaderboard_detection_power_coverage: S19 passed (all strategies have a declared periodicity)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every positive-Sharpe leaderboard row has a non-NA
    # detection-power verdict, both single-test and (where k_eff_leaderboard
    # is usable) multiple-testing-corrected (S20, #726 items 3+4). S19 above
    # only guards the diagnostic's INPUT (a declared periodicity); this gate
    # asserts the property actually wanted -- that the diagnostic produced a
    # value -- and names which of the diagnostic's three NA paths applies.
    # See check_leaderboard_detection_power_values() roxygen for the full
    # rationale, including why Risk State passed S19 while still landing on
    # NA forever until #726 item 3's calc_metrics() fix.
    targets::tar_target(
      qa_leaderboard_detection_power_values,
      command = {
        check_leaderboard_detection_power_values(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_detection_power_values: S20 passed (every positive-Sharpe row has a detection-power verdict)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every positive-Sharpe Full Period leaderboard strategy has a
    # non-NA deflated_sharpe/dsr_pvalue/k_eff_leaderboard verdict, or a
    # written reason in DEFLATED_SHARPE_EXEMPTIONS (S21, #728 item 4).
    # #728 found deflated_sharpe covered only 4 of 17 strategies -- and of
    # the 8 strategies claiming a positive Full-Period Sharpe, only 1
    # (Factor DRIF) had any multiple-testing correction. #728 items 1+2
    # widened coverage to 11 of 17; #733 widened it further to 16 of 17 by
    # folding the five daily-frequency strategies into the correlation
    # spine via monthly resampling. This gate is what keeps that count from
    # silently regressing. Expected to fail on the current, unrebuilt store
    # until a fresh tar_make() picks up the widened strat_deflated_sharpe --
    # see check_leaderboard_deflated_sharpe_coverage() roxygen for the full
    # rationale and scoping notes.
    targets::tar_target(
      qa_leaderboard_deflated_sharpe_coverage,
      command = {
        check_leaderboard_deflated_sharpe_coverage(leaderboard, DEFLATED_SHARPE_EXEMPTIONS)
        cli::cli_inform(c("v" = "qa_leaderboard_deflated_sharpe_coverage: S21 passed (every positive-Sharpe Full Period strategy has a deflated-Sharpe verdict or a declared exemption)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: the logged trial count K on the leaderboard is one positive
    # whole number on every row (#972 step 1, report-only columns).
    targets::tar_target(
      qa_leaderboard_k_trials_logged,
      command = {
        check_leaderboard_k_trials_logged(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_k_trials_logged: passed (k_trials_logged is one positive whole number, or absent)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: the multiple-testing-corrected detection-power verdict is
    # complete (or documented-exempt) AND never less demanding than the
    # single-test one (S37, #903, detection-power-required.md requirement
    # 5). See check_leaderboard_detection_power_correction() roxygen for
    # the two distinct properties this asserts beyond S20's non-NA check.
    targets::tar_target(
      qa_leaderboard_detection_power_correction,
      command = {
        check_leaderboard_detection_power_correction(leaderboard, DEFLATED_SHARPE_EXEMPTIONS)
        cli::cli_inform(c("v" = "qa_leaderboard_detection_power_correction: S37 passed (multiple-testing-corrected verdict complete and never less demanding than the single-test one)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: the #753 package-source digest mechanism itself is tracking
    # real files (S22). This is a "guard the guard" sanity check, NOT the
    # cross-run staleness detector -- see check_pkg_source_tracked()
    # roxygen above for why that detector cannot live in this pipeline at
    # all (tar_meta()/tar_progress() are unsupported against the store of
    # the pipeline currently running) and instead lives in
    # scripts/check_pkg_staleness.R, run as a scripts/build.sh step.
    targets::tar_target(
      qa_pkg_source_tracked,
      command = {
        check_pkg_source_tracked(pkg_source_files, pkg_source_digest)
        cli::cli_inform(c("v" = sprintf(
          "qa_pkg_source_tracked: S22 passed (%d package source file(s) tracked, digest %s)",
          length(pkg_source_files), substr(pkg_source_digest, 1, 12)
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: net_cagr/cvar_95/credible are jointly present or jointly NA
    # per row (S23, fail-loud-not-null.md) -- see
    # check_leaderboard_cost_metrics_joint_presence() roxygen above for the
    # #637/#640/#641/#643 defect class this closes.
    targets::tar_target(
      qa_leaderboard_cost_metrics_coverage,
      command = {
        check_leaderboard_cost_metrics_joint_presence(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_cost_metrics_coverage: S23 passed (net_cagr/cvar_95/credible jointly present or jointly NA on every row)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: stk_all_comparison has no calendar-month gaps, thin-coverage
    # months are flagged (S24, #656) -- guards against the #656 defect class
    # where a 4-way inner_join chain (the SAME constituents as the #641
    # port_returns defect, S13) silently deleted any month missing from ONE
    # constituent strategy for ALL FOUR. stk_all_comparison feeds
    # stk_all_comparison_plot, published on BOTH leaderboard.qmd and
    # stock-backtest.qmd, and previously had zero instrumentation.
    targets::tar_target(
      qa_stk_all_comparison_coverage,
      command = {
        check_stk_all_comparison_coverage(stk_all_comparison)
        cli::cli_inform(c("v" = "qa_stk_all_comparison_coverage: S24 passed (no calendar-month gaps in stk_all_comparison)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: boot_monthly_returns has no calendar-month gaps, thin-coverage
    # months are flagged (S25, #603/#656) -- guards against the #603 defect
    # class where a 4-way inner_join chain dropped ~1/3 of months AND let
    # the block bootstrap in boot_draws splice non-adjacent calendar months
    # together, defeating serial-dependence-preserving resampling. These
    # intervals feed boot_ci_summary's ci_crosses_zero flag, published on
    # the leaderboard.
    targets::tar_target(
      qa_boot_monthly_returns_coverage,
      command = {
        check_boot_monthly_returns_coverage(boot_monthly_returns)
        cli::cli_inform(c("v" = "qa_boot_monthly_returns_coverage: S25 passed (no calendar-month gaps in boot_monthly_returns)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: no numeric leaderboard column is entirely NA (S26, #668) --
    # renumbered from S24 to S26 when merging with #798's independently
    # added S24 (qa_stk_all_comparison_coverage) / S25
    # (qa_boot_monthly_returns_coverage) -- the property-based
    # generalisation of the two hardcoded all-NA checks that used to live
    # inside check_leaderboard_coverage() (S7): `ssr` and `top5pct_share` by
    # name (#400). #668 found that scoping the check to two column NAMES
    # rather than the PROPERTY "no published metric column has zero non-NA
    # values" left every OTHER numeric column, and every OTHER target,
    # uncovered -- exactly how `ltr_subperiod$sharpe` sat all-NA since
    # inception (#677 defect B) without any gate ever firing. See
    # check_leaderboard_no_all_na_metric() / check_no_all_na_numeric_
    # columns() roxygen above for the full rationale, and
    # LEADERBOARD_ALL_NA_EXEMPT for the (currently empty, documented-only-
    # on-addition) exemption mechanism.
    targets::tar_target(
      qa_leaderboard_no_all_na_metric,
      command = {
        check_leaderboard_no_all_na_metric(leaderboard)
        cli::cli_inform(c("v" = "qa_leaderboard_no_all_na_metric: S26 passed (no numeric leaderboard column is entirely NA)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: CMR effective breadth (n_eff) never falls below the minimum
    # floor on any date holding a position (S27, #751 item F; renumbered
    # twice -- originally S24, then S26 when #806/#668 first landed S24/S25
    # on main, then S27 once #806/#668's OWN final landing independently
    # took S26 for qa_leaderboard_no_all_na_metric above). n_eff is
    # salvaged from the closed #765 branch (see hd_commodity_mr_portfolio()
    # roxygen, packages/historicaldata/R/commodities_mean_reversion.R) and
    # wired here against the LIVE tercile construction, not the
    # rank-weighted one #765 proposed (that item was decided against on
    # #765 -- see the #751 comment thread).
    targets::tar_target(
      qa_cmr_effective_breadth,
      command = {
        check_cmr_effective_breadth(list(
          `1m` = cmr_portfolio_1m,
          `3m` = cmr_portfolio_3m,
          `6m` = cmr_portfolio_6m
        ))
        cli::cli_inform(c("v" = "qa_cmr_effective_breadth: S27 passed (n_eff >= floor on every date holding a position, all 3 CMR lookback partitions)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: each daily-native strategy's declared ann_factor reconciles
    # against its own observed date frequency (S28, #719 Layer 3) --
    # pipeline-wide backstop, independent of whether any individual
    # strategy's own metrics code calls a periodicity guard. Scoped to the
    # five daily-native strategies collected in strat_returns_daily_native
    # (R/plan_strategy_correlation.R, #733); see
    # check_strategy_periodicity_reconciliation()'s roxygen above for why
    # the eleven monthly-native strategies are not (yet) in scope.
    targets::tar_target(
      qa_strategy_periodicity_reconciliation,
      command = {
        check_strategy_periodicity_reconciliation(
          strat_returns_daily_native,
          STRATEGY_OBS_ANN_FACTOR
        )
        cli::cli_inform(c("v" = paste0(
          "qa_strategy_periodicity_reconciliation: S28 passed (declared ",
          "ann_factor reconciles with observed date frequency for all ",
          "daily-native strategies; known exceptions in ",
          "PERIODICITY_RECONCILIATION_EXEMPT run in warn-mode)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: leaderboard metrics are not physically impossible (S29,
    # #719 Layer 1 -- Red tier). vol <= 0, max_dd < -100%, |sharpe| > 5, or
    # implied years (months / obs_ann_factor) > 100 -- see #717 for the
    # worked case that motivated the last of these (566 implied years from
    # a mis-annualised daily series).
    targets::tar_target(
      qa_leaderboard_plausibility_red,
      command = {
        check_leaderboard_plausibility_red(leaderboard, STRATEGY_OBS_ANN_FACTOR)
        cli::cli_inform(c("v" = paste0(
          "qa_leaderboard_plausibility_red: S29 passed (no physically ",
          "impossible vol/max_dd/sharpe/implied-years values, #719 Layer 1)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: peer-relative plausibility AMBER outliers are acknowledged,
    # or this gate stays in STAGED report-only mode (S30, #719 Layer 1 --
    # Amber tier). See check_leaderboard_plausibility_amber()'s roxygen for
    # the staging rationale and the HD_ENFORCE_PLAUSIBILITY_AMBER escalation
    # switch. Deliberately does NOT fail the pipeline by default: #719 asks
    # for this gate to be run once against the full, real leaderboard
    # before anything is acknowledged, and this repo has two existing
    # precedents (#738's CMR periodicity_check warn-mode,
    # scripts/check_dashboard_freshness.R's HD_FAIL_ON_STALE_DASHBOARDS) for
    # staging a new check exactly this way.
    targets::tar_target(
      qa_leaderboard_plausibility_amber,
      command = {
        check_leaderboard_plausibility_amber(leaderboard, LEADERBOARD_PLAUSIBILITY_ACKNOWLEDGED)
        cli::cli_inform(c("v" = paste0(
          "qa_leaderboard_plausibility_amber: S30 ran (STAGED report-only ",
          "unless HD_ENFORCE_PLAUSIBILITY_AMBER=1 -- see cli_inform/cli_warn ",
          "output above for any flags, #719 Layer 1)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: no strategy receives allocator gross above 1.0x while
    # detection-underpowered or unverified (S31, #626/#719 Layer 2 narrow
    # slice, detection-power-required.md's allocation-gating rule). This is
    # NOT the full Layer 2 provenance checklist (#719) -- only the
    # detection-power slice of it; the remaining provenance facts remain
    # separately scoped and are not enforced here.
    targets::tar_target(
      qa_leverage_gross_detection_gate,
      command = {
        check_leverage_gross_detection_gate(leverage_allocator_gross, leaderboard)
        cli::cli_inform(c("v" = paste0(
          "qa_leverage_gross_detection_gate: S31 passed (no detection-",
          "underpowered/unverified strategy above 1.0x allocator gross, ",
          "#626/#719 Layer 2 narrow slice)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: Markov transition-matrix diagonal dominance for the risk-state
    # classifier (S32, #838, detection-power-required.md-style persistence
    # check). Asserts each observed state's P(stay) exceeds the naive
    # 1/n_states random baseline -- a classifier whose transition matrix is
    # ~uniform is not detecting persistence, it's noise. Checked against
    # rsc_regime$regime (R/plan_risk_state.R, #51, benign/cautious/hostile).
    # regime_classification$regime (R/plan_regime.R, #34) is left for a
    # follow-up -- see #838 PR body deferred items.
    targets::tar_target(
      qa_markov_diagonal_dominance,
      command = {
        check_markov_diagonal_dominance(rsc_regime$regime, label = "rsc_regime$regime")
        cli::cli_inform(c("v" = paste0(
          "qa_markov_diagonal_dominance: S32 passed (every observed state's ",
          "persistence exceeds the 1/n_states random baseline, #838)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every composite (leg_count > 1) registry strategy has a
    # manufactured-Sharpe calibration annotation (S33, #839). Sibling to
    # S20/S21 (trial-count multiple-testing axis) -- this covers the
    # DISTINCT leg-blending axis neither of those gates targets. Reads the
    # registry directly (bt.strategy/bt.diagnostic), not the leaderboard
    # target -- threading leg_count through the leaderboard pipeline and
    # any dashboard rendering of it is out of scope for this bounded first
    # slice (#839; see check_registry_leg_count_calibration() /
    # .run_qa_registry_leg_count_calibration() roxygen above). Skips
    # (report-only, not a failure) when no registry.duckdb file exists yet
    # -- genuinely not-yet-applicable, not a defect.
    targets::tar_target(
      qa_registry_leg_count_calibration,
      command = {
        .run_qa_registry_leg_count_calibration()
        cli::cli_inform(c("v" = paste0(
          "qa_registry_leg_count_calibration: S33 passed (every composite/",
          "leg_count>1 registry strategy has a manufactured-Sharpe ",
          "calibration annotation, or none is registered yet)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: bdbb_tail_predict() (packages/historicaldata/R/bdbb.R) never
    # scores a return at or before the window_end it is meant to predict
    # (S34, #868). Runs against the live SOL/USD pipeline output
    # (bdbb_sol_fit/bdbb_sol_data, R/plan_bdbb_sol.R) using the SAME
    # returns_df construction bdbb_sol_tail_predict already uses, so this
    # gate exercises the real join, not a synthetic one.
    targets::tar_target(
      qa_bdbb_no_lookahead,
      command = {
        returns_df <- bdbb_sol_data |>
          dplyr::arrange(time) |>
          dplyr::mutate(log_ret = log(close / dplyr::lag(close))) |>
          dplyr::select(time, log_ret)
        result <- bdbb_tail_predict(bdbb_sol_fit, returns_df)
        scored <- attr(result, "bdbb_scored_windows")
        check_bdbb_no_lookahead(scored)
        n_scored <- sum(!is.na(scored$next_time))
        cli::cli_inform(c("v" = paste0(
          "qa_bdbb_no_lookahead: S34 passed (", n_scored, " scored windows, ",
          "every scored return strictly after window_end, #868)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: every mom_prepeak-gauntlet return-series recomputation
    # charges the same GC borrow rate as the published mom_prepeak/
    # mom_postpeak/mom_combined targets (S35, #800). #676's own commit
    # message named this an "apples-to-oranges gap ... deliberately left
    # for a separate decision" -- this gate is that decision, enforced.
    targets::tar_target(
      qa_mom_prepeak_gauntlet_borrow_consistency,
      command = {
        check_mom_prepeak_gauntlet_borrow_consistency(
          here::here("R", "plan_mom_prepeak_gauntlet.R")
        )
        cli::cli_inform(c("v" = paste0(
          "qa_mom_prepeak_gauntlet_borrow_consistency: S35 passed (every ",
          "gauntlet return-series recomputation charges the published ",
          "borrow rate, #800)"
        )))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: no numeric column is entirely NA across the metrics-registry
    # + subperiod targets outside `leaderboard`'s S26 coverage (S36, #668
    # deferred item 1) -- #691's `ltr_subperiod$sharpe` all-NA-since-
    # inception incident (#677 defect B) is the motivating case: neither a
    # leaderboard input (S26) nor a registry-writer target (S11) covered it.
    #
    # tar_target_raw + explicit deps (matching the dv_join_key_types pattern,
    # docs/_targets.R) rather than a literal `list(mf_metrics = mf_metrics,
    # ...)` block (the S11/qa_metric_window_bounds pattern) -- the covered
    # set here is the UNION of S11_METRICS_REGISTRY (reused, not re-hand-
    # typed -- see #668's own comment thread: "iterate S11_METRICS_REGISTRY
    # ... and abort on any all-NA numeric column in any registered metrics
    # target") and discover_subperiod_targets() (a real source-code scan of
    # R/plan_*.R for `tar_target(<name>_subperiod, ...)` definitions), so it
    # is computed once (qa_metrics_registry_all_na_deps, above) instead of
    # hand-edited on every widening. Both source lists abort loud if empty
    # (fail-loud-not-null.md Pattern 5) -- see check_metrics_registry_no_
    # all_na()'s own defence-in-depth check for the same property.
    #
    # Renumbered S35 -> S36 during rebase onto main (#898, #668): PR #897
    # merged to main first and independently claimed S35 for
    # qa_mom_prepeak_gauntlet_borrow_consistency (#800) above. S36 is the
    # next free number in the R/plan_qa_gates.R sequence at rebase time.
    targets::tar_target_raw(
      "qa_metrics_registry_no_all_na",
      command = quote({
        registry_names <- sort(unique(c(
          names(S11_METRICS_REGISTRY),
          discover_subperiod_targets()
        )))
        check_metrics_registry_no_all_na(registry_names)
        cli::cli_inform(c("v" = paste0(
          "qa_metrics_registry_no_all_na: S36 passed (", length(registry_names),
          " target(s) checked: ", paste(registry_names, collapse = ", "),
          ", no numeric column entirely NA, #668)"
        )))
        TRUE
      }),
      deps = qa_metrics_registry_all_na_deps,
      cue = targets::tar_cue(mode = "always")
    ),


    # QA gate: OLMAR-1's window parameter (centre = olmar_params$window)
    # sits in a dense-neighbourhood PLATEAU, not an isolated PEAK (S39,
    # #849 -- Bollinger's stated practice: "if a 20-day moving average
    # works but 16, 17, 18, 19, 21, 22, 23 and 24 don't produce broadly
    # similar behaviour, the system gets thrown out"). Read-only evidence
    # gathered against the live store before this gate was wired (2026-09,
    # #849 PR body): windows 21-29 around the production window=25 give
    # Sharpe 0.7555-0.8117 (min_retention_ratio=0.969, cv=0.021) -- a
    # comfortable plateau, so this gate's HARD ABORT default (see
    # check_param_neighbourhood()'s roxygen, #849 item 2) does not
    # currently fire. OLMAR-1 is one of only two strategies (#726) whose
    # current sample clears hd_detection_power() -- i.e. a strategy where
    # a sharp overfit peak would otherwise be easy to mistake for genuine,
    # statistically-detectable edge -- making it exactly the "few,
    # interpretable parameters" case #849 item 3 asks this stricter check
    # to target first.
    targets::tar_target(qa_olmar_window_neighbourhood, {
      sharpes <- compute_olmar_window_neighbourhood_sharpes(
        olmar_prices, olmar_params, daily_rf
      )
      verdict <- check_param_neighbourhood(
        windows        = as.integer(names(sharpes)),
        sharpes        = unname(sharpes),
        centre         = olmar_params$window,
        strategy_label = "OLMAR-1"
      )
      cli::cli_inform(c("v" = paste0(
        "qa_olmar_window_neighbourhood: S39 verdict=", verdict$verdict,
        " (reason=", verdict$reason, ", centre=", verdict$centre,
        " sharpe=", round(verdict$centre_metric, 3),
        ", min_retention_ratio=", round(verdict$min_retention_ratio, 3),
        ", cv=", round(verdict$cv, 3), ", n_neighbours=", verdict$n_neighbours,
        ", #849)"
      )))
      verdict
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: search-size transparency for every strategy family with a
    # multiverse/specification-curve trial population (S38, #558 Gap G5).
    # "So the search size behind every published Sharpe is visible" --
    # reports, per family, how many variants were tried, how many survive
    # the min_trades screen (#558 Gap G2, hd_trial_sharpe_var()), and how
    # many still test significant once deflated against that population's
    # own K/V hurdle (see build_search_funnel_table()'s "Deflation-survival
    # approximation" roxygen section for why that last stage is an
    # approximation, not an exact hd_deflated_sharpe() call). Aborts on an
    # internally inconsistent funnel (a stage larger than the one before
    # it) or an empty registered-family set -- both would mean the
    # REPORTING is broken, not that a strategy failed a test.
    #
    # Numbered S38: S37 (#905) and S39 (#849) are already taken by other
    # gates in this file -- S38 is the next free number that avoids
    # colliding with either.
    targets::tar_target(qa_search_funnel, {
      funnel <- build_search_funnel_table(list(
        drif        = drif_multiverse,
        avoid_worst = aw_multiverse
      ))
      check_search_funnel(funnel)
      cli::cli_inform(c("v" = paste0(
        "qa_search_funnel: S38 passed -- ",
        paste(sprintf(
          "%s: %d tried / %d passed min-trades / %s survived deflation",
          funnel$family, funnel$n_tried, funnel$n_min_trades_pass,
          ifelse(is.na(funnel$n_deflation_survivors), "NA",
                 as.character(funnel$n_deflation_survivors))
        ), collapse = "; "),
        " (#558)"
      )))
      funnel
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: P(true Sharpe > 0) coverage (or documented exemption) and
    # single-test/corrected monotonicity (S40, #851). See
    # check_leaderboard_prob_sharpe_positive() roxygen above for the full
    # rationale and how this complements (not duplicates) S20/S37's
    # detection-power gates for the DIFFERENT hd_prob_sharpe_positive()
    # statistic.
    targets::tar_target(
      qa_leaderboard_prob_sharpe_positive,
      command = {
        check_leaderboard_prob_sharpe_positive(leaderboard, DEFLATED_SHARPE_EXEMPTIONS)
        cli::cli_inform(c("v" = "qa_leaderboard_prob_sharpe_positive: S40 passed (P(true Sharpe > 0) verdict complete and single-test/corrected values are monotone)"))
        TRUE
      },
      cue = targets::tar_cue(mode = "always")
    ),

    # QA gate: selection-before-OOS (S41, #910 item 1) -- "From Alpha
    # Signals to Portfolio"'s single most important rule: a feature/factor/
    # parameter set must be selected on data that STRICTLY PREDATES the
    # first out-of-sample bar. See SELECTION_WALK_FORWARD_REGISTRY's roxygen
    # for why the six walk-forward strategies there are PASS by
    # construction (verified from source, not re-executed here), and
    # check_selection_before_oos()'s roxygen for why this gate is STAGED
    # (report-only) rather than a hard abort on its first landing.
    #
    # Single-shot strategies (selected ONCE, not re-selected every step)
    # are checked LIVE against the current store:
    #   - CMR best-lookback selection: FIXED 2026-09-27 (S41's own first
    #     landing found this FAIL -- see git history for the pre-fix
    #     comment). cmr_summary's max-Sharpe pick over the FULL, unsplit
    #     cmr_portfolio_1m/3m/6m series was a genuine instance of the
    #     article's "full-sample selection trap" (#910 gap map row 4),
    #     replicated (not re-derived independently) at FOUR call sites --
    #     .norm_cmr()/.norm_cmr_conditioned() (R/plan_leaderboard.R),
    #     borrow_sensitivity_sweep (R/plan_cost_convention.R), and
    #     strat_returns_daily_native (R/plan_strategy_correlation.R, both
    #     the plain and conditioned CMR series). Owner decision 2026-09-27:
    #     R/plan_commodities_mean_reversion.R's .cmr_select_pre_oos_lookback()
    #     is now the ONE shared selection function -- it recomputes Sharpe
    #     per lookback using ONLY rows strictly before
    #     bt_partitions$macro$test_start, so cutoff_date below (the max date
    #     actually used across all three candidates' pre-OOS windows) is
    #     ALWAYS < first_oos_date BY CONSTRUCTION. All four call sites above
    #     now read cmr_selection$chosen / cmr_selection_conditioned$chosen
    #     instead of re-deriving their own full-sample pick, so fixing the
    #     root cause fixes all four at once; only the root cause is
    #     registered here (both the plain and conditioned variant, since
    #     #751/#901 added the SAME full-sample trap to the conditioned
    #     path) to avoid multiply-counting one design decision as separate
    #     findings.
    #   - Portfolio combination weights (PSO and HRP, R/plan_portfolio_
    #     opt.R): both already correctly restrict to
    #     `port_returns |> filter(date <= stk_params$is_end)` before
    #     optimising -- included here as live-verified PASS examples
    #     alongside the walk-forward registry, not because either was
    #     suspected of a violation.
    targets::tar_target(qa_selection_before_oos, {
      single_shot <- tibble::tibble(
        strategy = c(
          "CMR best-lookback selection (cmr_selection -> .norm_cmr / borrow_sensitivity_sweep / strat_returns_daily_native)",
          "CMR Conditioned best-lookback selection (cmr_selection_conditioned -> .norm_cmr_conditioned / strat_returns_daily_native)",
          "Portfolio combination weights, PSO (port_optimal_weights)",
          "Portfolio combination weights, HRP (port_hrp_weights)"
        ),
        cutoff_date = as.Date(c(
          cmr_selection$cutoff_date, cmr_selection_conditioned$cutoff_date,
          stk_params$is_end, stk_params$is_end
        )),
        first_oos_date = as.Date(c(
          cmr_selection$first_oos_date, cmr_selection_conditioned$first_oos_date,
          stk_params$test_start, stk_params$test_start
        )),
        evidence = c(
          "R/plan_commodities_mean_reversion.R's .cmr_select_pre_oos_lookback() (cmr_selection target, S41/#910/#917 fix, 2026-09-27) picks the max-Sharpe lookback using ONLY cmr_portfolio_1m/3m/6m rows strictly before bt_partitions$macro$test_start",
          "R/plan_commodities_mean_reversion.R's .cmr_select_pre_oos_lookback() (cmr_selection_conditioned target), the SAME pre-OOS fix applied to the regime-conditioned CMR variant (#751/#901)",
          "R/plan_portfolio_opt.R:84-85 -- train <- port_returns |> filter(date <= stk_params$is_end); PSO optimises on train only",
          "R/plan_portfolio_opt.R:183-184 -- train <- port_returns |> filter(date <= stk_params$is_end); HRP weights computed on train only"
        )
      )

      verdict_tbl <- build_selection_before_oos_table(single_shot)
      check_selection_before_oos(verdict_tbl)
      cli::cli_inform(c("i" = paste0(
        "qa_selection_before_oos: S41 ran (STAGED report-only unless ",
        "HD_ENFORCE_SELECTION_BEFORE_OOS=1) -- ",
        sum(verdict_tbl$verdict == "PASS"), " PASS / ",
        sum(verdict_tbl$verdict == "FAIL"), " FAIL / ",
        sum(verdict_tbl$verdict == "INDETERMINATE"), " INDETERMINATE ",
        "of ", nrow(verdict_tbl), " (#910 item 1)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: leaderboard strategy source traceability (S42, Refs #813) --
    # a leaderboard row's published metrics must trace to that strategy's
    # OWN return series, never to a lookalike/hindsight scenario computed
    # by a different target. See S42_TRACEABILITY_REGISTRY's roxygen for
    # scope and why this is a targeted, extensible registry rather than a
    # fully generic per-row source-declaration mechanism.
    targets::tar_target(qa_leaderboard_strategy_traceability, {
      verdict_tbl <- build_leaderboard_traceability_table(
        leaderboard, aw_practical_backtest, aw_daily_rf, aw_metrics
      )
      check_leaderboard_strategy_traceability(verdict_tbl)
      cli::cli_inform(c("v" = paste0(
        "qa_leaderboard_strategy_traceability: S42 passed -- ",
        nrow(verdict_tbl), " metric(s) traced to Avoid Worst's own return ",
        "series, none matching the aw_metrics hindsight decoy (Refs #813)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: DSR window coverage (S43, Refs #937, #919) -- the observation
    # count strat_deflated_sharpe scored each strategy over (T_obs) must equal
    # the leaderboard's Full-Period `months` for that strategy, or be on
    # S43_DSR_WINDOW_ALLOWLIST with a written reason. Origin: Factor MAX was
    # scored over 193 months by the DSR path and 740 by the leaderboard
    # because strat_returns_wide inherited port_returns' stock-bounded spine.
    # FAIL, INDETERMINATE and PASS are distinct outcomes (own abort classes);
    # the summary line carries all three counts and the number examined.
    targets::tar_target(qa_dsr_window_coverage, {
      verdict_tbl <- check_dsr_coverage(
        build_dsr_coverage_table(leaderboard, strat_deflated_sharpe)
      )
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_dsr_window_coverage: S43 passed -- ", s[["pass"]], " pass / ",
        s[["fail"]], " fail / ", s[["indeterminate"]], " indeterminate; ",
        s[["examined"]], " strateg", ifelse(s[["examined"]] == 1L, "y", "ies"),
        " examined, ", s[["stale"]], " stale allow-list entr",
        ifelse(s[["stale"]] == 1L, "y", "ies"), " (Refs #937, #919)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: DSR p-value vs prob_sharpe_positive (S44, Refs #919, #937) --
    # per Full-Period row, 1 - dsr_pvalue <= prob_sharpe_positive. NA prob on
    # a negative-Sharpe row is "not applicable"; NA on a positive-Sharpe row
    # is "not computed" (a defect); a missing dsr_pvalue is INDETERMINATE.
    targets::tar_target(qa_psr_vs_dsr, {
      verdict_tbl <- check_psr_vs_dsr(build_psr_vs_dsr_table(leaderboard))
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_psr_vs_dsr: S44 passed -- ", s[["pass"]], " pass / ", s[["fail"]],
        " fail / ", s[["not_computed"]], " not computed / ", s[["not_applicable"]],
        " not applicable / ", s[["indeterminate"]], " indeterminate; ",
        s[["examined"]], " row(s) examined (Refs #919, #937)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: leaderboard Sharpe vs DSR-path Sharpe on the same rf basis
    # (S49, Refs #937 Phase 3 item 3). Geometric <= arithmetic on one basis,
    # so a leaderboard Sharpe above the annualised DSR-path Sharpe means the
    # two deduct rf differently. FAIL / INDETERMINATE are distinct outcomes.
    targets::tar_target(qa_sharpe_basis, {
      verdict_tbl <- check_sharpe_basis(
        build_sharpe_basis_table(leaderboard, strat_deflated_sharpe)
      )
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_sharpe_basis: S49 passed -- ", s[["pass"]], " pass / ", s[["fail"]],
        " fail / ", s[["indeterminate"]], " indeterminate; ", s[["examined"]],
        " strateg", ifelse(s[["examined"]] == 1L, "y", "ies"), " examined (Refs #937)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: every vocabulary label the leaderboard and the S11 metrics
    # registry targets emit resolves through resolve_entity() to an allowed
    # glossary value (S45, Refs #668). Same literal-list pattern as S11
    # (targets' static analysis needs each surface as a real dependency edge)
    # and the same registry/list consistency guard. Calendar sub-period
    # targets (`*_subperiod`, labels like "2008-2019") are a different
    # vocabulary and deliberately not passed in.
    targets::tar_target(qa_vocab_resolution, {
      surfaces <- list(
        leaderboard      = leaderboard,
        mf_metrics       = mf_metrics,
        ev_metrics       = ev_metrics,
        rsc_metrics      = rsc_metrics,
        aw_metrics       = aw_metrics,
        mr_metrics       = mr_metrics,
        rafi_metrics     = rafi_metrics,
        fip_comparison   = fip_comparison,
        eur_results      = eur_results,
        eur_comparison   = eur_comparison,
        eur_ciss_results = eur_ciss_results
      )
      check_s11_registry_consistency(names(S11_METRICS_REGISTRY),
                                     setdiff(names(surfaces), "leaderboard"))
      verdict_tbl <- check_vocab_resolution(
        build_vocab_resolution_table(surfaces, load_glossary(), load_entity_resolution())
      )
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_vocab_resolution: S45 passed -- ", s[["pass"]], " pass / ", s[["fail"]],
        " fail / ", s[["indeterminate"]], " indeterminate; ", s[["examined"]],
        " label(s) examined on ", s[["surfaces"]], " surface(s) (Refs #668)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: OLMAR-1 declared universe == price-matrix universe (S48, Refs
    # #976, #977). Fails if a declared ticker silently vanished from the matrix.
    targets::tar_target(qa_olmar_universe, {
      verdict_tbl <- check_olmar_universe(
        build_olmar_universe_table(olmar_params$tickers,
                                   setdiff(colnames(olmar_prices), "date"))
      )
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_olmar_universe: S48 passed -- ", s[["pass"]], " pass / ", s[["fail"]],
        " fail / ", s[["indeterminate"]], " indeterminate; ", s[["examined"]],
        " ticker(s) examined (Refs #976, #977)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: no research-log hypotheses uuid repeats (S46, Refs #968). Reads
    # the log at hd_rlog_path() AFTER olmar_research_log has written (the
    # reference below is the dependency edge). One known historical repeat is
    # carried by S46_RLOG_DUP_ALLOWLIST with a stated reason and row cap.
    targets::tar_target(qa_rlog_hypothesis_uuid, {
      olmar_research_log  # dependency edge: run after the writer
      verdict_tbl <- check_rlog_uuid_unique(
        build_rlog_uuid_table(hd_rlog_query("hypotheses"))
      )
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_rlog_hypothesis_uuid: S46 passed -- ", s[["pass"]], " pass (",
        s[["allowed"]], " allow-listed) / ", s[["fail"]], " fail / ",
        s[["indeterminate"]], " indeterminate; ", s[["examined"]],
        " distinct uuid(s) examined (Refs #968)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: build code names no research-log writer (S47, Refs #968 option
    # c). Static scan of R/*.R and docs/_targets.R; the explicit commit function
    # is allow-listed and may not be named by any other function.
    targets::tar_target(qa_rlog_build_readonly, {
      files <- c(
        list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE),
        here::here("docs", "_targets.R")
      )
      verdict_tbl <- check_rlog_build_readonly(build_rlog_writer_table(files))
      s <- attr(verdict_tbl, "summary")
      cli::cli_inform(c("v" = paste0(
        "qa_rlog_build_readonly: S47 passed -- ", s[["pass"]], " pass / ",
        s[["fail"]], " fail / ", s[["indeterminate"]], " indeterminate; ",
        s[["examined"]], " file(s) scanned (Refs #968)"
      )))
      verdict_tbl
    }, cue = targets::tar_cue(mode = "always")),

    # QA gate: no docs/*.qmd symbol link into project source lacks #L<n>, and no
    # #L<n> anchor is stale (S50, Refs #631). Source-level, so it needs no
    # render; whole-file references (link text a file name or prose) are exempt.
    targets::tar_target(qa_no_bare_source_urls, {
      hits <- check_no_bare_source_urls(here::here("docs"), here::here())
      if (nrow(hits) > 0L) {
        msgs <- .qa_cli_escape(sprintf("  S50: %s:%d %s -- %s",
          basename(hits$file), hits$line, hits$kind, hits$url))
        cli::cli_abort(c(
          "x" = "qa_no_bare_source_urls (S50): {nrow(hits)} source link(s) lack a #L<n> anchor or have a stale one:",
          stats::setNames(msgs, rep("i", length(msgs))),
          "i" = "Anchor symbol links to the definition line (mermaid-click-anchors rule; Refs #631)."
        ), class = "qa_s50_fail")
      }
      cli::cli_inform(c("v" = "qa_no_bare_source_urls: S50 passed (0 bare/stale source links in docs/*.qmd)"))
      nrow(hits)
    }, cue = targets::tar_cue(mode = "always"))
  )
}
