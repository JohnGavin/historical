# Research harness, part 1 (#1270): a study is one YAML file; its trials are the full cross
# product of its grids, each with a fixed id.
#
# Unknown or missing fields abort. A trial id is the SHA-256 of the canonical JSON of its
# settings; the study hash covers every trial id AND every field that is not a grid, so any
# reworded claim, rule or assumption is a different study. For `markets: liquid_crypto` the
# values of the market rule file are copied into the study (`market_rule`) and so are covered
# too: a changed rule is a different study. Whatever the engine would abort on in the study
# file itself (a fractional delay, horizon or look-back, a negative spread) is refused at read
# time, before anything is logged. The code version (the commit) is recorded in log rows and
# the report but is in no id or hash.

# Fields of a study file, with the kind each must be. One home.
.HX_STUDY_FIELDS <- c(
  name = "string", claim = "string", null = "string", predictor = "string",
  mechanism = "string", counterparty = "string", kill_criterion = "string",
  reviewer = "string", block_length = "number", markets = "markets", bar = "string",
  from = "date", to = "date", horizons = "numbers", strategy = "string",
  params = "grid", costs = "numbers", delay = "numbers", capital_usd = "number",
  version = "string", primary = "list", benchmark = "string", metric = "string",
  expected_effect = "number", decision_rule = "string", half_spread_bps = "list",
  fee_tier = "number", assumptions = "strings"
)

# Fields that are grids: their values live in the trial ids, not in the study hash's body.
.HX_GRID_FIELDS <- c("params", "horizons", "costs", "delay")

.hx_sort_list <- function(x) {
  if (is.list(x)) {
    if (!is.null(names(x))) x <- x[order(names(x))]
    return(lapply(x, .hx_sort_list))
  }
  x
}

#' Canonical JSON: keys sorted at every level, numbers at full precision
#' @noRd
hx_canonical_json <- function(x) {
  as.character(jsonlite::toJSON(.hx_sort_list(x), auto_unbox = TRUE, digits = NA,
                                null = "null", na = "null"))
}

hx_sha256 <- function(text) digest::digest(text, algo = "sha256", serialize = FALSE)

.hx_is_num <- function(x) is.numeric(x) && length(x) >= 1L && !anyNA(x) && all(is.finite(x))

# Whole numbers of at least 1 (a day count). A fraction would be used as a fractional index
# and silently truncated, so it is refused here, before anything is logged.
.hx_whole_ge1 <- function(x) {
  is.numeric(x) && length(x) >= 1L && !anyNA(x) && all(is.finite(x)) &&
    all(x >= 1) && all(x == round(x))
}

#' The market rule in one fixed form (sorted by key, plain numbers)
#' @param rule From [hx_read_rule()].
#' @noRd
hx_rule_canonical <- function(rule) {
  need <- c("min_median_traded_usd", "window_days", "crypto_top_n", "min_bars")
  if (!is.list(rule) || !setequal(names(rule), need)) {
    cli::cli_abort(c("x" = "The market rule must hold exactly the keys {.val {need}}."))
  }
  lapply(rule[order(names(rule))], as.numeric)
}

#' Read and check one study file
#'
#' When `markets` is "liquid_crypto" the values of the market rule (the committed
#' data/harness/market_rule.csv, or `rule`) are copied into the study as `market_rule`, so
#' the study hash and the sealed sample spec cover them: a different rule is a different
#' study.
#' @param path YAML file.
#' @param rule From [hx_read_rule()]; default the committed rule file.
#' @return Named list of the fields; `from` and `to` are Dates.
#' @noRd
hx_read_study <- function(path, rule = NULL) {
  if (!file.exists(path)) {
    cli::cli_abort(c("x" = "Study file {.file {path}} does not exist."))
  }
  s <- yaml::read_yaml(path)
  if (!is.list(s) || is.null(names(s))) {
    cli::cli_abort(c("x" = "{.file {path}} is not a mapping of fields."))
  }
  need <- names(.HX_STUDY_FIELDS)
  unknown <- setdiff(names(s), need)
  missing <- setdiff(need, names(s))
  if (length(unknown) > 0L || length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = "{.file {path}} has the wrong fields.",
      "i" = if (length(unknown) > 0L) "Unknown: {.field {unknown}}.",
      "i" = if (length(missing) > 0L) "Missing: {.field {missing}}."
    ))
  }
  bad <- character()
  for (f in need) {
    v <- s[[f]]
    kind <- .HX_STUDY_FIELDS[[f]]
    ok <- switch(kind,
      string  = is.character(v) && length(v) == 1L && !is.na(v) && nzchar(trimws(v)),
      strings = is.character(unlist(v)) && length(v) >= 1L,
      number  = is.numeric(v) && length(v) == 1L && is.finite(v),
      numbers = .hx_is_num(unlist(v)),
      date    = length(v) == 1L && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", as.character(v)) &&
                !is.na(as.Date(as.character(v), format = "%Y-%m-%d")),
      markets = is.character(unlist(v)) && length(unlist(v)) >= 1L,
      grid    = is.list(v) && !is.null(names(v)) && length(v) >= 1L &&
                all(vapply(v, function(g) .hx_is_num(unlist(g)), logical(1))),
      list    = is.list(v) && !is.null(names(v)) && length(v) >= 1L
    )
    if (!isTRUE(ok)) bad <- c(bad, f)
  }
  if (length(bad) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}}: wrong type or empty value for {.field {bad}}."))
  }
  s$from <- as.Date(as.character(s$from))
  s$to <- as.Date(as.character(s$to))
  if (s$from > s$to) {
    cli::cli_abort(c("x" = "{.field from} is after {.field to}."))
  }
  hx_check_version(s$version)
  if (!identical(s$bar, "1d")) {
    cli::cli_abort(c("x" = "{.field bar} must be {.val 1d}; shorter bars are not built.", "i" = "Got {.val {s$bar}}."))
  }
  if (!identical(s$benchmark, "equal_weight_reset")) {
    cli::cli_abort(c("x" = "{.field benchmark} must be {.val equal_weight_reset}.", "i" = "Got {.val {s$benchmark}}."))
  }
  if (any(names(s$params) %in% c("horizon", "cost", "delay", "strategy"))) {
    cli::cli_abort(c("x" = "A parameter may not be named {.val horizon}, {.val cost}, {.val delay} or {.val strategy}."))
  }
  # Everything the engine would abort on later is refused here, before any log row exists
  # (a logged study is final: correcting the file would be a different study).
  for (f in c("delay", "horizons")) {
    if (!.hx_whole_ge1(unlist(s[[f]]))) {
      cli::cli_abort(c(
        "x" = "{.field {f}} must be whole numbers of at least 1.",
        "i" = "Got {.val {unlist(s[[f]])}}."
      ))
    }
  }
  if ("lookback" %in% names(s$params) && !.hx_whole_ge1(unlist(s$params$lookback))) {
    cli::cli_abort(c(
      "x" = "{.field lookback} must be whole numbers of at least 1.",
      "i" = "Got {.val {unlist(s$params$lookback)}}."
    ))
  }
  if (any(unlist(s$costs) <= 0)) {
    cli::cli_abort(c("x" = "{.field costs} must be above 0.", "i" = "Got {.val {unlist(s$costs)}}."))
  }
  if (!.hx_whole_ge1(s$block_length)) {
    cli::cli_abort(c("x" = "{.field block_length} must be a whole number of at least 1.",
                     "i" = "Got {.val {s$block_length}}."))
  }
  if (s$capital_usd <= 0) {
    cli::cli_abort(c("x" = "{.field capital_usd} must be above 0.", "i" = "Got {.val {s$capital_usd}}."))
  }
  hs <- unlist(s$half_spread_bps)
  if (!is.numeric(hs) || is.null(names(hs)) || !all(nzchar(names(hs))) || anyNA(hs) ||
      !all(is.finite(hs)) || any(hs < 0)) {
    cli::cli_abort(c(
      "x" = "{.field half_spread_bps} must name each asset class with a number of at least 0.",
      "i" = "Got {.val {hs}}."
    ))
  }
  s$markets <- unlist(s$markets)
  s$horizons <- unlist(s$horizons); s$costs <- unlist(s$costs); s$delay <- unlist(s$delay)
  s$params <- lapply(s$params, unlist)
  s$assumptions <- unlist(s$assumptions)
  if (identical(s$markets, "liquid_crypto")) {
    s$market_rule <- hx_rule_canonical(if (is.null(rule)) hx_read_rule() else rule)
  }
  s
}

# A study over "liquid_crypto" must carry the rule values that decide which coins that means.
.hx_need_rule <- function(study) {
  if (identical(study$markets, "liquid_crypto") && is.null(study$market_rule)) {
    cli::cli_abort(c(
      "x" = "A study over {.val liquid_crypto} must carry the market rule it was built with.",
      "i" = "Read it with hx_read_study(), which copies the rule file's values into the study."
    ))
  }
  invisible(study)
}

#' The commit the code is at (the code version of a run)
#'
#' Recorded in the log rows of a study and in its report; never part of a trial id, the
#' parameters of a trial or the study hash.
#' @param root Repository root.
#' @return 40-character lowercase commit hash; aborts when it cannot be read.
#' @noRd
hx_code_version <- function(root = here::here()) {
  out <- suppressWarnings(system2("git", c("-C", root, "rev-parse", "HEAD"),
                                  stdout = TRUE, stderr = FALSE))
  st <- attr(out, "status")
  if ((!is.null(st) && st != 0L) || length(out) != 1L || !grepl("^[0-9a-f]{40}$", out)) {
    cli::cli_abort(c("x" = "Could not read the commit hash of the code.",
                     "i" = "{.code git -C <root> rev-parse HEAD} did not give one 40-character hash."))
  }
  out
}

.hx_check_code_version <- function(code_version) {
  if (!is.character(code_version) || length(code_version) != 1L || is.na(code_version) ||
      !grepl("^[0-9a-f]{40}$", code_version)) {
    cli::cli_abort(c("x" = "{.arg code_version} must be a 40-character lowercase commit hash."))
  }
  invisible(code_version)
}

#' Whether the git tree has uncommitted changes
#'
#' A failed `git status` is not "clean": it aborts.
#' @return List: `clean` (logical) and `dirty` (the porcelain lines).
#' @noRd
hx_tree_status <- function(root = here::here()) {
  out <- suppressWarnings(system2("git", c("-C", root, "status", "--porcelain"),
                                  stdout = TRUE, stderr = FALSE))
  st <- attr(out, "status")
  if (!is.null(st) && st != 0L) {
    cli::cli_abort(c("x" = "Could not check the git tree: {.code git status} exited with {st}.",
                     "i" = "An unreadable tree is not a clean one."))
  }
  list(clean = length(out) == 0L, dirty = as.character(out))
}

#' The full cross product of a study's grids
#'
#' Stable order: parameters (sorted by name, the first varying fastest), then horizon,
#' cost, delay. A trial's settings are the strategy name, its parameters, horizon, cost
#' multiplier and delay; its id is the SHA-256 of their canonical JSON.
#'
#' @param study From [hx_read_study()].
#' @return Tibble: trial_id, one column per setting, `settings` (list column).
#' @noRd
hx_expand <- function(study) {
  pn <- sort(names(study$params))
  grid <- c(study$params[pn], list(horizon = study$horizons, cost = study$costs,
                                   delay = study$delay))
  g <- expand.grid(grid, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  settings <- lapply(seq_len(nrow(g)), function(i) {
    c(list(strategy = study$strategy), as.list(g[i, , drop = FALSE]))
  })
  ids <- vapply(settings, function(s) hx_sha256(hx_canonical_json(s)), character(1))
  out <- tibble::as_tibble(g)
  out$trial_id <- ids
  out$settings <- settings
  out[, c("trial_id", names(g), "settings")]
}

#' The settings of the primary trial, as a trial id
#' @noRd
hx_primary_id <- function(study, trials = hx_expand(study)) {
  p <- c(list(strategy = study$strategy), study$primary)
  id <- hx_sha256(hx_canonical_json(p))
  if (!id %in% trials$trial_id) {
    cli::cli_abort(c(
      "x" = "The {.field primary} settings are not one of the {nrow(trials)} trials of the grid.",
      "i" = "Primary: {hx_canonical_json(p)}"
    ))
  }
  id
}

#' Hash of a study: every trial id plus every field that is not a grid
#' @noRd
hx_study_hash <- function(study, trials = hx_expand(study)) {
  .hx_need_rule(study)
  body <- study[setdiff(names(study), .HX_GRID_FIELDS)]
  body$from <- as.character(body$from); body$to <- as.character(body$to)
  hx_sha256(paste(c(sort(trials$trial_id), hx_canonical_json(body)), collapse = "\n"))
}
