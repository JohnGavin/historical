# Research harness, part 1 (#1270): a study is one YAML file; its trials are the full cross
# product of its grids, each with a fixed id.
#
# Unknown or missing fields abort. A trial id is the SHA-256 of the canonical JSON of its
# settings; the study hash covers every trial id AND every field that is not a grid, so any
# reworded claim, rule or assumption is a different study.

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

#' Read and check one study file
#' @param path YAML file.
#' @return Named list of the fields; `from` and `to` are Dates.
#' @noRd
hx_read_study <- function(path) {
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
  if (any(unlist(s$delay) < 1) || any(unlist(s$horizons) < 1) || any(unlist(s$costs) <= 0)) {
    cli::cli_abort(c("x" = "{.field delay} and {.field horizons} must be at least 1 and {.field costs} above 0."))
  }
  s$markets <- unlist(s$markets)
  s$horizons <- unlist(s$horizons); s$costs <- unlist(s$costs); s$delay <- unlist(s$delay)
  s$params <- lapply(s$params, unlist)
  s$assumptions <- unlist(s$assumptions)
  s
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
  body <- study[setdiff(names(study), .HX_GRID_FIELDS)]
  body$from <- as.character(body$from); body$to <- as.character(body$to)
  hx_sha256(paste(c(sort(trials$trial_id), hx_canonical_json(body)), collapse = "\n"))
}
