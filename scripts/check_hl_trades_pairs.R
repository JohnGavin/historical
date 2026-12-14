#!/usr/bin/env Rscript
# Weekly check of the pair list of the stablecoin trade collector (#1167)
#
# The pairs live in cloudflare/hl-trades-collector/worker.js (`COINS`, their one home). This
# compares them with Hyperliquid's spotMeta, so that a newly listed stablecoin pair is not
# missed (its trades cannot be fetched again later):
#   FAIL    a pair not in COINS whose base token is stablecoin-named, or a COINS pair that
#           spotMeta no longer lists;
#   flagged (printed as a warning, not a failure) any other unlisted pair whose mid price is
#           within 2% of 1.0: a name rule alone misses new names.
# Both inputs are public. Usage: Rscript scripts/check_hl_trades_pairs.R
# Exit status: 0 PASS | 1 FAIL | 2 usage | 3 INDETERMINATE (spotMeta or the mids unreadable).

suppressPackageStartupMessages(library(cli))

# MANUAL: no source (#1167). No API field says that a token is a stablecoin. A base token
# counts as one when its name contains "USD" or is in this list. This is its one home.
# CASH is listed at the owner's request; no evidence was found that it is a stablecoin.
HL_PAIRS_STABLE_NAMES <- c("DAI", "USR", "FRAX", "BOLD", "CASH")
HL_PAIRS_NEAR <- 0.02
HL_PAIRS_INFO_URL <- "https://api.hyperliquid.xyz/info"

.tpairs_unreadable <- function(why) cli::cli_abort(c("x" = "{why}"), class = "hl_pairs_unreadable")

hl_pairs_listed <- function(worker_js) {
  line <- grep("^const COINS = \\[", readLines(worker_js, warn = FALSE), value = TRUE)
  if (length(line) != 1L) .tpairs_unreadable("worker.js does not hold exactly one COINS line")
  coins <- unlist(regmatches(line, gregexpr('(?<=")[^",]+(?=")', line, perl = TRUE)))
  if (length(coins) == 0L) .tpairs_unreadable("the COINS list of worker.js is empty")
  coins
}

# spotMeta (parsed JSON) -> data.frame(coin, base)
.tpairs_meta <- function(meta) {
  if (!is.list(meta) || length(meta$tokens) == 0L || length(meta$universe) == 0L) {
    .tpairs_unreadable("spotMeta has no tokens or no pairs")
  }
  one_string <- function(x) is.character(x) && length(x) == 1L && nzchar(x)
  ok <- vapply(meta$tokens, function(t) one_string(t$name) && is.numeric(t$index), logical(1))
  if (!all(ok)) .tpairs_unreadable("a spotMeta token is malformed")
  names_at <- vapply(meta$tokens, function(t) t$name, character(1))
  index <- vapply(meta$tokens, function(t) as.numeric(t$index), numeric(1))
  ok <- vapply(meta$universe, function(u) one_string(u$name) && length(u$tokens) == 2L, logical(1))
  if (!all(ok)) .tpairs_unreadable("a spotMeta pair is malformed")
  base <- names_at[match(vapply(meta$universe, function(u) as.numeric(u$tokens[[1]]), numeric(1)), index)]
  if (anyNA(base)) .tpairs_unreadable("a spotMeta pair names an unknown token")
  data.frame(coin = vapply(meta$universe, function(u) u$name, character(1)), base = base, stringsAsFactors = FALSE)
}

# -> list(status (0 or 1), fail, flagged); aborts (hl_pairs_unreadable) if it cannot decide.
hl_pairs_check <- function(coins, meta, mids) {
  pairs <- .tpairs_meta(meta)
  if (!is.list(mids) || length(mids) == 0L || is.null(names(mids))) .tpairs_unreadable("the mid prices are unreadable")
  unlisted <- pairs[!pairs$coin %in% coins, , drop = FALSE]
  stable <- grepl("USD", unlisted$base, ignore.case = TRUE) | toupper(unlisted$base) %in% HL_PAIRS_STABLE_NAMES
  fail <- sprintf("new stablecoin-named pair, not collected: %s (%s)", unlisted$coin[stable], unlisted$base[stable])
  gone <- setdiff(coins, pairs$coin)
  fail <- c(fail, sprintf("collected pair that spotMeta no longer lists: %s", gone))
  rest <- unlisted[!stable, , drop = FALSE]
  mid <- vapply(rest$coin, function(k) {
    v <- mids[[k]]
    if (is.null(v)) NA_real_ else as.numeric(v)
  }, numeric(1))
  near <- !is.na(mid) & abs(mid - 1) <= HL_PAIRS_NEAR
  flagged <- sprintf("candidate (not collected): %s (%s) mid %s", rest$coin[near], rest$base[near], format(mid[near], trim = TRUE, drop0trailing = TRUE))
  list(status = if (length(fail) > 0L) 1L else 0L, fail = fail, flagged = flagged)
}

hl_pairs_client <- function() {
  post <- function(type) {
    resp <- tryCatch(
      httr2::request(HL_PAIRS_INFO_URL) |>
        httr2::req_body_json(list(type = type)) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 4, retry_on_failure = TRUE) |>
        httr2::req_perform(),
      error = function(e) .tpairs_unreadable(sprintf("%s: the request failed", type))
    )
    tryCatch(httr2::resp_body_json(resp), error = function(e) .tpairs_unreadable(sprintf("%s: the reply is not JSON", type)))
  }
  list(meta = function() post("spotMeta"), mids = function() post("allMids"))
}

.tpairs_worker <- function() {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  root <- if (length(from_file) > 0L) dirname(dirname(normalizePath(sub("^--file=", "", from_file[1])))) else "."
  file.path(root, "cloudflare", "hl-trades-collector", "worker.js")
}

.tpairs_main <- function(args = commandArgs(trailingOnly = TRUE), client = hl_pairs_client(), coins = NULL) {
  if (length(args) > 0L) {
    message("usage: check_hl_trades_pairs.R (no arguments)")
    return(2L)
  }
  res <- tryCatch(
    hl_pairs_check(if (is.null(coins)) hl_pairs_listed(.tpairs_worker()) else coins, client$meta(), client$mids()),
    error = function(e) {
      message("INDETERMINATE: ", cli::ansi_strip(conditionMessage(e)))
      NULL
    }
  )
  if (is.null(res)) return(3L)
  # "::warning::" makes a flag visible on the run's summary page of GitHub Actions
  for (m in res$flagged) message("::warning::", m)
  for (m in res$fail) message("FAIL: ", m)
  if (res$status == 0L) message("PASS: every stablecoin-named pair of spotMeta is collected")
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .tpairs_main())
}
