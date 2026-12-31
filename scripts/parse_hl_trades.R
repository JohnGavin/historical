# Parser of the stablecoin trade collector's stored rows, format "hl-trades-v1" (#1167)
#
# The Cloudflare Worker (cloudflare/hl-trades-collector/worker.js) stores one D1 row per
# chunk: a header line of JSON, a newline, then the raw websocket messages back to back, each
# `bytes` long as listed in the header. This file is sourced by
# scripts/check_hl_trades_coverage.R and, later, by the drain.
#
# Kept per trade: coin, time, tid, px, sz, side, hash. `users` (wallet addresses) is dropped.
# The coins come from each row's header (their one home is worker.js). A row holding a message
# of any other shape, a coin the header does not name, or lengths that do not add up is NOT
# read in part: the whole row fails (class hl_trades_corrupt) and the caller reports it.
# The one exception is the server's {"channel":"error"} message: it is skipped, returned in
# `errors`, and the caller has to report it.

HL_TRADES_FORMAT <- "hl-trades-v1"
.HL_TRADES_NUM_RE <- "^[0-9]+(\\.[0-9]+)?$"
.HL_TRADES_ISO_RE <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z$"
.HL_TRADES_MAX_INT <- 2^53 # above this a double no longer holds a trade id exactly

.trades_corrupt <- function(why) {
  cli::cli_abort(c("x" = "Corrupt trade row: {why}"), class = "hl_trades_corrupt")
}

hl_trades_time <- function(iso) {
  as.numeric(as.POSIXct(sub("Z$", "", iso), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
}

.trades_is_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)
.trades_is_count <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x == floor(x)

# One row text -> list(header, bodies). Aborts (hl_trades_corrupt) if the header is not what
# the Worker writes or the lengths do not add up.
hl_trades_unframe <- function(text) {
  if (!.trades_is_string(text) || !nzchar(text)) .trades_corrupt("empty value")
  value <- charToRaw(enc2utf8(text))
  nl <- which(value == as.raw(10L))[1]
  if (is.na(nl)) .trades_corrupt("no header line")
  header <- tryCatch(
    jsonlite::fromJSON(rawToChar(value[seq_len(nl - 1L)]), simplifyVector = FALSE),
    error = function(e) .trades_corrupt("header is not JSON")
  )
  if (!is.list(header) || !identical(header$format, HL_TRADES_FORMAT)) .trades_corrupt("unknown format")
  if (!.trades_is_string(header$collector)) .trades_corrupt("no collector")
  if (!.trades_is_string(header$slot) || !grepl(.HL_TRADES_ISO_RE, header$slot)) .trades_corrupt("no slot")
  if (!.trades_is_string(header$flushed_at) || !grepl(.HL_TRADES_ISO_RE, header$flushed_at)) {
    .trades_corrupt("no flush time")
  }
  if (!.trades_is_count(header$chunk)) .trades_corrupt("no chunk number")
  if (!.trades_is_string(header$invocation)) .trades_corrupt("no invocation id")
  if (!.trades_is_count(header$dropped)) .trades_corrupt("no dropped count")
  if (!.trades_is_count(header$connected_s)) .trades_corrupt("no connected seconds")
  if (!isTRUE(header$final) && !isFALSE(header$final)) .trades_corrupt("no final flag")
  coins <- unlist(header$coins)
  if (!is.character(coins) || length(coins) == 0L || anyNA(coins)) .trades_corrupt("no coin list")
  header$coins <- coins
  if (!is.list(header$connections)) .trades_corrupt("no connection list")
  if (!is.list(header$messages)) .trades_corrupt("no message list")
  for (m in header$messages) {
    if (!.trades_is_count(m$conn) || !.trades_is_count(m$seq) || !.trades_is_count(m$bytes)) {
      .trades_corrupt("a message entry is malformed")
    }
  }
  bytes <- vapply(header$messages, function(m) as.numeric(m$bytes), numeric(1))
  rest <- value[-seq_len(nl)]
  if (sum(bytes) != length(rest)) {
    .trades_corrupt(sprintf("header says %.0f body bytes, row holds %d", sum(bytes), length(rest)))
  }
  ends <- cumsum(bytes)
  starts <- ends - bytes + 1
  bodies <- vapply(seq_along(bytes), function(i) {
    if (ends[i] < starts[i]) return("")
    s <- rawToChar(rest[starts[i]:ends[i]])
    Encoding(s) <- "UTF-8"
    s
  }, character(1))
  list(header = header, bodies = bodies)
}

.trades_empty <- function() {
  data.frame(
    coin = character(), time = numeric(), tid = numeric(), px = numeric(), sz = numeric(),
    side = character(), hash = character(), stringsAsFactors = FALSE
  )
}

# One raw websocket message -> the trades it holds (time in milliseconds since 1970). The
# shapes accepted are {"channel":"trades","data":[trade, ...]} with coins of this row's header,
# and {"channel":"error",...}, which holds no trade and is returned as attribute "error".
# Extra fields of a trade (users among them) are dropped on purpose.
hl_trades_parse_message <- function(text, coins) {
  if (!.trades_is_string(text) || !isTRUE(jsonlite::validate(text))) .trades_corrupt("a message is not JSON")
  doc <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  channel <- if (is.list(doc) && .trades_is_string(doc$channel)) doc$channel else "(none)"
  if (channel == "error") {
    said <- as.character(jsonlite::toJSON(doc$data, auto_unbox = TRUE, null = "null"))
    return(structure(.trades_empty(), error = substr(said, 1L, 80L)))
  }
  if (channel != "trades") .trades_corrupt(sprintf("unknown message shape: channel %s", substr(channel, 1L, 40L)))
  if (!is.list(doc$data) || !is.null(names(doc$data))) .trades_corrupt("unknown message shape: data is not a list")
  if (length(doc$data) == 0L) return(.trades_empty())
  rows <- lapply(doc$data, function(t) {
    ok <- is.list(t) &&
      .trades_is_string(t$coin) && .trades_is_string(t$side) && t$side %in% c("A", "B") &&
      .trades_is_string(t$px) && grepl(.HL_TRADES_NUM_RE, t$px) &&
      .trades_is_string(t$sz) && grepl(.HL_TRADES_NUM_RE, t$sz) &&
      .trades_is_count(t$time) && .trades_is_count(t$tid) && t$tid <= .HL_TRADES_MAX_INT &&
      .trades_is_string(t$hash)
    if (!ok) .trades_corrupt("unknown message shape: a trade has a missing or malformed field")
    if (!t$coin %in% coins) .trades_corrupt(sprintf("a trade of a coin the header does not name: %s", substr(t$coin, 1L, 40L)))
    list(t$coin, as.numeric(t$time), as.numeric(t$tid), as.numeric(t$px), as.numeric(t$sz), t$side, t$hash)
  })
  col <- function(i, type) vapply(rows, `[[`, type, i)
  data.frame(
    coin = col(1L, character(1)), time = col(2L, numeric(1)), tid = col(3L, numeric(1)),
    px = col(4L, numeric(1)), sz = col(5L, numeric(1)), side = col(6L, character(1)),
    hash = col(7L, character(1)), stringsAsFactors = FALSE
  )
}

# One D1 row -> list(header, trades, errors): every trade of every message, with the run
# (slot and invocation), connection and message it came from; the server's error messages.
hl_trades_row <- function(run_time, body) {
  un <- hl_trades_unframe(body)
  if (!identical(un$header$slot, run_time)) .trades_corrupt("slot differs from the key")
  run <- paste(run_time, un$header$invocation)
  errors <- character()
  frames <- vector("list", length(un$bodies))
  for (i in seq_along(un$bodies)) {
    t <- hl_trades_parse_message(un$bodies[i], un$header$coins)
    errors <- c(errors, attr(t, "error"))
    t$run <- rep(run, nrow(t))
    t$conn <- rep(as.integer(un$header$messages[[i]]$conn), nrow(t))
    t$seq <- rep(as.integer(un$header$messages[[i]]$seq), nrow(t))
    frames[[i]] <- t
  }
  list(header = un$header, trades = if (length(frames) > 0L) do.call(rbind, frames) else NULL, errors = errors)
}

# Which trades arrived as live pushes: not in the first message of their connection that holds
# their coin (that one is the subscription snapshot). A connection whose stored messages do not
# run 0, 1, 2, ... (a lost chunk) is trusted only up to the gap, so a snapshot can never be
# counted as a push.
.trades_live_flags <- function(trades, seqs) {
  conn_key <- paste(trades$run, trades$conn)
  first_key <- paste(conn_key, trades$coin)
  first_seq <- tapply(trades$seq, first_key, min)
  complete_to <- vapply(split(seqs$seq, paste(seqs$run, seqs$conn)), function(s) {
    s <- sort(unique(s))
    sum(s == seq_along(s) - 1L) - 1L
  }, numeric(1))
  unname(trades$seq > first_seq[first_key] & trades$seq <= complete_to[conn_key])
}

# Many D1 rows (data.frame run_time, chunk, body) -> list(
#   trades: de-duplicated on (coin, time, tid), with `live` (seen as a push in any copy);
#   chunks: one row per readable chunk;
#   connections: one row per (slot, invocation, connection), from the latest chunk listing it;
#   coins: every coin any header names;
#   errors: data.frame(run_time, chunk, message) of the server's error messages;
#   failed: data.frame(run_time, chunk, reason) of rows that could not be read).
hl_trades_rows <- function(rows) {
  parsed <- vector("list", nrow(rows))
  failed <- data.frame(run_time = character(), chunk = integer(), reason = character(), stringsAsFactors = FALSE)
  errors <- data.frame(run_time = character(), chunk = integer(), message = character(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(rows))) {
    one <- tryCatch(hl_trades_row(rows$run_time[i], rows$body[i]), hl_trades_corrupt = function(e) e)
    if (inherits(one, "hl_trades_corrupt")) {
      failed <- rbind(failed, data.frame(
        run_time = rows$run_time[i], chunk = as.integer(rows$chunk[i]),
        reason = cli::ansi_strip(conditionMessage(one)), stringsAsFactors = FALSE
      ))
    } else {
      parsed[[i]] <- one
      if (length(one$errors) > 0L) {
        errors <- rbind(errors, data.frame(
          run_time = rows$run_time[i], chunk = as.integer(rows$chunk[i]), message = one$errors,
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  parsed <- Filter(Negate(is.null), parsed)

  chunks <- do.call(rbind, lapply(parsed, function(p) {
    data.frame(
      run_time = p$header$slot, invocation = p$header$invocation, chunk = as.integer(p$header$chunk),
      flushed_at = hl_trades_time(p$header$flushed_at), dropped = as.numeric(p$header$dropped),
      final = p$header$final, connected_s = as.numeric(p$header$connected_s),
      # when the invocation started (optional in the header; NA when absent or not a timestamp)
      started_at = if (.trades_is_string(p$header$started_at) && grepl(.HL_TRADES_ISO_RE, p$header$started_at)) hl_trades_time(p$header$started_at) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))

  conns <- do.call(rbind, lapply(parsed, function(p) {
    do.call(rbind, lapply(p$header$connections, function(k) {
      data.frame(
        slot = p$header$slot, invocation = p$header$invocation, n = as.integer(k$n), chunk = as.integer(p$header$chunk),
        opened = if (is.null(k$opened_at)) NA_real_ else hl_trades_time(k$opened_at),
        closed = if (is.null(k$closed_at)) NA_real_ else hl_trades_time(k$closed_at),
        stringsAsFactors = FALSE
      )
    }))
  }))
  if (!is.null(conns)) {
    conns <- conns[order(conns$slot, conns$invocation, conns$n, -conns$chunk), , drop = FALSE]
    conns <- conns[!duplicated(conns[c("slot", "invocation", "n")]), , drop = FALSE]
  }

  seqs <- do.call(rbind, lapply(parsed, function(p) {
    if (length(p$header$messages) == 0L) return(NULL)
    data.frame(
      run = paste(p$header$slot, p$header$invocation),
      conn = vapply(p$header$messages, function(m) as.integer(m$conn), integer(1)),
      seq = vapply(p$header$messages, function(m) as.integer(m$seq), integer(1)),
      stringsAsFactors = FALSE
    )
  }))
  trades <- do.call(rbind, lapply(parsed, function(p) p$trades))
  if (is.null(trades) || nrow(trades) == 0L) {
    trades <- .trades_empty()
    trades$live <- logical()
  } else {
    trades$live <- .trades_live_flags(trades, seqs)
    key <- paste(trades$coin, sprintf("%.0f", trades$time), sprintf("%.0f", trades$tid))
    trades$live <- as.logical(stats::ave(trades$live, key, FUN = any))
    trades <- trades[!duplicated(key), c(names(.trades_empty()), "live"), drop = FALSE]
  }
  list(
    trades = trades, chunks = chunks, connections = conns,
    coins = unique(unlist(lapply(parsed, function(p) p$header$coins))), errors = errors, failed = failed
  )
}
