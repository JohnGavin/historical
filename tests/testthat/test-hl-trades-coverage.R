testthat::local_edition(3)

# The stablecoin trade parser (scripts/parse_hl_trades.R) and the coverage gate
# (scripts/check_hl_trades_coverage.R), on synthetic rows: no network, no token. The planted
# faults (a removed trade, an unreadable candle reply, a lost slot, a unit mismatch) each
# have to turn the gate red or undecided.

for (p in c("jsonlite", "cli", "arrow", "dplyr", "httr2")) testthat::skip_if_not_installed(p)
tc <- new.env()
sys.source(here::here("scripts", "check_hl_trades_coverage.R"), envir = tc)
source(here::here("tests", "testthat", "helper-hl-hf-folder.R"), local = TRUE)

COINS <- c("@150", "@166", "@180")
NOW <- as.numeric(as.POSIXct("2026-12-14 00:00:00", tz = "UTC"))
NOW_T <- as.POSIXct(NOW, origin = "1970-01-01", tz = "UTC")
HOURS <- 2L
SINCE <- NOW - HOURS * 3600
# Cloudflare fires the cron 48 s past the 5-minute grid: every run_time of the real ledger has
# epoch %% 300 == 48 (#1167, gate run 50492148892). The fixtures run off the grid the same way.
OFFSET_S <- 48

iso <- function(s) format(as.POSIXct(s, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

msg <- function(coin, time_s, tid, sz = "10.50", users = TRUE) {
  u <- if (users) sprintf(',"users":["0x%s","0x%s"]', strrep("0", 40), strrep("1", 40)) else ""
  sprintf(
    '{"channel":"trades","data":[{"coin":"%s","side":"A","px":"0.9995","sz":"%s","time":%.0f,"hash":"0x%s","tid":%.0f%s}]}',
    coin, sz, time_s * 1000, strrep("a", 64), tid, u
  )
}

# One stored row. `messages` is a character vector; all belong to connection 0, seq 0, 1, ...
# `slot_s` is the run_time (the scheduled time, so off the grid by OFFSET_S). `start` is the
# seconds after it that the socket opened; `connected_at` is the header's first-connection time
# (NA writes null: the run never connected; a string is written as given).
frame <- function(slot_s, messages, chunk = 0L, held = 330, coins = COINS, seqs = seq_along(messages) - 1L,
                  invocation = "a", conn_s = held, connected_s = if (is.na(held)) 59 else conn_s, dropped = 0,
                  start = 1, connected_at = iso(slot_s + start)) {
  closed <- !is.na(held)
  header <- list(
    format = "hl-trades-v1", collector = "cf-1t", connected = TRUE, invocation = invocation, slot = iso(slot_s),
    coins = as.list(coins),
    chunk = chunk, final = closed, flushed_at = iso(if (closed) slot_s + start + held else slot_s + 60), dropped = dropped,
    started_at = iso(slot_s),
    connected_s = connected_s, connected_at = connected_at,
    connections = list(list(
      n = 0, opened_at = iso(slot_s + start),
      closed_at = if (closed) iso(slot_s + start + conn_s) else NA, close_code = if (closed) 1000 else NA
    )),
    messages = lapply(seq_along(messages), function(i) {
      list(conn = 0, seq = seqs[i], at = 0, bytes = nchar(messages[i], type = "bytes"))
    })
  )
  paste0(jsonlite::toJSON(header, auto_unbox = TRUE, na = "null"), "\n", paste(messages, collapse = ""))
}

# Two hours of runs, from the slot before the window: per slot, a snapshot of each traded pair
# and 6 live @166 pushes. Each run_time is its slot plus `offset_s`. Returns list(rows, truth):
# truth is what traded, which the candles are built from.
world <- function(offset_s = OFFSET_S) {
  slots <- seq(SINCE - 300, NOW - 300, by = 300) + offset_s
  truth <- list()
  rows <- lapply(seq_along(slots), function(i) {
    s <- slots[i]
    if (s + 60 > NOW) return(NULL) # a run that has not flushed yet has no row
    trades <- rbind(
      data.frame(coin = "@166", time = s + 2, tid = i * 100, sz = 10.5),
      data.frame(coin = "@150", time = s + 3, tid = i * 100 + 1, sz = 10.5),
      data.frame(coin = "@166", time = s + 10 + 45 * (0:5), tid = i * 100 + 2 + 0:5, sz = 10.5)
    )
    truth[[i]] <<- trades
    running <- s + 331 > NOW
    if (running) trades <- trades[trades$time < s + 60, ]
    messages <- mapply(msg, trades$coin, trades$time, trades$tid)
    data.frame(run_time = iso(s), chunk = 0L, body = frame(s, unname(messages), held = if (running) NA else 330))
  })
  list(rows = do.call(rbind, rows), truth = do.call(rbind, truth))
}

candles_of <- function(truth) {
  function(coin, start_ms, end_ms) {
    t <- truth[truth$coin == coin & truth$time >= start_ms / 1000 & truth$time <= end_ms / 1000, ]
    bars <- split(t$sz, floor(t$time / 900) * 900)
    unname(lapply(names(bars), function(b) {
      list(s = coin, i = "15m", t = as.numeric(b) * 1000, n = length(bars[[b]]), v = sprintf("%.2f", sum(bars[[b]])))
    }))
  }
}

# `created`: when the database, and so the collection, began (seconds)
fake <- function(w, rows = w$rows, candles = candles_of(w$truth), created = SINCE - 86400 * 10) {
  c(list(
    d1_created = function() created,
    d1_run_times = function(since_iso) sort(unique(rows$run_time[rows$run_time >= since_iso])),
    d1_rows = function(run_times) rows[rows$run_time %in% run_times, ],
    candles = candles
  ), .hf_folder_client(tempfile("hf_empty_")))
}

check <- function(client) tc$hl_tcov_check(client, now = NOW_T, hours = HOURS)

# Removes one message (by trade id) from the row holding it, as if it had never arrived.
drop_trade <- function(rows, truth, tid) {
  i <- which(vapply(rows$body, function(b) grepl(sprintf('"tid":%.0f,', tid), b, fixed = TRUE), logical(1)))
  un <- tc$hl_trades_unframe(rows$body[i])
  keep <- un$bodies[!grepl(sprintf('"tid":%.0f,', tid), un$bodies, fixed = TRUE)]
  rows$body[i] <- frame(tc$hl_trades_time(rows$run_time[i]), keep)
  rows
}

# A bar inside the judged span, and the trade ids of a live push in it.
LIVE_TID <- function(w) {
  t <- w$truth[w$truth$coin == "@166" & w$truth$time > SINCE + 1900 & w$truth$tid %% 100 > 1, ]
  t$tid[1]
}

test_that("a clean day passes: every pair, all slots, the live pushes", {
  w <- world()
  res <- check(fake(w))
  expect_equal(res$status, 0L, info = paste(c(res$fail, res$undecided), collapse = "; "))
  expect_equal(res$pairs$status, c("PASS", "PASS", "NO TRADES"))
  expect_gte(res$info$live, 100)
  expect_equal(res$info$slots, res$info$slots_held)
  # (a2): the run of the slot before the window covers the first 78 s, so no lead gap, no tail gap
  expect_equal(res$info$uncovered_s, 0)
  expect_equal(nrow(res$info$gaps), 0L)
})

test_that("planted fault: a removed trade is a FAIL", {
  w <- world()
  res <- check(fake(w, drop_trade(w$rows, w$truth, LIVE_TID(w))))
  expect_equal(res$status, 1L)
  expect_match(res$fail, "(b) more than 0.5% lost: @166", fixed = TRUE)
  expect_equal(res$pairs$status[res$pairs$coin == "@150"], "PASS")
})

test_that("planted fault: an unreadable candle reply is INDETERMINATE, not a pass", {
  w <- world()
  good <- candles_of(w$truth)
  for (broken in list(
    function(coin, ...) if (coin == "@166") stop("HTTP 500") else good(coin, ...),
    function(coin, ...) if (coin == "@166") list(error = "rate limited") else good(coin, ...),
    function(coin, ...) if (coin == "@166") list(list(s = "@166", i = "15m", t = 0)) else good(coin, ...)
  )) {
    res <- check(fake(w, candles = broken))
    expect_equal(res$status, 3L)
    expect_equal(res$pairs$status[res$pairs$coin == "@166"], "UNDECIDED")
  }
})

test_that("planted fault: a lost slot, or a connection held under 300 s, is a FAIL of (a)", {
  w <- world()
  lost <- w$rows[-10, ]
  res <- check(fake(w, lost))
  expect_equal(res$status, 1L)
  expect_true(any(grepl("(a) 20 of 21 slots", res$fail, fixed = TRUE)))
  short <- w$rows
  un <- tc$hl_trades_unframe(short$body[10])
  short$body[10] <- frame(tc$hl_trades_time(short$run_time[10]), un$bodies, held = 200)
  expect_true(any(grepl("(a) 20 of 21 slots", check(fake(w, short))$fail, fixed = TRUE)))
})

test_that("planted fault: a dropped message is a FAIL of (a); connections are totalled", {
  w <- world()
  un <- tc$hl_trades_unframe(w$rows$body[10])
  at <- tc$hl_trades_time(w$rows$run_time[10])
  lossy <- w$rows
  lossy$body[10] <- frame(at, un$bodies, dropped = 2)
  expect_true(any(grepl("(a) 20 of 21 slots", check(fake(w, lossy))$fail, fixed = TRUE)))
  # two connections of 160 s each: no single one reaches 300 s, the run does
  twice <- w$rows
  twice$body[10] <- frame(at, un$bodies, held = 160, connected_s = 320)
  expect_false(any(grepl("(a)", check(fake(w, twice))$fail, fixed = TRUE)))
})

test_that("--if-deployed: nothing deployed yet is not checked (0); unreadable stays 3", {
  w <- world()
  main <- function(...) {
    code <- NULL
    utils::capture.output(said <- testthat::capture_messages(code <- tc$.tcov_main(...)))
    list(code = code, said = paste(said, collapse = ""))
  }
  absent <- function() cli::cli_abort("no database", class = "hl_tcov_no_database")
  none <- main("--if-deployed", client = list(d1_run_times = function(since_iso) absent()), now = NOW_T)
  expect_equal(none$code, 0L)
  expect_match(none$said, "NOT CHECKED")
  empty <- main("--if-deployed", client = fake(w, w$rows[0, ]), now = NOW_T)
  expect_equal(empty$code, 0L)
  expect_match(empty$said, "NOT CHECKED")
  # without the flag the same two states are not green
  expect_equal(main(character(), client = fake(w, w$rows[0, ]), now = NOW_T)$code, 1L)
  down <- fake(w)
  down$d1_run_times <- function(since_iso) stop("D1 query: HTTP 500")
  expect_equal(main("--if-deployed", client = down, now = NOW_T)$code, 3L)
  expect_equal(main(c("--if-deployed", "--hours=2"), client = fake(w), now = NOW_T)$code, 0L)
})

test_that("the real client names an absent database, which --if-deployed does not fail on", {
  testthat::skip_if_not_installed("httr2")
  httr2::local_mocked_responses(function(req) httr2::response_json(body = list(success = TRUE, result = list())))
  expect_error(tc$hl_tcov_client("acct", "tok"), class = "hl_tcov_no_database")
  env <- function(v, unset) "x"
  said <- testthat::capture_messages(code <- tc$.tcov_main("--if-deployed", env = env))
  expect_equal(code, 0L)
  expect_match(paste(said, collapse = ""), "NOT CHECKED")
  suppressMessages(expect_equal(tc$.tcov_main(character(), env = env), 3L))
})

test_that("a unit mismatch between candle n and the trades is INDETERMINATE, both ways", {
  w <- world()
  less <- candles_of(w$truth[w$truth$tid %% 100 != 2, ])
  res <- check(fake(w, candles = less))
  expect_equal(res$status, 3L)
  expect_match(res$pairs$note[res$pairs$coin == "@166"], "units differ")
  good <- candles_of(w$truth)
  doubled_n <- function(...) lapply(good(...), function(b) { b$n <- 2 * b$n; b })
  res2 <- check(fake(w, candles = doubled_n))
  expect_equal(res2$status, 3L)
  expect_match(res2$pairs$note[res2$pairs$coin == "@166"], "size the same")
})

test_that("too few live pushes, or too little collected, is INDETERMINATE", {
  w <- world()
  quiet <- tc$hl_tcov_check(fake(w, created = SINCE - 1800), now = NOW_T, hours = 24L)
  expect_equal(quiet$status, 3L)
  expect_true(any(grepl("only 1.8 h collected of the 24 h", quiet$undecided, fixed = TRUE)))
  tc$HL_TCOV_MIN_LIVE <- 10000L
  withr::defer(tc$HL_TCOV_MIN_LIVE <- 100L)
  few <- check(fake(w))
  expect_equal(few$status, 3L)
  expect_match(few$undecided, "live @166 pushes, at least 10000 needed", fixed = TRUE)
})

test_that("an empty window and an unreadable row are FAIL, and FAIL outranks INDETERMINATE", {
  w <- world()
  expect_equal(check(fake(w, w$rows[0, ]))$status, 1L)
  bad <- w$rows
  bad$body[3] <- frame(tc$hl_trades_time(bad$run_time[3]), '{"channel":"newTrades","data":"nope"}')
  res <- check(fake(w, bad, candles = function(...) stop("down")))
  expect_equal(res$status, 1L)
  expect_true(any(grepl("1 chunk(s) could not be read", res$fail, fixed = TRUE)))
  expect_gt(length(res$undecided), 0L)
})

test_that("the parser keeps the seven fields, drops the addresses and de-duplicates across chunks", {
  s <- SINCE
  snap <- msg("@166", s + 2, 7)
  push <- msg("@166", s + 30, 8)
  rows <- data.frame(
    run_time = iso(c(s, s + 300)), chunk = c(0L, 0L),
    body = c(frame(s, c(snap, push)), frame(s + 300, c(push, msg("@166", s + 320, 9))))
  )
  res <- tc$hl_trades_rows(rows)
  expect_equal(names(res$trades), c("coin", "time", "tid", "px", "sz", "side", "hash", "live"))
  expect_equal(res$trades$tid, c(7, 8, 9))
  # 7 was only ever in a snapshot; 8 was a push once, though also in the next snapshot
  expect_equal(res$trades$live, c(FALSE, TRUE, TRUE))
  expect_false(any(grepl("0x1111", unlist(res$trades), fixed = TRUE)))
})

test_that("a connection whose first chunk is lost counts no live push", {
  s <- SINCE
  rows <- data.frame(
    run_time = iso(s), chunk = 1L,
    body = frame(s, c(msg("@166", s + 70, 1), msg("@166", s + 80, 2)), chunk = 1L, seqs = c(5L, 6L))
  )
  expect_equal(tc$hl_trades_rows(rows)$trades$live, c(FALSE, FALSE))
})

test_that("unknown shapes and unknown coins fail the whole row, naming why", {
  coins <- COINS
  expect_snapshot(tc$hl_trades_parse_message('{"channel":"newTrades","data":"x"}', coins), error = TRUE)
  expect_snapshot(tc$hl_trades_parse_message(msg("@999", SINCE, 1), coins), error = TRUE)
  expect_snapshot(tc$hl_trades_parse_message("not json", coins), error = TRUE)
  expect_snapshot(tc$hl_trades_parse_message(msg("@166", SINCE, 1, sz = "-1"), coins), error = TRUE)
  expect_snapshot(tc$hl_trades_unframe("{\"format\":\"hl-l2book-v1\"}\n"), error = TRUE)
  expect_snapshot(tc$hl_trades_unframe(paste0(frame(SINCE, msg("@166", SINCE, 1)), "x")), error = TRUE)
  rows <- data.frame(run_time = iso(SINCE), chunk = 0L, body = frame(SINCE, c(msg("@166", SINCE, 1), "{}")))
  res <- tc$hl_trades_rows(rows)
  expect_equal(nrow(res$failed), 1L)
  expect_equal(nrow(res$trades), 0L)
})

test_that("the command line: usage 2, not configured or unreadable D1 3, a clean run 0", {
  w <- world()
  quietly <- function(expr) suppressMessages(utils::capture.output(x <- expr))
  main <- function(...) {
    code <- NULL
    quietly(code <- tc$.tcov_main(...))
    code
  }
  expect_equal(main("--hours=0"), 2L)
  expect_equal(main("--days=1"), 2L)
  expect_equal(main(character(), env = function(v, unset) unset), 3L)
  down <- fake(w)
  down$d1_run_times <- function(since_iso) stop("D1 query: HTTP 500")
  expect_equal(main(character(), client = down, now = NOW_T), 3L)
  expect_equal(main("--hours=2", client = fake(w), now = NOW_T), 0L)
})

test_that("planted fault: a missing first hour is a FAIL, clipped only by the recorded creation", {
  w <- world()
  # the first 11 slots are gone; the run of the slot before the next one is kept, as it would
  # be in D1 (it covers the start of the collected hour)
  late <- w$rows[tc$hl_trades_time(w$rows$run_time) >= SINCE + 3300, ]
  res <- check(fake(w, late))
  expect_equal(res$status, 1L)
  expect_true(any(grepl("(a) 10 of 21 slots", res$fail, fixed = TRUE)))
  # collection that began then (database created 30 minutes before) is not judged earlier
  young <- check(fake(w, late, created = SINCE + 1800))
  expect_false(any(grepl("(a)", young$fail, fixed = TRUE)))
  expect_false(any(grepl("(a2)", young$fail, fixed = TRUE)))
  expect_equal(young$info$slots, 9L)
  unknown <- fake(w)
  unknown$d1_created <- function() NA_real_
  expect_error(check(unknown), class = "hl_tcov_unreadable")
})

test_that("a server error message is skipped, counted and turns the gate red", {
  w <- world()
  rows <- w$rows
  un <- tc$hl_trades_unframe(rows$body[3])
  rows$body[3] <- frame(
    tc$hl_trades_time(rows$run_time[3]), c(un$bodies, '{"channel":"error","data":"rejected"}')
  )
  parsed <- tc$hl_trades_rows(rows)
  expect_equal(nrow(parsed$failed), 0L)
  expect_equal(nrow(parsed$errors), 1L)
  expect_equal(nrow(parsed$trades), nrow(tc$hl_trades_rows(w$rows)$trades))
  res <- check(fake(w, rows))
  expect_equal(res$status, 1L)
  expect_match(res$fail, "1 error message(s) from the server", fixed = TRUE)
})

test_that("two invocations of one slot keep their own connections", {
  s <- SINCE
  rows <- data.frame(
    run_time = iso(c(s, s)), chunk = c(0L, 1000L),
    body = c(
      frame(s, msg("@166", s + 2, 1)),
      frame(s, c(msg("@150", s + 2, 2), msg("@166", s + 3, 3)), chunk = 1000L, invocation = "b")
    )
  )
  res <- tc$hl_trades_rows(rows)
  # both are first messages of their coin on their own connection: snapshots, not pushes
  expect_equal(res$trades$live, c(FALSE, FALSE, FALSE))
  expect_equal(nrow(res$connections), 2L)
})

test_that("the gate and the daily health check use the same slot limits", {
  lib <- readLines(here::here("scripts", "cf_hl_trades_lib.sh"))
  value <- function(name) as.numeric(sub(paste0("^", name, "=([0-9]+).*"), "\\1", grep(paste0("^", name, "="), lib, value = TRUE)))
  expect_equal(value("TRADES_START_GRACE_S"), tc$HL_TCOV_START_GRACE_S)
  expect_equal(value("TRADES_RUN_END_S"), tc$HL_TCOV_RUN_END_S)
  expect_equal(value("TRADES_MIN_SLOT_PCT"), 100 * tc$HL_TCOV_MIN_SLOT_SHARE)
  expect_equal(value("TRADES_MIN_HELD_S"), tc$HL_TCOV_MIN_HELD_S)
  expect_equal(value("TRADES_MAX_START_S"), tc$HL_TCOV_MAX_START_S)
})

# ── #1167: slots off the grid, late runs, and coverage (a2) ─────────────────────────────────
# A run of row `i` of `w$rows` re-framed with other settings. Returns the new rows.
reframe <- function(w, i, ..., rows = w$rows) {
  un <- tc$hl_trades_unframe(rows$body[i])
  rows$body[i] <- frame(tc$hl_trades_time(rows$run_time[i]), un$bodies, ...)
  rows
}
I <- 10L # a judged slot: row 1 is the slot before the window

test_that("slots are matched off the grid: offsets 0, 48 and 299 all pass, the slot is not tuned to 48", {
  for (off in c(0, 48, 299)) {
    res <- check(fake(world(off)))
    expect_equal(res$status, 0L, info = paste("offset", off, paste(c(res$fail, res$undecided), collapse = "; ")))
    expect_equal(res$info$slots, 21L, info = paste("offset", off))
    expect_equal(res$info$slots_held, 21L, info = paste("offset", off))
    expect_equal(res$info$uncovered_s, 0, info = paste("offset", off))
  }
})

test_that("a slot is due once now >= slot + 300 + HL_TCOV_RUN_END_S (hold 870 s + 30 s), whatever the offset", {
  # the database is created at a fixed time, so the first judged slot does not move with `now`
  for (off in c(0, 48, 299)) {
    w <- world(off)
    young <- NOW - 7000
    before <- tc$hl_tcov_check(fake(w, created = young), now = NOW_T + tc$HL_TCOV_SLOT_S - 1, hours = HOURS)
    after <- tc$hl_tcov_check(fake(w, created = young), now = NOW_T + tc$HL_TCOV_SLOT_S, hours = HOURS)
    expect_equal(c(before$info$slots, after$info$slots), c(14L, 15L), info = paste("offset", off))
  }
  expect_equal(tc$HL_TCOV_RUN_END_S, 900)
})

test_that("planted fault: a slot whose run fired 20 minutes late is NOT held, and (a2) lists the hole", {
  w <- world()
  res <- check(fake(w, reframe(w, I, start = 1200)))
  expect_true(any(grepl("(a) 20 of 21 slots", res$fail, fixed = TRUE)))
  expect_true(any(grepl("(a2)", res$fail, fixed = TRUE)))
  expect_equal(res$info$gaps$seconds, 270)
  expect_equal(res$info$gaps$from, tc$hl_trades_time(w$rows$run_time[I]) + 31)
})

test_that("a late duplicate beside an on-time run: the slot stays held and nothing is uncovered", {
  w <- world()
  at <- tc$hl_trades_time(w$rows$run_time[I])
  dup <- data.frame(run_time = iso(at), chunk = 1000L, body = frame(at, character(), chunk = 1000L, invocation = "b", start = 1200))
  res <- check(fake(w, rbind(w$rows, dup)))
  expect_false(any(grepl("(a)", res$fail, fixed = TRUE)))
  expect_false(any(grepl("(a2)", res$fail, fixed = TRUE)))
  expect_equal(res$info$slots_held, 21L)
  expect_equal(nrow(res$info$gaps), 0L)
})

test_that("planted fault: a short run (217 s) loses its slot and leaves an 83 s gap; (a2) judges the share", {
  w <- world()
  short <- reframe(w, I, held = 217)
  res <- check(fake(w, short))
  expect_true(any(grepl("(a) 20 of 21 slots", res$fail, fixed = TRUE)))
  expect_equal(res$info$gaps$seconds, 83)
  expect_true(any(grepl("(a2) 83 s of the 6300 s judged (1.32%)", res$fail, fixed = TRUE)))
  # the same gap under a 5% limit is listed but passes (a2): one rule per test
  lenient <- tc$hl_tcov_check(fake(w, short), now = NOW_T, hours = HOURS, max_gap_share = 0.05)
  expect_false(any(grepl("(a2)", lenient$fail, fixed = TRUE)))
  expect_equal(lenient$info$gaps$seconds, 83)
  # the printed run lists the gap whether or not it fails
  said <- testthat::capture_messages(utils::capture.output(tc$.tcov_main("--hours=2", client = fake(w, short), now = NOW_T)))
  expect_true(any(grepl("gap in all connections", said, fixed = TRUE) & grepl("(83 s)", said, fixed = TRUE)))
})

test_that("coverage: the run before the window covers the start; without it the lead gap is listed", {
  w <- world()
  res <- check(fake(w, w$rows[-1, ]))
  expect_equal(nrow(res$info$gaps), 1L)
  expect_equal(res$info$gaps$from, SINCE)
  expect_equal(res$info$gaps$seconds, OFFSET_S + 1)
  expect_false(any(grepl("(a2)", res$fail, fixed = TRUE)))
})

test_that("a run that never connected (null connected_at) is not held; an unreadable one is INDETERMINATE", {
  w <- world()
  res <- check(fake(w, reframe(w, I, connected_at = NA)))
  expect_true(any(grepl("(a) 20 of 21 slots", res$fail, fixed = TRUE)))
  bad <- reframe(w, I, connected_at = "yesterday")
  expect_error(check(fake(w, bad)), "not a timestamp", class = "hl_tcov_unreadable")
  code <- NULL
  suppressMessages(utils::capture.output(code <- tc$.tcov_main("--hours=2", client = fake(w, bad), now = NOW_T)))
  expect_equal(code, 3L)
})

test_that("the (a) message names the start limit, and the constants sit where the tests read them", {
  expect_equal(c(tc$HL_TCOV_MAX_START_S, tc$HL_TCOV_MAX_GAP_SHARE, tc$HL_TCOV_GAP_REPORT_S), c(60, 0.01, 30))
})

test_that("the parser reads a row written by the real worker.js", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  body <- paste(
    system2(node, shQuote(here::here("tests", "hl_trades_collector", "make_row.mjs")), stdout = TRUE),
    collapse = "\n"
  )
  res <- tc$hl_trades_rows(data.frame(run_time = "2026-12-13T12:05:00.000Z", chunk = 0L, body = body))
  expect_equal(nrow(res$failed), 0L, info = paste(res$failed$reason, collapse = "; "))
  expect_equal(res$trades$tid, c(1, 2))
  expect_equal(res$trades$live, c(FALSE, TRUE))
  expect_equal(res$coins[res$coins == "@166"], "@166")
  expect_length(res$coins, 10L)
})

# ── #1167 PR A: the 870 s hold ──────────────────────────────────────────────────────────────
worker_const <- function(name) {
  src <- readLines(here::here("cloudflare", "hl-trades-collector", "worker.js"), warn = FALSE)
  line <- grep(paste0("^const ", name, " = "), src, value = TRUE)
  as.numeric(sub(paste0("^const ", name, " = ([0-9]+);.*"), "\\1", line))
}

test_that("the run-length constants derive from the hold: one home (HOLD_MS), three derived values and this test", {
  hold_s <- worker_const("HOLD_MS") / 1000
  lib <- readLines(here::here("scripts", "cf_hl_trades_lib.sh"))
  lib_value <- function(name) as.numeric(sub(paste0("^", name, "=([0-9]+).*"), "\\1", grep(paste0("^", name, "="), lib, value = TRUE)))
  # a run ends by HOLD + 30 s (flush) after it started; a slot is due that long after its own end
  expect_equal(tc$HL_TCOV_RUN_END_S, hold_s + 30)
  expect_equal(lib_value("TRADES_RUN_END_S"), hold_s + 30)
  # the drain waits until a run has surely finished: hold, a late start, the last chunk's retries, a write
  retries_s <- sum(as.numeric(strsplit(sub(".*\\[(.*)\\].*", "\\1", grep("^const FINAL_RETRY_DELAYS_MS", readLines(here::here("cloudflare", "hl-trades-collector", "worker.js")), value = TRUE)), ",")[[1]])) / 1000
  expect_gte(tc$HL_TDRAIN_SETTLE_S, hold_s + tc$HL_TCOV_MAX_START_S + retries_s + 30)
  expect_gte(tc$HL_TDRAIN_SETTLE_S, tc$HL_TCOV_RUN_END_S)
})

test_that("an unfinished run (chunks, no final row) covers from its first connection for the seconds its last chunk says", {
  w <- world()
  # the run of slot I wrote its first chunk (59 s connected) and then died
  res <- check(fake(w, reframe(w, I, held = NA)))
  at <- tc$hl_trades_time(w$rows$run_time[I])
  # the run before covers to at + 31; the dead one covers [at + 1, at + 60]; the next starts at at + 301
  expect_equal(res$info$gaps$seconds, 241)
  expect_equal(res$info$gaps$from, at + 60)
  expect_equal(res$info$unfinished_invocations, 1L)
})

test_that("a 270 s hole with candle loss in it is a FAIL of its day, classed R1a (no invocation alive)", {
  w <- world()
  res <- check(fake(w, w$rows[-I, ]))
  expect_equal(res$status, 1L)
  day <- res$info$coverage_days
  expect_equal(nrow(day), 1L)
  expect_equal(c(day$uncovered_s, day$r1a_s, day$r1b_s), c(270, 270, 0))
  expect_true(any(grepl("(a2) 2026-12-13: 270 s in no connection (R1a 270 s, R1b 0 s)", res$fail, fixed = TRUE)))
  # the words the owner reads in the daily gate
  expect_snapshot(cat(grep("^\\(a2\\) 2026", res$fail, value = TRUE), sep = "\n"))
})

test_that("a hole with no candle loss in it is reported, not failed (the 30-trade catch-up recovered it)", {
  w <- world()
  res <- check(fake(w, reframe(w, I, held = 217)))
  expect_false(any(grepl("(a2) 2026-", res$fail, fixed = TRUE)))
  expect_equal(res$info$coverage_days$r1a_s, 83)
  expect_equal(res$info$coverage_days$r1b_s, 0)
})

test_that("planted fault: a socket that went down while its invocation lived is R1b, not R1a", {
  w <- world()
  # the connection of slot I closes 100 s in and never comes back; the invocation flushes until 331 s
  rows <- reframe(w, I, conn_s = 100)
  un <- tc$hl_trades_unframe(rows$body[I])
  at <- tc$hl_trades_time(rows$run_time[I])
  quiet <- check(fake(w, rows))
  expect_equal(c(quiet$info$coverage_days$r1a_s, quiet$info$coverage_days$r1b_s), c(0, 200))
  expect_false(any(grepl("(a2) 2026-", quiet$fail, fixed = TRUE)))
  # and the trades that came while it was down are not in the store: candle loss in that window
  rows$body[I] <- frame(at, un$bodies[1:5], conn_s = 100)
  lossy <- check(fake(w, rows))
  expect_true(any(grepl("(a2) 2026-12-13: 200 s in no connection (R1a 0 s, R1b 200 s)", lossy$fail, fixed = TRUE)))
  # the per-day table the gate hands back (and prints) for this fault
  expect_snapshot(print(lossy$info$coverage_days, row.names = FALSE))
})

test_that("one died invocation plus a finished re-delivery of its slot counts ONE invocation without a final row", {
  w <- world()
  clean <- check(fake(w))
  expect_equal(c(clean$info$invocations, clean$info$unfinished_invocations), c(clean$info$slots, 0L))
  rows <- reframe(w, I, held = NA)
  at <- tc$hl_trades_time(w$rows$run_time[I])
  redelivery <- data.frame(run_time = iso(at), chunk = 1000L, body = frame(at, character(), chunk = 1000L, invocation = "b"))
  res <- check(fake(w, rbind(rows, redelivery)))
  expect_equal(res$info$unfinished_invocations, 1L)
  expect_equal(res$info$invocations, res$info$slots + 1L)
})

test_that("the CPU rollback rule: more than 2% of a day's invocations on 2 consecutive judged days", {
  day <- function(d, n, u) data.frame(day = d, invocations = n, unfinished = u)
  # 4 of 200 is exactly 2%: not over. 5 of 200 is over.
  expect_false(tc$hl_tcov_rollback(rbind(day("2026-12-20", 200, 4), day("2026-12-21", 200, 4)))$rollback)
  expect_true(tc$hl_tcov_rollback(rbind(day("2026-12-20", 200, 5), day("2026-12-21", 288, 6)))$rollback)
  # one bad day, or two bad days with a good one between, or two bad days that are not neighbours
  expect_false(tc$hl_tcov_rollback(rbind(day("2026-12-20", 288, 9), day("2026-12-21", 288, 1)))$rollback)
  expect_false(tc$hl_tcov_rollback(rbind(day("2026-12-20", 288, 9), day("2026-12-21", 288, 1), day("2026-12-22", 288, 9)))$rollback)
  expect_false(tc$hl_tcov_rollback(rbind(day("2026-12-20", 288, 9), day("2026-12-22", 288, 9)))$rollback)
  # a part day (under 200 invocations) is not judged, however bad
  expect_false(tc$hl_tcov_rollback(rbind(day("2026-12-20", 288, 9), day("2026-12-21", 40, 20)))$rollback)
  expect_false(tc$hl_tcov_rollback(day("2026-12-20", 288, 9)[0, ])$rollback)
})
