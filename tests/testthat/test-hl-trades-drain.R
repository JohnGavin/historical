testthat::local_edition(3)

# The drain of the stablecoin trade collector (scripts/drain_hl_trades_d1.R): synthetic rows,
# a fake D1 and a local folder standing in for Hugging Face. No network, no token. Most tests
# plant a fault and require the D1 row to survive it.

for (p in c("jsonlite", "cli", "arrow", "dplyr", "httr2", "yaml")) testthat::skip_if_not_installed(p)
td <- new.env()
sys.source(here::here("scripts", "check_hl_trades_coverage.R"), envir = td)
source(here::here("tests", "testthat", "helper-hl-hf-folder.R"), local = TRUE)

NOW <- as.numeric(as.POSIXct("2026-12-20 12:00:00", tz = "UTC"))
NOW_T <- as.POSIXct(NOW, origin = "1970-01-01", tz = "UTC")
OLD <- as.numeric(as.POSIXct("2026-12-17 23:50:00", tz = "UTC")) # over 48 h old
ADDRESS <- paste0("0x", strrep("9", 40))

iso <- function(s) format(as.POSIXct(s, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

msg <- function(tid, time_s, px = "0.9995", sz = "10.5", coin = "@166") {
  sprintf(
    '{"channel":"trades","data":[{"coin":"%s","side":"A","px":"%s","sz":"%s","time":%.0f,"hash":"0x%s","tid":%.0f,"users":["%s","%s"]}]}',
    coin, px, sz, time_s * 1000, strrep("a", 64), tid, ADDRESS, ADDRESS
  )
}

frame <- function(slot_s, messages, chunk = 0L, final = TRUE, first_seq = 0L) {
  header <- list(
    format = "hl-trades-v1", collector = "cf-1t", connected = TRUE, invocation = "a", slot = iso(slot_s),
    coins = list("@166"), chunk = chunk, final = final, flushed_at = iso(slot_s + 331), dropped = 0,
    connected_s = 330, connected_at = iso(slot_s + 1),
    connections = list(list(n = 0, opened_at = iso(slot_s + 1), closed_at = iso(slot_s + 331), close_code = 1000)),
    messages = lapply(seq_along(messages), function(i) {
      list(conn = 0, seq = first_seq + i - 1L, at = 0, bytes = nchar(messages[i], type = "bytes"))
    })
  )
  paste0(jsonlite::toJSON(header, auto_unbox = TRUE, na = "null"), "\n", paste(messages, collapse = ""))
}

row <- function(slot_s, body, chunk = 0L) data.frame(run_time = iso(slot_s), chunk = chunk, body = body)

# Two old slots whose trades fall on 2026-12-17 and 2026-12-18.
rows_old <- function() {
  rbind(
    row(OLD, frame(OLD, c(msg(1, OLD + 2), msg(2, OLD + 9)))),
    row(OLD + 600, frame(OLD + 600, c(msg(2, OLD + 9), msg(3, OLD + 601))))
  )
}

# A drain client over `rows` (kept in an environment) and a folder.
fake <- function(rows, remote = tempfile("hf_"), ...) {
  db <- new.env()
  db$rows <- rows
  d1 <- list(
    d1_keys = function(until_iso) {
      k <- db$rows[db$rows$run_time <= until_iso, c("run_time", "chunk")]
      k[order(k$run_time, k$chunk), ]
    },
    d1_get = function(run_times) db$rows[db$rows$run_time %in% run_times, ],
    d1_delete = function(keys) {
      db$rows <- db$rows[!paste(db$rows$run_time, db$rows$chunk) %in% paste(keys$run_time, keys$chunk), ]
      invisible(nrow(keys))
    }
  )
  c(d1, .hf_folder_client(remote, ...), list(db = db, remote = remote))
}

quiet <- function(expr) {
  out <- NULL
  utils::capture.output(suppressMessages(out <- expr))
  out
}

stage <- function(client, stage_dir = tempfile("hf_stage_"), run_id = "r1", ...) {
  res <- quiet(td$hl_trades_drain_run(client, stage_dir, now = NOW_T, run_id = run_id, ...))
  res$dir <- stage_dir
  res
}
# stage and upload
publish <- function(client, ...) {
  res <- stage(client, ...)
  .hf_folder_publish(res$dir, client$remote)
  res
}
ack <- function(client, ...) quiet(td$hl_trades_ack_run(client, now = NOW_T, ...))

day_path <- function(client, day, dir = "spot_trades") {
  file.path(client$remote, "hyperliquid", dir, paste0("date=", day), "cf-1t.parquet")
}
read_day <- function(client, day, dir = "spot_trades") as.data.frame(arrow::read_parquet(day_path(client, day, dir)))

test_that("publish, then ack: one file per trade day, then D1 is emptied; no address anywhere", {
  cl <- fake(rows_old())
  res <- publish(cl)
  expect_equal(res$status, 0L)
  expect_equal(c(res$n_rows, res$n_trades), c(2L, 3L))
  d17 <- read_day(cl, "2026-12-17")
  d18 <- read_day(cl, "2026-12-18")
  expect_equal(names(d17), c("coin", "time", "tid", "px", "sz", "side", "hash", "live"))
  expect_equal(c(d17$tid, d18$tid), c(1, 2, 3))
  expect_equal(c(d17$live, d18$live), c(FALSE, TRUE, TRUE))
  expect_equal(nrow(read_day(cl, "2026-12-17", "spot_trades_runs")), 1L)
  expect_false(any(grepl(ADDRESS, unlist(c(d17, d18)), fixed = TRUE)))
  got <- ack(cl)
  expect_equal(c(got$status, got$deleted, got$kept), c(0L, 2L, 0L))
  expect_equal(nrow(cl$db$rows), 0L)
})

test_that("a second drain of the same rows stages nothing", {
  cl <- fake(rows_old())
  publish(cl)
  again <- stage(cl, run_id = "r2")
  expect_equal(again$status, 0L)
  expect_length(again$staged, 0L)
})

test_that("planted fault: nothing was uploaded, so nothing is deleted", {
  cl <- fake(rows_old())
  stage(cl)
  got <- ack(cl)
  expect_equal(got$deleted, 0L)
  expect_equal(nrow(cl$db$rows), 2L)
})

test_that("planted fault: a row younger than 48 h is published and kept", {
  young <- NOW - 3600
  cl <- fake(rbind(rows_old(), row(young, frame(young, msg(9, young + 1)))))
  expect_equal(publish(cl)$n_rows, 3L)
  got <- ack(cl)
  expect_equal(got$deleted, 2L)
  expect_equal(cl$db$rows$run_time, iso(young))
  # and one still inside the settle time is not even staged
  cl2 <- fake(row(NOW - 300, frame(NOW - 300, msg(9, NOW - 299))))
  expect_length(stage(cl2)$staged, 0L)
})

test_that("planted fault: a trade missing from the published day keeps its row (FAIL)", {
  cl <- fake(rows_old())
  publish(cl)
  d <- read_day(cl, "2026-12-17")
  arrow::write_parquet(d[d$tid != 2, ], day_path(cl, "2026-12-17"))
  got <- ack(cl)
  expect_equal(got$status, 1L)
  # both rows hold trade 2
  expect_equal(got$deleted, 0L)
  expect_match(got$fail[1], "1 trade(s) absent", fixed = TRUE)
})

test_that("planted fault: a published value that differs keeps the row (FAIL)", {
  cl <- fake(rows_old())
  publish(cl)
  d <- read_day(cl, "2026-12-18")
  d$sz <- d$sz + 1
  arrow::write_parquet(d, day_path(cl, "2026-12-18"))
  got <- ack(cl)
  expect_equal(c(got$status, got$deleted), c(1L, 1L))
  expect_equal(cl$db$rows$run_time, iso(OLD + 600))
})

test_that("planted fault: an unreadable Hugging Face is INDETERMINATE and deletes nothing", {
  cl <- fake(rows_old())
  publish(cl)
  for (broken in list(
    fake(rows_old(), cl$remote, fail_download = "spot_trades/"),
    fake(rows_old(), cl$remote, fail_list = "spot_trades_runs/")
  )) {
    got <- ack(broken)
    expect_equal(c(got$status, got$deleted), c(3L, 0L))
    expect_equal(nrow(broken$db$rows), 2L)
  }
})

test_that("planted fault: a day that cannot be read is not overwritten and its chunks stay off the ledger", {
  cl <- fake(rows_old()[1, ])
  publish(cl)
  before <- read_day(cl, "2026-12-17")
  cl2 <- fake(rbind(rows_old()[1, ], row(OLD + 300, frame(OLD + 300, msg(7, OLD + 301))),
                    row(OLD + 600, frame(OLD + 600, msg(8, OLD + 601)))),
              cl$remote, fail_download = "spot_trades/date=2026-12-17")
  res <- publish(cl2, run_id = "r2")
  expect_equal(res$status, 3L)
  expect_false(any(grepl("spot_trades/date=2026-12-17", res$staged, fixed = TRUE)))
  expect_equal(read_day(cl, "2026-12-17"), before)
  # the chunk of the good day is on the ledger, the other one is not
  expect_equal(res$n_rows, 1L)
})

test_that("planted fault: a different value for a published trade is a FAIL, the published one stays", {
  cl <- fake(rows_old()[1, ])
  publish(cl)
  before <- read_day(cl, "2026-12-17")
  cl2 <- fake(row(OLD + 300, frame(OLD + 300, c(msg(1, OLD + 2, px = "0.5"), msg(7, OLD + 301)))), cl$remote)
  res <- publish(cl2, run_id = "r2")
  expect_equal(res$status, 1L)
  expect_equal(res$n_rows, 0L)
  expect_equal(read_day(cl, "2026-12-17"), before)
  expect_equal(ack(cl2)$deleted, 0L)
})

test_that("a later drain adds to a published day and never shrinks it", {
  cl <- fake(rows_old()[1, ])
  publish(cl)
  cl2 <- fake(row(OLD + 300, frame(OLD + 300, msg(7, OLD + 301))), cl$remote)
  publish(cl2, run_id = "r2")
  expect_equal(read_day(cl, "2026-12-17")$tid, c(1, 2, 7))
  expect_equal(nrow(read_day(cl, "2026-12-17", "spot_trades_runs")), 2L)
  old <- read_day(cl, "2026-12-17")
  expect_match(td$hl_trades_guard(old, old[-1, ]), "has 2 rows")
  changed <- old
  changed$px[1] <- 2
  expect_match(td$hl_trades_guard(old, changed), "would change: px")
})

test_that("a corrupt row is preserved without addresses, and deleted only with its raw record", {
  bad <- paste0(rows_old()$body[1], "x") # lengths no longer add up
  cl <- fake(row(OLD, bad))
  res <- publish(cl)
  expect_equal(res$status, 1L)
  raw <- grep("spot_trades_raw", res$staged, value = TRUE)
  expect_length(raw, 1L)
  text <- readLines(file.path(res$dir, raw))
  expect_false(grepl(ADDRESS, text, fixed = TRUE))
  expect_match(jsonlite::fromJSON(text)$preserved, '"users":[]', fixed = TRUE)
  expect_match(jsonlite::fromJSON(text)$preserved, strrep("a", 64), fixed = TRUE)
  expect_equal(read_day(cl, "2026-12-17", "spot_trades_runs")$reason, "corrupt")
  # planted fault: the raw record is gone
  kept_raw <- file.path(cl$remote, raw)
  file.rename(kept_raw, paste0(kept_raw, ".away"))
  expect_equal(c(ack(cl)$deleted, nrow(cl$db$rows)), c(0L, 1L))
  file.rename(paste0(kept_raw, ".away"), kept_raw)
  expect_equal(ack(cl)$deleted, 1L)
})

test_that("a users array cut off in a corrupt row still loses its addresses", {
  cut <- paste0('{"users":["', ADDRESS, '","0x', strrep("8", 40))
  expect_false(grepl("9999999999", td$.tdrain_strip_users(cut), fixed = TRUE))
  expect_false(grepl("8888888888", td$.tdrain_strip_users(cut), fixed = TRUE))
})

test_that("planted fault: a D1 row that changed after publication is kept", {
  cl <- fake(rows_old())
  publish(cl)
  cl$db$rows$body[2] <- frame(OLD + 600, c(msg(2, OLD + 9), msg(3, OLD + 601), msg(4, OLD + 602)))
  got <- ack(cl)
  expect_equal(c(got$status, got$deleted), c(1L, 1L))
  expect_match(got$fail, "not the row the ledger lists", fixed = TRUE)
})

test_that("a server error message fails the drain and the row's text is preserved", {
  cl <- fake(row(OLD, frame(OLD, c(msg(1, OLD + 2), '{"channel":"error","data":"rejected"}'))))
  res <- publish(cl)
  expect_equal(res$status, 1L)
  expect_length(grep("spot_trades_raw", res$staged), 1L)
  expect_equal(ack(cl)$deleted, 1L)
})

test_that("a backlog is taken oldest first, a bounded number of slots at a time", {
  cl <- fake(rows_old())
  expect_equal(publish(cl, max_slots = 1L)$n_rows, 1L)
  expect_equal(publish(cl, max_slots = 1L, run_id = "r2")$n_rows, 1L)
  expect_equal(ack(cl)$deleted, 2L)
})

# One run split in two chunks: chunk 0 holds the snapshot (day 17), chunk 1 a push (day 18).
rows_split <- function() {
  rbind(
    row(OLD, frame(OLD, msg(1, OLD + 2), final = FALSE)),
    row(OLD, frame(OLD, msg(2, OLD + 700), chunk = 1L, first_seq = 1L), chunk = 1L)
  )
}
# The same client, but one published day cannot be listed.
unlistable <- function(client, day) {
  bad <- client
  bad$hf_list <- function(path) {
    if (grepl(paste0("spot_trades/date=", day), path, fixed = TRUE)) stop("HF unavailable") else client$hf_list(path)
  }
  bad
}

test_that("planted fault: a chunk held back and retried alone keeps the live flag of its run (#1186)", {
  cl <- fake(rows_split())
  first <- publish(unlistable(cl, "2026-12-18"))
  expect_equal(c(first$status, first$n_rows), c(3L, 1L))
  expect_equal(publish(cl, run_id = "r2")$n_rows, 1L)
  expect_true(read_day(cl, "2026-12-18")$live)
})

test_that("planted fault: an ack between the two drains keeps the sibling chunk of a held one (#1186)", {
  cl <- fake(rows_split())
  publish(unlistable(cl, "2026-12-18"))
  # chunk 0 is published and old enough, but it is the context of the held chunk 1
  expect_equal(ack(cl)$deleted, 0L)
  publish(cl, run_id = "r2")
  expect_true(read_day(cl, "2026-12-18")$live)
  expect_equal(ack(cl)$deleted, 2L)
})

test_that("planted fault: slots held by one bad day do not crowd newer slots out of the cap (#1186)", {
  held <- do.call(rbind, lapply(0:2, function(i) {
    s <- OLD + 60 * i
    row(s, frame(s, msg(i + 1, s + 2)))
  }))
  newer <- row(OLD + 900, frame(OLD + 900, msg(9, OLD + 901)))
  cl <- fake(rbind(held, newer))
  res <- publish(unlistable(cl, "2026-12-17"), max_slots = 2L)
  expect_equal(c(res$status, res$n_rows), c(3L, 1L))
  expect_equal(read_day(cl, "2026-12-18")$tid, 9)
  # once the day can be read again, the held slots drain too
  publish(cl, max_slots = 2L, run_id = "r2")
  publish(cl, max_slots = 2L, run_id = "r3")
  expect_equal(read_day(cl, "2026-12-17")$tid, c(1, 2, 3))
})

# Trade 5 is pushed in the run of `push_s` and repeated in the snapshot of a later run.
push_s <- OLD + 300
pushed <- function() row(push_s, frame(push_s, c(msg(2, push_s - 50), msg(5, push_s + 10))))
snapshot_of <- function(slot_s) row(slot_s, frame(slot_s, msg(5, push_s + 10)))
live_of <- function(client, tid) {
  d <- read_day(client, "2026-12-17")
  d$live[d$tid == tid]
}

test_that("planted fault: a later snapshot drained before the push still ends live = TRUE (#1186)", {
  cl <- fake(rbind(
    row(OLD, frame(OLD, msg(1, OLD - 50))), pushed(), snapshot_of(OLD + 600), snapshot_of(OLD + 900)
  ))
  # cap of 2: the oldest and the newest slot go first, the push waits for a later drain
  for (i in 1:2) expect_equal(publish(cl, max_slots = 2L, run_id = paste0("r", i))$status, 0L)
  expect_true(live_of(cl, 5))
  expect_equal(ack(cl)$deleted, 4L)
})

test_that("a change of the live flag alone rewrites the day file, and nothing else changes (#1186)", {
  cl <- fake(snapshot_of(OLD + 600))
  publish(cl)
  d <- read_day(cl, "2026-12-17")
  expect_false(d$live)
  # trade 5 again, the second message of its connection: a push, and no new trade
  only_flag <- row(push_s, frame(push_s, c(msg(5, push_s + 10), msg(5, push_s + 10))))
  res <- publish(fake(only_flag, cl$remote), run_id = "r2")
  expect_equal(c(res$status, res$n_trades), c(0L, 0L))
  expect_length(grep("spot_trades/date=2026-12-17", res$staged, fixed = TRUE), 1L)
  after <- read_day(cl, "2026-12-17")
  expect_true(after$live)
  expect_equal(after[names(after) != "live"], d[names(d) != "live"])
})

test_that("live goes from FALSE to TRUE, never back (#1186)", {
  cl <- fake(pushed())
  publish(cl)
  expect_true(live_of(cl, 5))
  publish(fake(snapshot_of(OLD + 600), cl$remote), run_id = "r2")
  expect_true(live_of(cl, 5))
  yes <- read_day(cl, "2026-12-17")
  no <- yes
  no$live <- FALSE
  expect_true(all(td$hl_trades_merge(yes, no)$live == yes$live))
  expect_true(all(td$hl_trades_merge(no, yes)$live == yes$live))
  expect_null(td$hl_trades_guard(no, yes))
  expect_match(td$hl_trades_guard(yes, no), "would change: live")
})

test_that("planted fault: D1 says live, the published row does not: ack keeps the row (FAIL) (#1186)", {
  cl <- fake(pushed())
  publish(cl)
  d <- read_day(cl, "2026-12-17")
  d$live <- FALSE
  arrow::write_parquet(d, day_path(cl, "2026-12-17"))
  got <- ack(cl)
  expect_equal(c(got$status, got$deleted, nrow(cl$db$rows)), c(1L, 0L, 1L))
  expect_match(got$fail, "1 live not flagged", fixed = TRUE)
})

test_that("after the drain has emptied D1, the coverage check reads the published data", {
  slots <- OLD + 300 * 0:11
  rows <- do.call(rbind, lapply(seq_along(slots), function(i) {
    s <- slots[i]
    row(s, frame(s, c(msg(10 * i, s + 2), msg(10 * i + 1, s + 100), msg(10 * i + 2, s + 200))))
  }))
  truth <- expand.grid(off = c(2, 100, 200), s = slots)
  truth <- truth$s + truth$off
  candles <- function(coin, start_ms, end_ms) {
    t <- truth[truth >= start_ms / 1000 & truth <= end_ms / 1000]
    bars <- table(floor(t / 900) * 900)
    lapply(names(bars), function(b) {
      list(s = coin, i = "15m", t = as.numeric(b) * 1000, n = as.integer(bars[[b]]), v = sprintf("%.1f", 10.5 * bars[[b]]))
    })
  }
  cl <- fake(rows)
  publish(cl)
  expect_equal(ack(cl)$deleted, 12L)
  client <- function(remote) {
    c(list(
      d1_created = function() OLD - 86400,
      d1_run_times = function(since_iso) character(),
      d1_rows = function(run_times) NULL,
      candles = candles
    ), .hf_folder_client(remote))
  }
  td$HL_TCOV_MIN_LIVE <- 10L
  withr::defer(td$HL_TCOV_MIN_LIVE <- 100L)
  end <- as.POSIXct(OLD + 3600 + 60, origin = "1970-01-01", tz = "UTC")
  res <- td$hl_tcov_check(client(cl$remote), now = end, hours = 1L)
  expect_equal(c(res$fail), character())
  expect_equal(res$pairs$status, "PASS")
  expect_equal(res$pairs$collected, res$pairs$candle_n)
  expect_gte(res$info$live, 10)
  # (a2) from published rows alone: connected_at + connected_s per final row, one second of lead gap
  expect_true(res$info$sum_interval)
  expect_equal(res$info$uncovered_s, 1)
  # planted fault: a trade missing from the published day
  d <- read_day(cl, "2026-12-18")
  arrow::write_parquet(d[-5, ], day_path(cl, "2026-12-18"))
  lost <- td$hl_tcov_check(client(cl$remote), now = end, hours = 1L)
  expect_true(any(grepl("(b) more than", lost$fail, fixed = TRUE)))
  # planted fault: Hugging Face unreadable is undecided, never a pass
  broken <- client(cl$remote)
  broken$hf_list <- function(path) stop("HF unavailable")
  expect_error(td$hl_tcov_check(broken, now = end, hours = 1L), class = "hl_tcov_unreadable")
  # published data means "deployed", even when D1 is empty
  expect_true(td$.tcov_ever_published(client(cl$remote), NOW_T))
  expect_false(td$.tcov_ever_published(client(tempfile("none_")), NOW_T))
})

test_that("the real client reads keys and deletes by (run_time, chunk)", {
  sent <- list()
  httr2::local_mocked_responses(function(req) {
    if (grepl("/d1/database\\?", req$url)) {
      return(httr2::response_json(body = list(success = TRUE, result = list(
        list(name = "hl-trades", uuid = "u1", created_at = "2026-12-14T00:00:00.000Z")
      ))))
    }
    sent[[length(sent) + 1L]] <<- req$body$data
    results <- if (grepl("^SELECT", req$body$data$sql)) list(list(run_time = iso(OLD), chunk = 1)) else list()
    httr2::response_json(body = list(success = TRUE, result = list(list(success = TRUE, results = results))))
  })
  cl <- td$hl_trades_client("acct", "tok")
  keys <- cl$d1_keys(iso(NOW))
  expect_equal(keys, data.frame(run_time = iso(OLD), chunk = 1L))
  n <- td$HL_TDRAIN_DELETE_ROWS + 1L
  cl$d1_delete(data.frame(run_time = iso(OLD + seq_len(n)), chunk = seq_len(n)))
  expect_length(sent, 3L)
  expect_match(sent[[2]]$sql, "^DELETE FROM chunks WHERE \\(run_time = \\? AND chunk = CAST\\(\\? AS INTEGER\\)\\) OR ")
  expect_length(sent[[2]]$params, 2L * td$HL_TDRAIN_DELETE_ROWS)
  expect_equal(unlist(sent[[3]]$params), c(iso(OLD + n), as.character(n)))
})

test_that("the command line: usage 2, not configured or unreadable 3, a clean run 0", {
  expect_equal(quiet(td$.tdrain_main("--mode=delete")), 2L)
  expect_equal(quiet(td$.tdrain_main("--out-dir=/usr/local/x")), 2L)
  expect_equal(quiet(td$.tdrain_main(character(), env = function(v, unset) unset)), 3L)
  down <- fake(rows_old())
  down$d1_keys <- function(until_iso) stop("D1 query: HTTP 500")
  for (mode in c("--mode=stage", "--mode=ack")) {
    expect_equal(quiet(td$.tdrain_main(c(mode, paste0("--out-dir=", tempfile("hf_stage_"))), client = down, now = NOW_T)), 3L)
  }
  cl <- fake(rows_old())
  expect_equal(quiet(td$.tdrain_main(paste0("--out-dir=", tempfile("hf_stage_")), client = cl, now = NOW_T)), 0L)
})

test_that("a row written by the real worker.js drains and is deleted", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  body <- paste(
    system2(node, shQuote(here::here("tests", "hl_trades_collector", "make_row.mjs")), stdout = TRUE),
    collapse = "\n"
  )
  cl <- fake(data.frame(run_time = "2026-12-13T12:05:00.000Z", chunk = 0L, body = body))
  res <- publish(cl)
  expect_equal(res$status, 0L, info = paste(c(res$fail, res$undecided), collapse = "; "))
  expect_equal(res$n_trades, 2L)
  led <- read_day(cl, "2026-12-13", "spot_trades_runs")
  expect_false(anyNA(led$connected_at))
  expect_equal(ack(cl)$deleted, 1L)
})

test_that("the rows kept in D1 outlast the health check's window", {
  lib <- readLines(here::here("scripts", "cf_hl_trades_lib.sh"))
  window <- as.numeric(sub("^TRADES_WINDOW_S=([0-9]+).*", "\\1", grep("^TRADES_WINDOW_S=", lib, value = TRUE)))
  expect_gt(td$HL_TDRAIN_KEEP_S, window + td$HL_TCOV_START_GRACE_S + 3600)
  expect_gte(td$HL_TDRAIN_KEEP_S, td$HL_TCOV_HOURS * 3600 + 3600)
})

test_that("the drain workflow runs the trade steps and feeds their codes into the verdict", {
  wf <- yaml::read_yaml(here::here(".github", "workflows", "hl-book-drain.yml"))
  steps <- wf$jobs$drain$steps
  by_id <- function(id) Filter(function(s) identical(s$id, id), steps)[[1]]
  expect_match(by_id("tdrain")$run, "drain_hl_trades_d1.R --mode=stage --out-dir=hf_stage_trades", fixed = TRUE)
  expect_match(by_id("tupload")$run, "hf_upload_commit.sh hf_stage_trades", fixed = TRUE)
  expect_match(by_id("tack")$run, "drain_hl_trades_d1.R --mode=ack", fixed = TRUE)
  expect_match(by_id("tack")$run, 'if [ "$UPLOAD" != "0" ]', fixed = TRUE)
  expect_identical(by_id("tack")$env$UPLOAD, "${{ steps.tupload.outputs.code }}")
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN }}", unlist(s$env), fixed = TRUE)), logical(1))
  expect_equal(unname(unlist(lapply(steps[has_token], `[[`, "id"))), c("upload", "tupload"))
  verdict <- steps[[length(steps)]]
  expect_identical(verdict$name, "Verdict")
  for (v in c("TDRAIN", "TUPLOAD", "TACK")) {
    expect_match(verdict$run, sprintf('"${%s:-3}"', v), fixed = TRUE)
  }
  check <- yaml::read_yaml(here::here(".github", "workflows", "hl-trades-check.yml"))
  install <- paste(unlist(lapply(check$jobs$check$steps, `[[`, "run")), collapse = "\n")
  for (p in c("arrow", "dplyr", "httr2", "jsonlite", "cli", "rlang", "here")) {
    expect_match(install, sprintf('"%s"', p), fixed = TRUE)
  }
})
