testthat::local_edition(3)
source(here::here("scripts", "hl_trade_set.R"))

# scripts/hl_trade_set.R (#1103): the trade_set.json writer. No network: the Hugging Face dataset
# is a local folder (helper-hl-hf-folder.R).

.legs <- .HL_COB_LEG_COINS                       # xyz:SP500, xyz:GOLD, xyz:CL, xyz:BRENTOIL, xyz:NATGAS

# Median traded value per coin = the named number (close 1, so volume_base = value).
.ts_daily <- function(vols, days = 40L, last = as.Date("2026-11-29")) {
  g <- expand.grid(coin = names(vols), i = seq_len(days), stringsAsFactors = FALSE)
  data.frame(dex = ifelse(grepl(":", g$coin), sub(":.*", "", g$coin), ""), coin = g$coin,
             date = last - (days - g$i), close = 1, volume_base = unname(vols[g$coin]),
             stringsAsFactors = FALSE)
}
.ts_markets <- function(vols, delisted = character()) {
  data.frame(dex = ifelse(grepl(":", names(vols)), sub(":.*", "", names(vols)), ""),
             coin = names(vols), is_delisted = names(vols) %in% delisted, stringsAsFactors = FALSE)
}
# 20 ordinary markets ranked A01 (largest) .. A20, and the five legs, far below.
.ts_vols <- function() {
  a <- stats::setNames(seq(2000, 1050, length.out = 20), sprintf("A%02d", 1:20))
  c(a, stats::setNames(rep(1, length(.legs)), .legs))
}
.ts_ranked <- function(vols, delisted = character()) {
  hl_liquid_set(.ts_daily(vols), .ts_markets(vols, delisted), n_top = .Machine$integer.max)
}
.ts_step <- function(vols, prior, week, ...) hl_ts_next(.ts_ranked(vols), prior, week, ...)

test_that("the ISO week is the ISO year's week, not the calendar year's", {
  expect_identical(hl_ts_iso_week(as.Date("2026-11-30")), "2026-W49")
  expect_identical(hl_ts_iso_week(as.Date("2026-12-31")), "2026-W53")
  expect_identical(hl_ts_iso_week(as.Date("2027-01-01")), "2026-W53")   # still the 2026 ISO year
})

test_that("the first read: the legs and the top 10 join, nothing else", {
  r <- .ts_step(.ts_vols(), NULL, "2026-W49")
  expect_setequal(r$members$coin, c(sprintf("A%02d", 1:10), .legs))
  expect_equal(nrow(r$members), 15L)
  expect_true(all(r$members$weeks_outside == 0L))
  expect_true(all(r$members$selection[r$members$coin %in% .legs] == "strategy leg"))
  expect_equal(nrow(r$dropped), 0L)
  expect_length(r$legs_missing, 0L)
})

test_that("the ranking is hl_liquid_set's own (one home), not a copy", {
  vols <- .ts_vols()
  r <- .ts_step(vols, NULL, "2026-W49")
  ref <- .ts_ranked(vols)
  m <- r$members[match(ref$coin[ref$coin %in% r$members$coin], r$members$coin), ]
  expect_equal(m$rank, ref$rank[ref$coin %in% r$members$coin])
  expect_equal(m$traded_value_median_usd, ref$traded_value_median_usd[ref$coin %in% r$members$coin])
})

# The hysteresis tests need one spare slot for the market that joins as a member falls out, so
# they run with a cap one above the production cap; the cap itself is tested below.
.hyst_cap <- HL_TS_CAP + 1L

test_that("a member outside the top 15 leaves only after 4 consecutive weekly reads", {
  vols <- .ts_vols()
  prior <- .ts_step(vols, NULL, "2026-W49", cap = .hyst_cap)$members
  vols[["A10"]] <- 1000    # below A11..A20 and A01..A09: rank 20, outside the top 15
  w <- c("2026-W50", "2026-W51", "2026-W52")
  for (k in 1:3) {
    r <- .ts_step(vols, prior, w[k], cap = .hyst_cap)
    expect_true("A10" %in% r$members$coin, info = paste("read", k))
    expect_equal(r$members$weeks_outside[r$members$coin == "A10"], k)
    prior <- r$members
  }
  r <- .ts_step(vols, prior, "2026-W53", cap = .hyst_cap)
  expect_false("A10" %in% r$members$coin)
  expect_match(r$dropped$reason[r$dropped$coin == "A10"], "4 consecutive weekly reads outside the top 15")
})

test_that("a read inside the top 15 resets the count", {
  vols <- .ts_vols()
  prior <- .ts_step(vols, NULL, "2026-W49", cap = .hyst_cap)$members
  low <- vols; low[["A10"]] <- 1000
  r1 <- .ts_step(low, prior, "2026-W50", cap = .hyst_cap)
  r2 <- .ts_step(low, r1$members, "2026-W51", cap = .hyst_cap)
  expect_equal(r2$members$weeks_outside[r2$members$coin == "A10"], 2L)
  r3 <- .ts_step(vols, r2$members, "2026-W52", cap = .hyst_cap)           # back to rank 10
  expect_equal(r3$members$weeks_outside[r3$members$coin == "A10"], 0L)
})

test_that("a re-run in the same ISO week never counts that week twice (F6)", {
  vols <- .ts_vols()
  prior <- .ts_step(vols, NULL, "2026-W49", cap = .hyst_cap)$members
  low <- vols; low[["A10"]] <- 1000
  once <- .ts_step(low, prior, "2026-W50", cap = .hyst_cap)
  twice <- .ts_step(low, once$members, "2026-W50", cap = .hyst_cap)
  thrice <- .ts_step(low, twice$members, "2026-W50", cap = .hyst_cap)
  expect_equal(once$members$weeks_outside[once$members$coin == "A10"], 1L)
  expect_equal(twice$members$weeks_outside[twice$members$coin == "A10"], 1L)
  expect_equal(thrice$members, once$members)
  # a different week does count
  nxt <- .ts_step(low, thrice$members, "2026-W51", cap = .hyst_cap)
  expect_equal(nxt$members$weeks_outside[nxt$members$coin == "A10"], 2L)
})

test_that("a strategy leg never leaves, however far outside; a delisted member does", {
  vols <- .ts_vols()
  prior <- .ts_step(vols, NULL, "2026-W49")$members
  wk <- c("2026-W50", "2026-W51", "2026-W52", "2026-W53", "2027-W01")
  for (w in wk) {
    r <- hl_ts_next(.ts_ranked(vols, delisted = "A03"), prior, w)
    prior <- r$members
  }
  expect_true(all(.legs %in% r$members$coin))
  expect_true(all(r$members$weeks_outside[r$members$coin %in% .legs] == 0L))
  expect_false("A03" %in% r$members$coin)
  # a leg that is delisted is reported, not an error, and not in the set
  r2 <- hl_ts_next(.ts_ranked(vols, delisted = "xyz:CL"), NULL, "2026-W49")
  expect_identical(r2$legs_missing, "xyz:CL")
  expect_false("xyz:CL" %in% r2$members$coin)
})

test_that("at the cap the legs stay and a stronger newcomer displaces a weaker holdover", {
  vols <- .ts_vols()
  vols_wide <- c(vols[sprintf("A%02d", 1:20)], vols[.legs])
  prior <- .ts_step(vols_wide, NULL, "2026-W49")$members              # A01..A10 + 5 legs = the cap
  expect_equal(nrow(prior), HL_TS_CAP)
  # a newcomer, N1, now has the 3rd-largest median; A10 is the weakest holdover
  vols2 <- c(N1 = 1900, vols_wide)
  r <- .ts_step(vols2, prior, "2026-W50")
  expect_equal(nrow(r$members), HL_TS_CAP)
  expect_true("N1" %in% r$members$coin)
  expect_true(all(.legs %in% r$members$coin))
  expect_true("A09" %in% r$members$coin)
  expect_false("A10" %in% r$members$coin)                             # the weakest holdover went
  expect_match(r$dropped$reason[r$dropped$coin == "A10"], sprintf("cap of %d binds", HL_TS_CAP))
  # when the cap does not bind, nothing is displaced
  r_free <- .ts_step(vols_wide, prior[prior$coin != "A10", ], "2026-W50")
  expect_equal(nrow(r_free$members), HL_TS_CAP)
  expect_equal(nrow(r_free$dropped), 0L)
})

# #1121: the Worker may make 50 subrequests a run. Its own source is the home of the overhead
# (the non-snapshot fetches) and of the snapshot count; the cap must leave the budget intact.
test_that("the cap times the snapshots plus the Worker's worst-case overhead fits 50 subrequests", {
  w <- readLines(here::here("cloudflare", "hl-book-collector", "worker.js"))
  limit <- as.integer(sub(".*SUBREQUEST_LIMIT = ([0-9]+);.*", "\\1", grep("const SUBREQUEST_LIMIT", w, value = TRUE)))
  snaps <- length(gregexpr("nSigFigs: ", grep("const SNAPSHOTS = ", w, value = TRUE))[[1]])
  # non-snapshot fetches: the one constant in worker.js (an expression of integers added up:
  # list read with its redirect, cached-list read, D1 write)
  rhs <- sub(".*const SUBREQUEST_OVERHEAD = ([0-9 +]+);.*", "\\1", grep("const SUBREQUEST_OVERHEAD", w, value = TRUE))
  overhead <- sum(as.integer(strsplit(rhs, "\\s*\\+\\s*")[[1]]))
  expect_identical(limit, 50L)
  expect_identical(snaps, 3L)
  expect_identical(overhead, 4L)
  expect_lte(HL_TS_CAP * snaps + overhead, limit)
})

test_that("a candidate list of 20 markets is capped at 15", {
  vols <- .ts_vols()
  vols_wide <- c(vols[sprintf("A%02d", 1:20)], vols[.legs])
  # join_rank 25 lets all 20 ordinary markets (and the 5 legs) in as candidates
  r <- hl_ts_next(.ts_ranked(vols_wide), NULL, "2026-W49", legs = .legs, join_rank = 25L)
  expect_identical(HL_TS_CAP, 15L)
  expect_equal(nrow(r$members), 15L)
  expect_true(all(.legs %in% r$members$coin))
  expect_equal(nrow(r$dropped), 10L)       # 20 + 5 candidates, 15 kept
})

test_that("legs alone above the cap is an owner decision: exit 3, nothing written", {
  legs17 <- sprintf("xyz:L%02d", 1:17)
  vols <- stats::setNames(rep(1, 17), legs17)
  expect_error(hl_ts_next(.ts_ranked(vols), NULL, "2026-W49", legs = legs17),
               class = "hl_ts_legs_exceed_cap")
  # through the writer
  remote <- withr::local_tempdir(); dir <- withr::local_tempdir(); stage <- withr::local_tempdir()
  arrow::write_parquet(.ts_daily(vols), file.path(dir, "perp_daily.parquet"))
  arrow::write_parquet(.ts_markets(vols), file.path(dir, "perp_markets.parquet"))
  r <- hl_ts_write(.hf_folder_client(remote), dir, stage, now = as.POSIXct("2026-11-30 06:00:00", tz = "UTC"),
                   legs = legs17)
  expect_identical(r$status, 3L)
  expect_match(r$why, sprintf("exceed the cap of %d", HL_TS_CAP))
  expect_length(list.files(stage, recursive = TRUE), 0L)
})

# ── the writer, end to end ──────────────────────────────────────────────────

.ts_fixture <- function(vols = .ts_vols()) {
  e <- new.env(parent = emptyenv())
  e$remote <- withr::local_tempdir(.local_envir = parent.frame())
  e$dir <- withr::local_tempdir(.local_envir = parent.frame())
  e$stage <- withr::local_tempdir(.local_envir = parent.frame())
  arrow::write_parquet(.ts_daily(vols), file.path(e$dir, "perp_daily.parquet"))
  arrow::write_parquet(.ts_markets(vols), file.path(e$dir, "perp_markets.parquet"))
  e
}
.now <- function(d = "2026-11-30 06:00:00") as.POSIXct(d, tz = "UTC")

test_that("the first write produces a valid file that every consumer reads back", {
  fx <- .ts_fixture()
  r <- hl_ts_write(.hf_folder_client(fx$remote), fx$dir, fx$stage, .now())
  expect_identical(r$status, 0L)
  expect_true(r$first_write)
  path <- file.path(fx$stage, "hyperliquid", "trade_set.json")
  expect_true(file.exists(path))
  back <- hl_ts_read(path)
  expect_identical(back$iso_week, "2026-W49")
  expect_setequal(back$members$coin, c(sprintf("A%02d", 1:10), .legs))
  expect_lte(nrow(back$members), HL_TS_CAP)
})

test_that("the counter survives the round trip through the file and a same-week re-run changes nothing", {
  fx <- .ts_fixture()
  cl <- .hf_folder_client(fx$remote)
  hl_ts_write(cl, fx$dir, fx$stage, .now("2026-11-30 06:00:00"))
  .hf_folder_publish(fx$stage, fx$remote)
  # A10 falls out of the top 15 for the following week's read; A11 joins, so the writer needs one
  # spare slot: the script's cap is lifted by one for this test only
  cap_env <- environment(hl_ts_write)
  old_cap <- get("HL_TS_CAP", envir = cap_env)
  assign("HL_TS_CAP", .hyst_cap, envir = cap_env)
  withr::defer(assign("HL_TS_CAP", old_cap, envir = cap_env))
  vols <- .ts_vols(); vols[["A10"]] <- 1000
  arrow::write_parquet(.ts_daily(vols), file.path(fx$dir, "perp_daily.parquet"))
  stage2 <- withr::local_tempdir()
  r <- hl_ts_write(cl, fx$dir, stage2, .now("2026-12-07 06:00:00"))
  expect_false(r$first_write)
  expect_identical(r$members$weeks_outside[r$members$coin == "A10"], 1L)
  .hf_folder_publish(stage2, fx$remote)
  stage3 <- withr::local_tempdir()
  r2 <- hl_ts_write(cl, fx$dir, stage3, .now("2026-12-09 06:00:00"))      # same ISO week 50
  expect_identical(r2$members$weeks_outside[r2$members$coin == "A10"], 1L)
})

test_that("an unreadable previous trade_set.json is exit 3 and writes nothing (never restarts the counters)", {
  fx <- .ts_fixture()
  dir.create(file.path(fx$remote, "hyperliquid"), recursive = TRUE)
  writeLines("{ this is not json", file.path(fx$remote, "hyperliquid", "trade_set.json"))
  r <- hl_ts_write(.hf_folder_client(fx$remote), fx$dir, fx$stage, .now())
  expect_identical(r$status, 3L)
  expect_match(r$why, "previous trade_set.json could not be read")
  expect_length(list.files(fx$stage, recursive = TRUE), 0L)
  # a listing error is the same
  cl <- .hf_folder_client(fx$remote, fail_list = "hyperliquid")
  r2 <- hl_ts_write(cl, fx$dir, fx$stage, .now())
  expect_identical(r2$status, 3L)
})

test_that("a valid-looking but wrong file (no markets, over the cap, duplicate) is refused", {
  good <- function() list(version = 1L, iso_week = "2026-W49",
                          markets = list(list(dex = "", coin = "A01", weeks_outside = 0L, last_counted_week = "2026-W49")))
  w <- function(x) { p <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame()); jsonlite::write_json(x, p, auto_unbox = TRUE); p }
  expect_no_error(hl_ts_read(w(good())))
  x <- good(); x$markets <- list()
  expect_error(hl_ts_read(w(x)), class = "hl_ts_bad_file")
  x <- good(); x$markets <- rep(x$markets, 17)
  expect_error(hl_ts_read(w(x)), class = "hl_ts_bad_file")
  x <- good(); x$markets <- rep(x$markets, 2)
  expect_error(hl_ts_read(w(x)), class = "hl_ts_bad_file")
  x <- good(); x$version <- 2L
  expect_error(hl_ts_read(w(x)), class = "hl_ts_bad_file")
})

test_that("missing inputs are exit 3, never a partial write", {
  fx <- .ts_fixture()
  file.remove(file.path(fx$dir, "perp_markets.parquet"))
  r <- hl_ts_write(.hf_folder_client(fx$remote), fx$dir, fx$stage, .now())   # nothing on the fake HF either
  expect_identical(r$status, 3L)
  expect_match(r$why, "inputs unavailable")
  expect_length(list.files(fx$stage, recursive = TRUE), 0L)
})

test_that("a missing input is downloaded from Hugging Face (the trade-set-only run)", {
  fx <- .ts_fixture()
  dir.create(file.path(fx$remote, "hyperliquid"), recursive = TRUE)
  file.copy(file.path(fx$dir, c("perp_daily.parquet", "perp_markets.parquet")), file.path(fx$remote, "hyperliquid"))
  empty <- withr::local_tempdir()
  r <- hl_ts_write(.hf_folder_client(fx$remote), empty, fx$stage, .now())
  expect_identical(r$status, 0L)
})

# A week in which the quality gate withholds the bar tables (Refs #870): perp_markets is newer
# than perp_daily.
test_that("a perp_markets newer than perp_daily adds no market without bars and does not fail", {
  fx <- .ts_fixture()
  newer <- .ts_markets(c(.ts_vols(), NEWLISTING = 9999), delisted = "A01")
  arrow::write_parquet(newer, file.path(fx$dir, "perp_markets.parquet"))
  r <- hl_ts_write(.hf_folder_client(fx$remote), fx$dir, fx$stage, .now())
  expect_identical(r$status, 0L)
  expect_false("NEWLISTING" %in% r$members$coin)
  expect_false("A01" %in% r$members$coin)          # the delisting flag does apply
  expect_setequal(r$members$coin, c(sprintf("A%02d", 2:11), .legs))
})

test_that("the set's own invariants are checked (red when broken)", {
  m <- data.frame(coin = c("a", "a"), stringsAsFactors = FALSE)
  expect_match(hl_ts_check(m, legs = character()), "listed twice")
  expect_match(hl_ts_check(m[0, , drop = FALSE], legs = character()), "empty")
  big <- data.frame(coin = sprintf("m%02d", 1:17))
  expect_match(hl_ts_check(big, legs = character()), "over the cap")
  expect_length(hl_ts_check(data.frame(coin = c("a", "b")), legs = "a"), 0L)
  expect_match(hl_ts_check(data.frame(coin = "b"), legs = "a"), "a live strategy leg is missing")
})

# ── the command line ─────────────────────────────────────────────────────────

test_that("`coins` prints the published set, and exits 3 for missing, unreadable or absent", {
  fx <- .ts_fixture()
  cl <- .hf_folder_client(fx$remote)
  # nothing published yet
  expect_identical(suppressMessages(.ts_main("coins", client = cl)), 3L)
  hl_ts_write(cl, fx$dir, fx$stage, .now())
  .hf_folder_publish(fx$stage, fx$remote)
  out <- utils::capture.output(st <- .ts_main("coins", client = cl))
  expect_identical(st, 0L)
  expect_setequal(strsplit(out, ",", fixed = TRUE)[[1]], c(sprintf("A%02d", 1:10), .legs))
  # unreadable
  writeLines("garbage", file.path(fx$remote, "hyperliquid", "trade_set.json"))
  expect_identical(suppressMessages(.ts_main("coins", client = cl)), 3L)
  # a listing error
  expect_identical(suppressMessages(.ts_main("coins", client = .hf_folder_client(fx$remote, fail_list = "hyperliquid"))), 3L)
})

test_that("usage errors are exit 2", {
  expect_identical(suppressMessages(.ts_main(character())), 2L)
  expect_identical(suppressMessages(.ts_main(c("write", "--dir=x"))), 2L)
  expect_identical(suppressMessages(.ts_main(c("coins", "--bogus=1"))), 2L)
})

test_that("the file's shape is pinned for the other collectors: markets[] with coin, leg, rank", {
  fx <- .ts_fixture()
  hl_ts_write(.hf_folder_client(fx$remote), fx$dir, fx$stage, .now())
  x <- jsonlite::fromJSON(file.path(fx$stage, "hyperliquid", "trade_set.json"), simplifyVector = FALSE)
  expect_true(is.list(x$markets) && length(x$markets) > 0L)
  for (m in x$markets) {
    expect_true(is.character(m$coin) && length(m$coin) == 1L)
    expect_true(is.logical(m$leg) && length(m$leg) == 1L)
    expect_true(is.numeric(m$rank) && m$rank == round(m$rank) && m$rank >= 1)
  }
  legs <- vapply(x$markets, function(m) m$leg, logical(1))
  coins <- vapply(x$markets, function(m) m$coin, "")
  expect_setequal(coins[legs], .legs)
  expect_false(any(coins[!legs] %in% .legs))
  expect_equal(x$markets[[which(coins == "A01")]]$rank, 1)
})

test_that("run by Rscript, the script finds the two files it sources (#1103)", {
  script <- normalizePath(here::here("scripts", "hl_trade_set.R"), mustWork = TRUE)
  wd <- withr::local_tempdir()
  withr::local_dir(wd)   # NOT the repo root, as in the workflow's runner
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script), "bogus"),
                                  stdout = TRUE, stderr = TRUE))
  txt <- paste(out, collapse = "\n")
  expect_false(grepl("it is a directory|Cannot locate", txt))
  expect_match(txt, "usage: hl_trade_set.R")
  expect_identical(attr(out, "status"), 2L)
})
