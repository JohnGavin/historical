testthat::local_edition(3)

# The data of the Hyperliquid stablecoin page (R/hl_dashboard.R, R/hl_dashboard_checks.R,
# R/hl_dashboard/_targets.R, scripts/hl_dashboard_build.R; Refs #1099). Fixtures: helper-hl-dashboard.R.
# No network. Each planted fault below is a value chosen so the right answer is known by hand.

test_that("a close 62 bps above the peg is 62 bps; an untraded bar has no distance, never 0", {
  p <- .hdf_pieces(.hdf_folder())
  peg <- hl_dash_peg(p$b1d, "1d")
  d <- peg[peg$coin == "@150" & peg$t == as.Date("2026-03-10"), ]
  expect_equal(d$dev_close_bps, 62)
  expect_equal(d$dev_max_bps, 62)
  expect_equal(d$range_bps, 1e4 * (1.0062 - 0.9999) / 1.0062)
  expect_equal(d$vol_est_quote, 10 * 1.0062)
  bars <- p$b1d
  bars$traded[1] <- FALSE
  expect_true(is.na(hl_dash_peg(bars, "1d")$dev_close_bps[1]))
  expect_snapshot(hl_dash_peg(bars, "1d")[1:2, ])
})

test_that("one more outlier day moves the share beyond the limit by exactly one day of twenty", {
  base <- .hdf_pieces(.hdf_folder())
  s0 <- hl_dash_peg_summary(hl_dash_peg(base$b1d, "1d"), hl_dash_peg(base$b15, "15m"),
                            hl_dash_peg(base$b1h, "1h"), "@150", as.Date("2026-03-20"))[[1L]]
  expect_equal(s0$share_out, 0.1)                       # the days of 62 and 80 bps
  more <- .hdf_pieces(.hdf_folder(plant = function(d) { d$high[d$coin == "@150" & d$date == as.Date("2026-03-14")] <- 1.0090; d }))
  s1 <- hl_dash_peg_summary(hl_dash_peg(more$b1d, "1d"), hl_dash_peg(more$b15, "15m"),
                            hl_dash_peg(more$b1h, "1h"), "@150", as.Date("2026-03-20"))[[1L]]
  expect_equal(s1$share_out, 0.15)
  expect_equal(s0$n_traded_days, 20L)
})

test_that("the finest grain is the 15-minute file; without it, the hourly one", {
  p <- .hdf_pieces(.hdf_folder())
  peg <- list(`1d` = hl_dash_peg(p$b1d, "1d"), `1h` = hl_dash_peg(p$b1h, "1h"), `15m` = hl_dash_peg(p$b15, "15m"))
  s <- hl_dash_peg_summary(peg$`1d`, peg$`15m`, peg$`1h`, "@150", as.Date("2026-03-20"))[[1L]]
  expect_identical(c(s$finest_grain, s$finest_start), c("15m", "2026-03-19"))
  none <- peg$`15m`[0, ]
  s2 <- hl_dash_peg_summary(peg$`1d`, none, peg$`1h`, "@150", as.Date("2026-03-20"))[[1L]]
  expect_identical(c(s2$finest_grain, s2$finest_start), c("1h", "2026-03-10"))
  w <- hl_dash_grain_windows(peg, "@150")
  expect_snapshot_value(w, style = "deparse")
})

test_that("a planted FAIL sorts first and a NOT RUN never reads as PASS", {
  q <- hl_dash_quality(.hdf_qr(), "@150")
  expect_identical(q$status[1:2], c("FAIL", "INDETERMINATE"))
  expect_identical(which(q$status == "NOT RUN"), 3L)
  expect_identical(tail(q$status, 1L), "PASS")
  expect_false(any(q$status[q$check == "G_NA"] == "PASS"))
  expect_setequal(unique(q$id), "@150")
  expect_snapshot(print(q[c("check", "scope", "status", "reason")], row.names = FALSE))
})

test_that("Q7's depeg day is carried with its class; a column with every value missing has share 1", {
  qr <- .hdf_qr()
  dd <- hl_dash_depeg_days(qr, c("@150", "@153"))
  expect_identical(dd$class, "real_depeg")
  expect_equal(dd$max_dev_bps, 62)
  ts <- hl_dash_trades_schema(list(data = data.frame(coin = c("@1", NA), px = c(NA_real_, NA_real_)),
                                  types = c(coin = "string", px = "double"), days = as.Date("2026-03-20")))
  sc <- hl_dash_schema(qr, ts)
  expect_equal(sc$share_missing[sc$table == "spot_trades" & sc$column == "px"], 1)
  expect_equal(sc$share_missing[sc$table == "spot_trades" & sc$column == "coin"], 0.5)
  expect_equal(sc$share_missing[sc$table == "spot_daily" & sc$column == "high"], 0.05)
  expect_setequal(unique(sc$table), HL_DASH_SCHEMA_TABLES)
  expect_snapshot(print(sc[sc$table == "spot_trades", c("table", "column", "type", "n_rows", "n_null", "share_missing")], row.names = FALSE))
})

test_that("the members are the collector's pairs that Q7 judged; the others keep Q7's reason", {
  m <- hl_dash_members(c("@150", "@153", "@152", "@9"), .hdf_qr())
  expect_identical(m$judged, c(TRUE, TRUE, FALSE, FALSE))
  expect_match(m$reason[m$id == "@152"], "not a 1:1 pair")
  expect_identical(m$status[m$id == "@9"], "no result")
  expect_equal(m$n_depeg_real[m$id == "@150"], 1)
  fail <- hl_dash_members(c("@150", "@153"), .hdf_qr(q7_status = c(`@150` = "FAIL", `@153` = "PASS")))
  expect_true(fail$judged[1])                            # FAIL is judged: its days are data errors
})

test_that("an empty pair list aborts instead of drawing an empty page", {
  js <- file.path(withr::local_tempdir(), "worker.js")
  writeLines(c("const A = 1;", "const COINS = [];"), js)
  pairs <- file.path(.hdf_root(), "scripts", "check_hl_trades_pairs.R")
  expect_snapshot(error = TRUE, hl_dash_coins(js, pairs))
  expect_snapshot(error = TRUE, hl_dash_members(character(), .hdf_qr()))
  writeLines('const COINS = ["@150", "@153"];', js)
  expect_identical(hl_dash_coins(js, pairs), c("@150", "@153"))
})

test_that("a bar with 5 trades counted and 3 collected is incomplete with 2 missing; equal is complete", {
  dir <- .hdf_folder()
  p <- .hdf_pieces(dir)
  tr <- hl_dash_trades_read(list.files(file.path(dir, "spot_trades"), "\\.parquet$", recursive = TRUE, full.names = TRUE))
  led <- hl_dash_ledger_read(list.files(file.path(dir, "spot_trades_runs"), "\\.parquet$", recursive = TRUE, full.names = TRUE))
  st <- hl_dash_bar_states(p$b15, tr$data, led, p$ids)
  at <- function(k, t) st[st$coin == k & st$t == .hdf_utc(t), ]
  inc <- at("@150", "2026-03-20 00:00:00")
  expect_identical(c(inc$state, inc$n_missing, inc$collected), c("incomplete", "2", "3"))
  expect_identical(at("@150", "2026-03-20 00:15:00")$state, "complete")
  expect_identical(at("@150", "2026-03-20 00:30:00")$state, "no trades")
  expect_identical(at("@150", "2026-03-19 10:00:00")$state, "not collected")   # before the collector covered the pair
  expect_identical(table(st$state[st$coin == "@153"])[["no trades"]] > 0L, TRUE)
  starts <- hl_dash_collection_start(led)
  expect_identical(format(starts[["@150"]]), "2026-03-19 20:00:00")
  expect_true(is.na(starts["@999"]))                       # a pair the ledger never covered has no start, never a date
  # the page's trades: the snapshot row of 2026-03-15 is before the start and is left out
  pub <- hl_dash_trades_published(tr$data, starts, p$ids)
  expect_identical(nrow(pub), 5L)
  expect_snapshot(print(st[st$coin == "@150" & st$state != "no trades" & st$state != "not collected", ], row.names = FALSE))
})

test_that("a pair the collector never covered has 'not started' as its collection start fact", {
  # The build's run id and code revision come from the environment (GITHUB_RUN_ID, GITHUB_SHA):
  # unset them so the snapshot is the same on a laptop and on GitHub Actions.
  withr::local_envvar(GITHUB_RUN_ID = NA, GITHUB_SHA = NA)
  dir <- .hdf_folder()
  qr <- .hdf_qr()
  p <- .hdf_pieces(dir)
  m <- hl_dash_members(c("@150", "@153"), qr)
  peg_1d <- hl_dash_peg(p$b1d, "1d")
  facts <- hl_dash_facts(m, qr, peg_1d, hl_dash_quality(qr, p$ids), hl_dash_depeg_days(qr, p$ids),
                         data.frame(), data.frame(state = character()),
                         hl_dash_schema(qr, hl_dash_trades_schema(list(data = data.frame(coin = "@1"), types = c(coin = "string"), days = as.Date("2026-03-20")))),
                         stats::setNames(as.POSIXct("2026-03-19 20:00:00", tz = "UTC"), "@150"),
                         list(source_revision = "abcdef0123456789", built_at = "2026-03-21 04:00"))
  expect_identical(facts$trade_collection_started__150, "2026-03-19")
  expect_identical(facts$trade_collection_started__153, "not started")
  expect_identical(facts$share_bars_complete, "no bar judged")
  expect_identical(facts$data_through, "2026-03-20")
  expect_identical(facts$quality_run_id, "52000")
  expect_snapshot_value(facts, style = "deparse")
})

test_that("a file of the wrong column type fails the validator; a changed byte fails the checksum", {
  out <- withr::local_tempdir()
  good <- list(id = "@1", grain = "1d", t = c("2026-03-01", "2026-03-02"), dev_close_bps = c(1, NA),
               dev_max_bps = c(2, NA), traded = c(TRUE, FALSE), vol_est_quote = c(5, NA), range_bps = c(1, NA))
  req <- stats::setNames(rep(list(list(a = 1)), length(HL_DASH_REQUIRED_FILES)), HL_DASH_REQUIRED_FILES)
  req[["facts.json"]] <- NULL
  files <- c(req, list(`peg_1_1d.json` = good))
  hl_dash_write(files, list(k = "v"), out)
  expect_silent(hl_dash_validate(out))
  bad <- good
  bad$dev_close_bps <- c("1", "2")
  out2 <- withr::local_tempdir()
  hl_dash_write(c(req, list(`peg_1_1d.json` = bad)), list(k = "v"), out2)
  expect_snapshot(error = TRUE, hl_dash_validate(out2))
  short <- good
  short$range_bps <- 1
  out3 <- withr::local_tempdir()
  hl_dash_write(c(req, list(`peg_1_1d.json` = short)), list(k = "v"), out3)
  expect_error(hl_dash_validate(out3), class = "hl_dash_invalid")
  cat(" ", file = file.path(out, "members.json"), append = TRUE)
  expect_error(hl_dash_validate(out), "members.json", class = "hl_dash_invalid")
  file.remove(file.path(out2, "schema.json"))
  expect_error(hl_dash_validate(out2), "schema.json", class = "hl_dash_invalid")
  expect_error(hl_dash_validate(withr::local_tempdir()), "manifest.json", class = "hl_dash_invalid")
})

test_that("a file over 5 MB sets revisit_c and is a fact, not a failure", {
  req <- stats::setNames(rep(list(list(a = 1)), length(HL_DASH_REQUIRED_FILES) - 1L),
                         setdiff(HL_DASH_REQUIRED_FILES, "facts.json"))
  out <- withr::local_tempdir()
  small <- withr::local_tempdir()
  hl_dash_write(req, list(k = "v"), small)
  expect_false(jsonlite::fromJSON(file.path(small, "facts.json"))$revisit_c)
  req[["members.json"]] <- list(pad = as.list(rep(123456.789, 600000L)))
  hl_dash_write(req, list(k = "v"), out)
  f <- jsonlite::fromJSON(file.path(out, "facts.json"))
  expect_true(f$revisit_c)
  expect_gt(f$largest_file_bytes, HL_DASH_MAX_FILE_BYTES)
  expect_silent(hl_dash_validate(out))
})

test_that("the sha256 written is the sha256 of the bytes", {
  p <- withr::local_tempfile()
  writeLines("abc", p, sep = "")
  expect_identical(.hld_sha256(p), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
})

test_that("a targets store with one error gives exit 1 naming it; a clean one 0; an empty one 3", {
  expect_identical(hl_dash_meta_gate(data.frame(name = c("a", "b"), error = c(NA, "boom")))$errored, "b")
  expect_identical(hl_dash_meta_gate(data.frame(name = c("a", "b"), error = c(NA, "boom")))$status, 1L)
  expect_identical(hl_dash_meta_gate(data.frame(name = c("a", "b"), error = c(NA_character_, NA_character_)))$status, 0L)
  expect_identical(hl_dash_meta_gate(data.frame(name = character(), error = character()))$status, 3L)
  expect_identical(hl_dash_meta_gate(NULL)$status, 3L)
  expect_identical(hl_dash_meta_gate(data.frame(name = "a", error = ""))$status, 0L)
})

test_that("every check of the quality report has help text and no other", {
  expect_setequal(names(HL_DASH_CHECK_HELP), HLQ_CHECKS$check_id)
  expect_true(all(nzchar(HL_DASH_CHECK_HELP)))
  expect_snapshot(names(hl_dash_hover()))
})

test_that("the targets validate structurally with no environment set and a store of their own", {
  script <- file.path(.hdf_root(), "R", "hl_dashboard", "_targets.R")
  withr::local_envvar(HL_DASH_IN = NA, HL_DASH_OUT = NA)
  withr::with_dir(.hdf_root(), expect_silent(targets::tar_validate(script = script, store = withr::local_tempdir())))
  nm <- withr::with_dir(.hdf_root(), targets::tar_manifest(script = script, fields = "name")$name)
  expect_true(all(c("members", "qr", "bar_states", "dashboard_files", "trades_pub") %in% nm))
})

.hdf_run <- function(args, root = .hdf_root()) {
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c(shQuote(file.path(root, "scripts", "hl_dashboard_build.R")), args),
                                  stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = out)
}

test_that("the whole pipeline builds the fixture, and deleting an input makes the build fail naming its target", {
  skip_on_cran()
  dir <- .hdf_folder()
  out <- withr::local_tempdir()
  store <- file.path(withr::local_tempdir(), "store")
  r <- .hdf_run(c("make", paste0("--in=", dir), paste0("--out=", out), paste0("--store=", store)))
  expect_identical(r$status, 0L, info = paste(tail(r$out, 15), collapse = "\n"))
  expect_silent(man <- hl_dash_validate(out))
  names_out <- vapply(man$files, function(f) f$name, "")
  expect_true(all(c("peg_150_1d.json", "peg_150_1h.json", "peg_150_15m.json", "liq_150.json",
                    "trades_150_2026-03.json", "facts.json") %in% names_out))
  facts <- jsonlite::fromJSON(file.path(out, "facts.json"))
  expect_identical(c(facts$n_pairs, facts$n_not_judged, facts$n_trades_collected), c(2L, 8L, 5L))
  expect_true(all(names_out %in% c(list.files(out))))
  s15 <- jsonlite::fromJSON(file.path(out, "peg_150_15m.json"))
  expect_true("incomplete" %in% s15$state)
  expect_snapshot(print(jsonlite::fromJSON(file.path(out, "schema.json"))[c("table", "column", "n_rows")][1:3, ], row.names = FALSE))
  expect_snapshot(print(grep("^(peg|liq|trades)_", names_out, value = TRUE, invert = TRUE)))
  # a missing input file
  file.remove(file.path(dir, "spot_hourly.parquet"))
  out2 <- withr::local_tempdir()
  r2 <- .hdf_run(c("make", paste0("--in=", dir), paste0("--out=", out2), paste0("--store=", file.path(withr::local_tempdir(), "store2"))))
  expect_identical(r2$status, 1L, info = paste(tail(r2$out, 15), collapse = "\n"))
  expect_match(paste(r2$out, collapse = "\n"), "f_spot_hourly")
})

test_that("a store inside the repository, or a missing option, is a usage error (2)", {
  dir <- .hdf_folder()
  inside <- file.path(.hdf_root(), "tests", "testthat", "_no_such_store")
  expect_identical(.hdf_run(c("make", paste0("--in=", dir), paste0("--out=", tempfile()), paste0("--store=", inside)))$status, 2L)
  expect_false(dir.exists(inside))
  expect_identical(.hdf_run(c("make", paste0("--in=", dir)))$status, 2L)
  expect_identical(.hdf_run("frobnicate")$status, 2L)
})

# ── Fixes for the review findings on PR #1301 (roborev jobs 19630, 19632, 19633, 19639, 19640) ──

test_that("a bar whose low is 80 bps under the peg keeps its sign and counts beyond the limit (H4)", {
  p <- .hdf_pieces(.hdf_folder())
  b <- p$b1d
  down <- b$coin == "@150" & b$t == as.Date("2026-03-14")
  b$low[down] <- 0.9920
  up <- b$coin == "@150" & b$t == as.Date("2026-03-15")
  b$high[up] <- 1.0030
  b$low[up] <- 0.9990
  peg <- hl_dash_peg(b, "1d")
  expect_equal(peg$dev_max_bps[peg$coin == "@150" & peg$t == as.Date("2026-03-14")], -80)   # below the peg: negative
  expect_equal(peg$dev_max_bps[peg$coin == "@150" & peg$t == as.Date("2026-03-15")], 30)    # the higher side is the worse one
  expect_equal(peg$dev_max_bps[peg$coin == "@150" & peg$t == as.Date("2026-03-10")], 62)    # unchanged upward case
  s <- hl_dash_peg_summary(peg, hl_dash_peg(p$b15, "15m"), hl_dash_peg(p$b1h, "1h"), "@150", as.Date("2026-03-20"))[[1L]]
  expect_equal(s$share_out, 0.15)     # 62, 80 up and the 80 down: three of twenty days (the 30 up is inside the limit)
})

test_that("table-level check rows of the spot tables reach the Quality rows; another market type does not (M1)", {
  tbl <- data.frame(schema_version = 1L, run_id = "52000", code_revision = strrep("a", 40),
                    judged_at = .hdf_utc("2026-03-21 03:00:00"), bars_state = "published", row_kind = "check",
                    check_id = c("GATE", "Q9", "Q9"), role = c("gate", "report", "report"),
                    scope = c("spot_15m", "spot_15m", "perp_daily"), grain = c("15m", "15m", "1d"),
                    market_type = c("spot", "spot", "derivative"), level = "table",
                    status = c("FAIL", "NOT RUN", "FAIL"), reason = c("withheld", "did not run", "a perp row"),
                    stringsAsFactors = FALSE)
  q <- hl_dash_quality(.hdf_qr(extra = tbl), "@150")
  t <- q[q$level == "table", ]
  expect_setequal(paste(t$check, t$scope, t$status), c("GATE spot_15m FAIL", "Q9 spot_15m NOT RUN"))
  expect_true(all(q$id[q$level == "table"] == ""))
  expect_false(any(q$reason == "a perp row"))
  expect_true(all(q$level[q$level != "table"] == "market"))
  expect_identical(q$status[1:2], c("FAIL", "FAIL"))      # the table-level FAIL is among the first rows, never dropped
})

test_that("a table-level summary of a check that has market rows is dropped; a table-only check row is kept (roborev 19641)", {
  tbl <- data.frame(schema_version = 1L, run_id = "52000", code_revision = strrep("a", 40),
                    judged_at = .hdf_utc("2026-03-21 03:00:00"), bars_state = "published", row_kind = "check",
                    check_id = c("Q7", "GATE"), role = c("report", "gate"),
                    scope = c("spot", "spot_15m"), grain = c("15m/1h/1d", "15m"),
                    market_type = "spot", level = "table", status = "FAIL",
                    reason = c("worst across markets", "withheld"), stringsAsFactors = FALSE)
  qr <- .hdf_qr(extra = tbl, q7_status = c(`@150` = "FAIL", `@153` = "PASS"))
  b <- hl_dash_quality(qr, "@153")
  expect_false(any(b$level == "table" & b$check == "Q7"))
  expect_false(any(b$reason == "worst across markets"))
  expect_false(any(b$status[b$level == "market" & b$check == "Q7"] == "FAIL"))
  expect_true(any(b$level == "table" & b$check == "GATE"))
})

test_that("a series, a trade month and a liquidity file of ONE element are written as arrays, not scalars (M2)", {
  p <- .hdf_pieces(.hdf_folder())
  arr <- function(x) is.list(x) && length(x) == 1L
  one <- p$b1d[p$b1d$coin == "@150" & p$b1d$t == as.Date("2026-03-10"), ]
  s <- jsonlite::fromJSON(hl_dash_json(hl_dash_series(hl_dash_peg(one, "1d"), "@150", "1d")), simplifyVector = FALSE)
  for (k in c("t", "dev_close_bps", "dev_max_bps", "traded", "vol_est_quote", "range_bps")) expect_true(arr(s[[k]]), info = k)
  one15 <- hl_dash_peg(p$b15[p$b15$coin == "@150" & p$b15$t == .hdf_utc("2026-03-20 00:00:00"), ], "15m")
  st <- data.frame(coin = "@150", t = .hdf_utc("2026-03-20 00:00:00"), n_trades = 5, collected = 3L, n_missing = 2, state = "incomplete")
  s15 <- jsonlite::fromJSON(hl_dash_json(hl_dash_series(one15, "@150", "15m", st)), simplifyVector = FALSE)
  for (k in c("t", "n_trades", "collected", "n_missing", "state")) expect_true(arr(s15[[k]]), info = k)
  d <- data.frame(coin = "@150", time = 1.7e12, tid = 12345678901234, px = 1, sz = 2, side = "B")
  tr <- jsonlite::fromJSON(hl_dash_json(hl_dash_trades_file(d, "@150", "2026-03")), simplifyVector = FALSE)
  for (k in c("time", "tid", "px", "sz", "side")) expect_true(arr(tr[[k]]), info = k)
  expect_identical(tr$id, "@150")                              # the scalars stay scalars
  liq <- jsonlite::fromJSON(hl_dash_json(hl_dash_liquidity(hl_dash_peg(p$b15, "15m"), "@150")), simplifyVector = FALSE)
  expect_true(length(liq$t) > 1L || arr(liq$t))
  day <- hl_dash_peg(p$b15[p$b15$coin == "@150" & as.Date(p$b15$t) == as.Date("2026-03-20"), ], "15m")
  l1 <- jsonlite::fromJSON(hl_dash_json(hl_dash_liquidity(day, "@150")), simplifyVector = FALSE)
  for (k in c("t", "med", "p90", "n")) expect_true(arr(l1[[k]]), info = k)
})

test_that("the manifest counts the trades of a trade file, not its fields (M3)", {
  req <- stats::setNames(rep(list(list(a = 1)), length(HL_DASH_REQUIRED_FILES) - 1L), setdiff(HL_DASH_REQUIRED_FILES, "facts.json"))
  d <- data.frame(coin = "@150", time = 1.7e12 + (1:3), tid = c(1, 2, 3), px = 1, sz = 2, side = "B")
  out <- withr::local_tempdir()
  hl_dash_write(c(req, list(`trades_150_2026-03.json` = hl_dash_trades_file(d, "@150", "2026-03"))), list(k = "v"), out)
  man <- jsonlite::fromJSON(file.path(out, "manifest.json"), simplifyVector = FALSE)
  rows <- stats::setNames(vapply(man$files, function(f) as.numeric(f$rows), 0), vapply(man$files, function(f) f$name, ""))
  expect_identical(rows[["trades_150_2026-03.json"]], 3)
})

.hdf_small_in <- function(base) {
  src <- .hdf_folder()
  dir.create(base, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(src, full.names = TRUE), base, recursive = TRUE)
  invisible(base)
}

test_that("relative --in, --out and --store all resolve against the caller's folder, never the repository root (M4)", {
  skip_on_cran()
  work <- withr::local_tempdir()
  .hdf_small_in(file.path(work, "in"))
  leak <- file.path(.hdf_root(), c("out_m4", "store_m4"))
  withr::defer(unlink(c(leak, file.path(.hdf_root(), "_store_m4_inside")), recursive = TRUE))   # what a broken script would have left
  r <- withr::with_dir(work, .hdf_run(c("make", "--in=in", "--out=out_m4", "--store=store_m4")))
  expect_identical(r$status, 0L, info = paste(tail(r$out, 10), collapse = "\n"))
  expect_true(file.exists(file.path(work, "out_m4", "manifest.json")))
  expect_true(dir.exists(file.path(work, "store_m4")))
  expect_false(any(file.exists(leak)))
  # a relative store that lands inside the repository is refused too
  inside <- file.path(.hdf_root(), "tests", "_store_m4_inside")
  withr::defer(unlink(inside, recursive = TRUE))
  r2 <- withr::with_dir(file.path(.hdf_root(), "tests"), .hdf_run(c("make", paste0("--in=", file.path(work, "in")), paste0("--out=", file.path(work, "o2")), "--store=_store_m4_inside")))
  expect_identical(r2$status, 2L, info = paste(tail(r2$out, 5), collapse = "\n"))
  expect_false(dir.exists(inside))
})

test_that("a store that already holds a build is refused (exit 2): a changed --in must not be ignored (M5)", {
  skip_on_cran()
  work <- withr::local_tempdir()
  .hdf_small_in(file.path(work, "in"))
  store <- file.path(work, "store")
  a <- .hdf_run(c("make", paste0("--in=", file.path(work, "in")), paste0("--out=", file.path(work, "o1")), paste0("--store=", store)))
  expect_identical(a$status, 0L, info = paste(tail(a$out, 10), collapse = "\n"))
  b <- .hdf_run(c("make", paste0("--in=", file.path(work, "in")), paste0("--out=", file.path(work, "o2")), paste0("--store=", store)))
  expect_identical(b$status, 2L, info = paste(tail(b$out, 10), collapse = "\n"))
  expect_match(paste(b$out, collapse = " "), "new or empty")
  expect_false(dir.exists(file.path(work, "o2")))
  empty <- file.path(work, "empty_store")
  dir.create(empty)
  expect_identical(.hdf_run(c("make", paste0("--in=", file.path(work, "in")), paste0("--out=", file.path(work, "o3")), paste0("--store=", empty)))$status, 0L)
})
