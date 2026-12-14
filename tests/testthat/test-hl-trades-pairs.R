testthat::local_edition(3)

# The weekly pair check (scripts/check_hl_trades_pairs.R, #1167): the pairs listed in
# worker.js against spotMeta and the mid prices. Synthetic replies: no network.

for (p in c("jsonlite", "cli")) testthat::skip_if_not_installed(p)
tp <- new.env()
sys.source(here::here("scripts", "check_hl_trades_pairs.R"), envir = tp)

# tokens 0 = USDC (the quote); `pairs` is a named character vector: pair id = base token name
meta_of <- function(pairs) {
  bases <- unname(pairs)
  list(
    tokens = c(
      list(list(name = "USDC", index = 0)),
      lapply(seq_along(bases), function(i) list(name = bases[i], index = i))
    ),
    universe = lapply(seq_along(pairs), function(i) list(name = names(pairs)[i], tokens = list(i, 0)))
  )
}

LISTED <- c("@1" = "USDT0", "@2" = "FEUSD")
run <- function(pairs, mids, coins = names(LISTED)) tp$hl_pairs_check(coins, meta_of(pairs), mids)

test_that("the listed pairs and nothing new is a pass", {
  res <- run(c(LISTED, "@3" = "HYPE"), list("@1" = "1.0", "@2" = "0.999", "@3" = "30"))
  expect_equal(res$status, 0L)
  expect_length(res$fail, 0L)
  expect_length(res$flagged, 0L)
})

test_that("a new stablecoin-named pair, or a listed pair that is gone, is a FAIL", {
  new <- run(c(LISTED, "@3" = "USDXYZ"), list("@3" = "0.5"))
  expect_equal(new$status, 1L)
  expect_match(new$fail, "@3 (USDXYZ)", fixed = TRUE)
  named <- run(c(LISTED, "@4" = "DAI"), list("@4" = "1.0"))
  expect_equal(named$status, 1L)
  gone <- run(c("@1" = "USDT0"), list("@1" = "1.0"))
  expect_equal(gone$status, 1L)
  expect_match(gone$fail, "@2", fixed = TRUE)
})

test_that("an unlisted pair with a mid within 2% of 1.0 is flagged, not failed", {
  res <- run(c(LISTED, "@3" = "PEG", "@4" = "FAR"), list("@3" = "1.015", "@4" = "1.03"))
  expect_equal(res$status, 0L)
  expect_match(res$flagged, "@3 (PEG) mid 1.015", fixed = TRUE)
  expect_length(res$flagged, 1L)
})

test_that("an uncollected CASH pair is a FAIL: CASH is on the stablecoin name list", {
  res <- run(c(LISTED, "@3" = "CASH"), list("@3" = "1.0"))
  expect_equal(res$status, 1L)
  expect_match(res$fail, "@3 (CASH)", fixed = TRUE)
})

test_that("the pairs are read from worker.js", {
  coins <- tp$hl_pairs_listed(here::here("cloudflare", "hl-trades-collector", "worker.js"))
  expect_length(coins, 10L)
  expect_true("@166" %in% coins)
  expect_true("@259" %in% coins)
})

test_that("unreadable spotMeta or mids could not decide (exit 3); usage is 2", {
  quietly <- function(...) {
    code <- NULL
    utils::capture.output(suppressMessages(code <- tp$.tpairs_main(...)))
    code
  }
  good <- meta_of(LISTED)
  client <- function(meta = good, mids = list("@1" = "1")) list(meta = function() meta, mids = function() mids)
  coins <- names(LISTED)
  expect_equal(quietly(character(), client = client(), coins = coins), 0L)
  for (broken in list(list(), list(error = "rate limited"), list(tokens = list(), universe = list()))) {
    expect_equal(quietly(character(), client = client(meta = broken), coins = coins), 3L)
  }
  expect_equal(quietly(character(), client = client(mids = list()), coins = coins), 3L)
  down <- client()
  down$meta <- function() stop("HTTP 500")
  expect_equal(quietly(character(), client = down, coins = coins), 3L)
  expect_equal(quietly("--x", client = client(), coins = coins), 2L)
})

test_that("the pair check runs weekly in a read-only, pinned workflow", {
  wf <- readLines(here::here(".github", "workflows", "hl-trades-pairs.yml"), warn = FALSE)
  code <- wf[!grepl("^\\s*#", wf)]
  txt <- paste(code, collapse = "\n")
  expect_match(txt, "cron: '[0-9]+ [0-9]+ \\* \\* [0-6]'")
  expect_match(txt, "contents: read", fixed = TRUE)
  expect_false(grepl("secrets.", txt, fixed = TRUE))
  uses <- sub("^\\s*(- )?uses:\\s*", "", grep("^\\s*(- )?uses:", code, value = TRUE))
  expect_true(length(uses) > 0L && all(grepl("@[0-9a-f]{40}( #.*)?$", uses)))
  expect_match(txt, "Rscript scripts/check_hl_trades_pairs.R", fixed = TRUE)
})
