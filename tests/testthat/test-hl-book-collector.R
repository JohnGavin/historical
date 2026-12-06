testthat::local_edition(3)

# The order-book Worker (cloudflare/hl-book-collector/worker.js) is JavaScript, so its tests
# are node's own (tests/hl_book_collector/worker.test.mjs). This file runs them from the R
# suite so one command (scripts/verify.sh) covers them. They use no network: `fetch` and the
# D1 binding are stubs fed with recorded replies. Node comes from the dev shell (flake.nix).
# Without it the test is SKIPPED with a message, never passed.

test_that("the order-book Worker's node tests pass (budget arithmetic, cap, fallback, framing, failures, README hash)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  test_file <- here::here("tests", "hl_book_collector", "worker.test.mjs")
  expect_true(file.exists(test_file))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_file)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  expect_match(paste(out, collapse = "\n"), "pass 15", fixed = TRUE)   # all 15 ran, none cancelled
  expect_match(paste(out, collapse = "\n"), "fail 0", fixed = TRUE)
})

# The Cloudflare D1 web console joins pasted lines into one line, so a `--` comment swallows
# the SQL after it ("No SQL statements detected"). schema.sql must use /* ... */ comments only.
test_that("the order-book schema.sql can be pasted whole into the D1 console (no -- comments)", {
  f <- here::here("cloudflare", "hl-book-collector", "schema.sql")
  expect_true(file.exists(f))
  sql <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_false(grepl("--", sql, fixed = TRUE))
  expect_match(sql, "CREATE TABLE IF NOT EXISTS runs", fixed = TRUE)
  expect_match(sql, "CREATE TABLE IF NOT EXISTS trade_set", fixed = TRUE)
})
