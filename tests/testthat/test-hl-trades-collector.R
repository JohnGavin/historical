testthat::local_edition(3)

# The stablecoin trade Worker (cloudflare/hl-trades-collector/worker.js) is JavaScript, so its
# tests are node's own (tests/hl_trades_collector/worker.test.mjs: a fake websocket and D1, no
# network). This file runs them from the R suite so scripts/verify.sh covers them. Without node
# the test is SKIPPED with a message, never passed.

test_that("the trade collector Worker's node tests pass (framing, reconnects, failures, budget, README hash)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  test_file <- here::here("tests", "hl_trades_collector", "worker.test.mjs")
  expect_true(file.exists(test_file))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_file)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  expect_node_summary(out)
})

test_that("the trade collector's schema.sql can be pasted whole into the D1 console (no -- comments)", {
  sql <- paste(readLines(here::here("cloudflare", "hl-trades-collector", "schema.sql"), warn = FALSE), collapse = "\n")
  expect_false(grepl("--", sql, fixed = TRUE))
  expect_match(sql, "CREATE TABLE IF NOT EXISTS chunks", fixed = TRUE)
})

test_that("the pairs are written down in worker.js only", {
  files <- c(
    list.files(here::here("scripts"), pattern = "(hl_trades|cf_)", full.names = TRUE),
    here::here(".github", "workflows", c("cloudflare-workers.yml", "hl-trades-check.yml"))
  )
  text <- paste(unlist(lapply(files, readLines, warn = FALSE)), collapse = "\n")
  worker <- paste(readLines(here::here("cloudflare", "hl-trades-collector", "worker.js"), warn = FALSE), collapse = "\n")
  pairs <- regmatches(worker, gregexpr("\"@[0-9]+\"", worker))[[1]]
  # the comment above COINS names @259 without quotes, so only the list itself is counted
  expect_length(pairs, 10L)
  # @166 is also the gate's own live-push pair (HL_TCOV_GATE_COIN), the one named exception
  for (p in setdiff(gsub("\"", "", pairs), "@166")) expect_false(grepl(p, text, fixed = TRUE), info = p)
})

test_that("the coverage workflow runs daily and by hand, read-only, pinned, returning the script's code", {
  wf <- readLines(here::here(".github", "workflows", "hl-trades-check.yml"), warn = FALSE)
  code <- wf[!grepl("^\\s*#", wf)]
  txt <- paste(code, collapse = "\n")
  expect_match(txt, "workflow_dispatch:", fixed = TRUE)
  expect_false(any(grepl("^\\s+(push|pull_request|pull_request_target):", code)))
  expect_match(txt, "schedule:\n    - cron: '[0-9]+ [0-9]+ \\* \\* \\*'")
  # a scheduled run has no input, and must not be red before anything is deployed
  expect_match(txt, "inputs.hours || '24'", fixed = TRUE)
  expect_match(txt, "\"$EVENT\" = \"schedule\"", fixed = TRUE)
  expect_match(txt, "--if-deployed", fixed = TRUE)
  expect_match(txt, "contents: read", fixed = TRUE)
  expect_false(grepl("HF_TOKEN", txt, fixed = TRUE))
  uses <- sub("^\\s*(- )?uses:\\s*", "", grep("^\\s*(- )?uses:", code, value = TRUE))
  expect_true(length(uses) > 0L && all(grepl("@[0-9a-f]{40}( #.*)?$", uses)))
  expect_match(txt, "Rscript scripts/check_hl_trades_coverage.R \"${args[@]}\"", fixed = TRUE)
})
