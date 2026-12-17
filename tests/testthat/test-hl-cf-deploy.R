testthat::local_edition(3)

# The Worker deploy script (scripts/cf_worker_deploy.sh) is bash and its tests are node's own
# (tests/hl_cf_deploy/deploy.test.mjs, against a fake Cloudflare API on localhost). This file
# runs them from the R suite so scripts/verify.sh covers them, and checks the workflow text.
# Without node or jq the node test is SKIPPED with a message, never passed.

# node_summary(), node_ok() and expect_node_summary() are in helper-node-summary.R.
test_that("the node summary parser reads the counts and rejects a failing, empty or missing summary", {
  ok <- c("ℹ tests 22", "ℹ pass 22", "ℹ fail 0")
  expect_equal(node_summary(ok), c(pass = 22L, fail = 0L))
  expect_true(node_ok(ok))
  expect_false(node_ok(c("ℹ pass 21", "ℹ fail 1")))   # a failing run is rejected
  expect_false(node_ok(c("ℹ pass 0", "ℹ fail 0")))    # an empty run is rejected
  expect_false(node_ok("no summary here"))                      # a missing summary is rejected
})

test_that("the deploy script's node tests pass (guard, skip-when-equal, restore, liveness, no leaks)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  testthat::skip_if(!nzchar(Sys.which("jq")), "jq is not on PATH")
  test_file <- here::here("tests", "hl_cf_deploy", "deploy.test.mjs")
  expect_true(file.exists(test_file))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_file)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  expect_node_summary(out)
})

test_that("the deploy, create and health scripts parse as bash", {
  skip_if(!nzchar(Sys.which("bash")))
  for (s in c("cf_worker_deploy.sh", "cf_worker_create.sh", "cf_hl_trades_health.sh", "cf_hl_trades_lib.sh")) {
    f <- here::here("scripts", s)
    expect_true(file.exists(f))
    expect_equal(system2("bash", c("-n", shQuote(f))), 0L, info = s)
  }
})

test_that("the create script's node tests pass (create-if-absent, never overwrites, liveness, health)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  testthat::skip_if(!nzchar(Sys.which("jq")), "jq is not on PATH")
  test_file <- here::here("tests", "hl_cf_create", "create.test.mjs")
  expect_true(file.exists(test_file))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_file)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  expect_node_summary(out)
})

wf_path <- here::here(".github", "workflows", "cloudflare-workers.yml")
wf <- readLines(wf_path, warn = FALSE)
wf_code <- wf[!grepl("^\\s*#", wf)]

test_that("the workflow never uses pull_request_target and holds read-only permissions", {
  expect_false(any(grepl("pull_request_target", wf_code, fixed = TRUE)))
  expect_true(any(grepl("^permissions:\\s*$", wf_code)))
  expect_true(any(grepl("^\\s+contents: read$", wf_code)))
  expect_false(any(grepl("contents: write", wf_code, fixed = TRUE)))
})

test_that("every action is pinned by a full commit SHA", {
  uses <- sub("^\\s*(- )?uses:\\s*", "", grep("^\\s*(- )?uses:", wf_code, value = TRUE))
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("the deploy needs the tests, a pull request runs no secret, and wrangler is not used", {
  expect_true(any(grepl("^\\s+needs: test$", wf_code)))
  expect_false(any(grepl("wrangler", wf_code, ignore.case = TRUE)))
  # the cloudflare job is skipped for a pull request
  expect_true(any(grepl("github.event_name != 'pull_request'", wf_code, fixed = TRUE)))
  expect_true(any(grepl("retention-days: 7", wf_code, fixed = TRUE)))
  expect_true(any(grepl("^concurrency:", wf_code)))
  expect_true(any(grepl("cancel-in-progress: false", wf_code, fixed = TRUE)))
  expect_true(any(grepl("fetch-depth: 0", wf_code, fixed = TRUE)))   # the guard reads git history
})

test_that("the workflow has no account id, database id, host name or e-mail", {
  no_pins <- wf_code[!grepl("uses:", wf_code, fixed = TRUE)]   # a pinned action is a 40-hex commit SHA
  expect_false(any(grepl("workers\\.dev|@[A-Za-z0-9.-]+\\.[a-z]{2,}$|[0-9a-f]{32}", no_pins)))
})

test_that("the secrets used are the existing ones, and a missing one is exit 3", {
  txt <- paste(wf_code, collapse = "\n")
  for (s in c("CF_D1_ACCOUNT_ID", "CF_D1_API_TOKEN", "CF_D1_DATABASE_ID", "CF_ACCOUNT_ID", "CF_API_TOKEN", "CF_KV_NAMESPACE_ID")) {
    expect_match(txt, paste0("secrets.", s), fixed = TRUE)
  }
  expect_match(txt, "exit 3", fixed = TRUE)
})

test_that("the verdict takes both Worker codes into the worst-code loop", {
  expect_true(any(grepl("BOOK: \\$\\{\\{ steps\\.book\\.outputs\\.code \\}\\}", wf_code)))
  expect_true(any(grepl("CTX: \\$\\{\\{ steps\\.ctx\\.outputs\\.code \\}\\}", wf_code)))
  expect_true(any(grepl("TRADES: \\$\\{\\{ steps\\.trades\\.outputs\\.code \\}\\}", wf_code)))
  expect_true(any(grepl('for c in "\\$\\{BOOK:-3\\}" "\\$\\{CTX:-3\\}" "\\$\\{TRADES:-3\\}"', wf_code)))
})

test_that("in deploy mode the trade collector is created before it is deployed", {
  create <- grep("bash scripts/cf_worker_create\\.sh\\s*$", wf_code)
  deploy <- grep("cf_worker_deploy.sh --worker trades --mode deploy", wf_code, fixed = TRUE)
  prove <- grep("bash scripts/cf_worker_create.sh --prove", wf_code, fixed = TRUE)
  expect_length(create, 1L)
  expect_length(deploy, 1L)
  expect_length(prove, 1L)
  expect_lt(create, deploy)
  expect_lt(deploy, prove)
  expect_length(grep("bash scripts/cf_hl_trades_health.sh", wf_code, fixed = TRUE), 1L)
})
