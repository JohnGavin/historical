# Tests for the mechanism / counterparty / kill-criterion admission gate and
# the v2 admission seal (#587). Planted faults first: every fault below MUST
# abort (or fail verification); the positive controls prove the gate is not
# simply rejecting everything.
#
#   1. Missing / empty / NA counterparty, kill criterion, mechanism abort
#   2. Mechanism must end with a [doi:..] / [#nnn] / [wiki:..] token
#   3. Returns-based kill criteria are rejected (underperformance-prior)
#   4. C1: a mechanism_status other than "untested" needs a falsification run
#   5. Seal v2: editing a sealed field breaks verification; v1 rows unchanged
#   6. Exported validators

testthat::local_edition(3)

.ag_dir <- function() {
  tf <- tempfile("rlog-gate-")
  dir.create(tf)
  tf
}

.ag_mech <- "Risk-limited funds cut exposure after volatility spikes, leaving a drift [#587]"
.ag_cpty <- "Risk-limited funds forced to cut exposure regardless of price"
.ag_kill <- "the VIX closes above 35 on five consecutive trading days"

.ag_prereg <- function(base_dir, strategy = "gate_strat", ...) {
  args <- list(
    strategy       = strategy,
    hypothesis     = "Gate test hypothesis",
    reviewer       = "tester",
    mechanism      = .ag_mech,
    counterparty   = .ag_cpty,
    kill_criterion = .ag_kill,
    base_dir       = base_dir
  )
  over <- list(...)
  args[names(over)] <- over
  do.call(hd_admission_preregister, args)
}

# Fixture registry with one strategy and runs tagged by pipeline_version.
.ag_registry <- function(strategy = "gate_strat") {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  tmp <- tempfile(fileext = ".duckdb")
  hd_registry_init(tmp)
  con <- hd_registry_open(tmp, read_only = FALSE)
  hd_strategy_upsert(con, tibble::tibble(
    strategy_id = strategy, short_name = "G", long_name = "Gate strategy"
  ))
  hd_strategy_upsert(con, tibble::tibble(
    strategy_id = "other_strat", short_name = "O", long_name = "Other strategy"
  ))
  list(con = con, tmp = tmp)
}

# ---- 1. required fields ------------------------------------------------------

test_that("empty or NA counterparty aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, counterparty = ""), "counterparty")
  expect_error(.ag_prereg(d, counterparty = NA_character_), "counterparty")
  expect_error(.ag_prereg(d, counterparty = "   "), "counterparty")
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("empty or NA kill criterion aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, kill_criterion = NA_character_), "kill_criterion")
  expect_error(.ag_prereg(d, kill_criterion = ""), "kill_criterion")
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("a missing mechanism aborts", {
  d <- .ag_dir()
  expect_error(
    hd_admission_preregister(
      strategy = "s", hypothesis = "h", reviewer = "tester",
      counterparty = .ag_cpty, kill_criterion = .ag_kill, base_dir = d
    ),
    "mechanism"
  )
  expect_error(.ag_prereg(d, mechanism = NA_character_), "mechanism")
  expect_error(.ag_prereg(d, mechanism = ""), "mechanism")
})

# ---- 2. mechanism source token ----------------------------------------------

test_that("a mechanism with no [doi:]/[#nnn]/[wiki:] token aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, mechanism = "Funds de-risk after spikes"),
               "source token")
  expect_error(.ag_prereg(d, mechanism = "Funds de-risk after spikes [see above]"),
               "source token")
  # token must END the line
  expect_error(.ag_prereg(d, mechanism = "Funds de-risk [#587] after spikes"),
               "source token")
  # one line only
  expect_error(.ag_prereg(d, mechanism = "Line one\nLine two [#587]"),
               "source token")
})

test_that("each accepted token form passes", {
  d <- .ag_dir()
  expect_no_error(.ag_prereg(d, "tok_a", mechanism = "Mechanism one [doi:10.1000/xyz123]"))
  expect_no_error(.ag_prereg(d, "tok_b", mechanism = "Mechanism two [#587]"))
  expect_no_error(.ag_prereg(d, "tok_c", mechanism = "Mechanism three [wiki:swedroe-evidence-investing]"))
})

# ---- 3. kill criterion regex -------------------------------------------------

test_that("returns-based kill criteria are rejected and cite underperformance-prior", {
  d <- .ag_dir()
  bad <- c("underperforms SPY", "Sharpe < 0", "drawdown > 30%", "3 years of losses",
           "UNDERPERFORMS the benchmark", "1 year of losses")
  for (k in bad) {
    expect_error(.ag_prereg(d, kill_criterion = k), "underperformance-prior",
                 info = k)
  }
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("positive control: an observable trigger passes and round-trips", {
  d <- .ag_dir()
  u <- .ag_prereg(d)
  expect_type(u, "character")
  tbl <- hd_admission_read(base_dir = d)
  expect_equal(tbl$kill_criterion[[1]], .ag_kill)
  expect_equal(tbl$mechanism_status[[1]], "untested")
})

# ---- 4. C1: mechanism_status needs a falsification run -----------------------

test_that("a non-untested status with no run aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, mechanism_status = "confirmed"), "falsification")
  reg <- .ag_registry()
  withr::defer(DBI::dbDisconnect(reg$con, shutdown = TRUE))
  withr::defer(unlink(reg$tmp))
  # a run id is not enough without a connection to resolve it
  expect_error(
    .ag_prereg(d, mechanism_status = "confirmed", falsification_run_id = "abc"),
    "falsification"
  )
  # an id that resolves to nothing
  expect_error(
    .ag_prereg(d, mechanism_status = "weakening", falsification_run_id = "no-such-run",
               con = reg$con),
    "falsification"
  )
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("C1 rejects a phase1 run and a falsification run of another strategy", {
  d <- .ag_dir()
  reg <- .ag_registry()
  withr::defer(DBI::dbDisconnect(reg$con, shutdown = TRUE))
  withr::defer(unlink(reg$tmp))
  phase1 <- hd_run_record(reg$con, "gate_strat", pipeline_version = "phase1",
                          git_sha = "deadbeef")
  other  <- hd_run_record(reg$con, "other_strat", pipeline_version = "falsification",
                          git_sha = "deadbeef")
  expect_error(
    .ag_prereg(d, mechanism_status = "confirmed", falsification_run_id = phase1,
               con = reg$con),
    "falsification"
  )
  expect_error(
    .ag_prereg(d, mechanism_status = "falsified", falsification_run_id = other,
               con = reg$con),
    "falsification"
  )
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("positive control: a falsification run of the same strategy is accepted", {
  d <- .ag_dir()
  reg <- .ag_registry()
  withr::defer(DBI::dbDisconnect(reg$con, shutdown = TRUE))
  withr::defer(unlink(reg$tmp))
  good <- hd_run_record(reg$con, "gate_strat", pipeline_version = "falsification",
                        git_sha = "deadbeef")
  expect_no_error(
    .ag_prereg(d, mechanism_status = "weakening", falsification_run_id = good,
               con = reg$con)
  )
  tbl <- hd_admission_read(base_dir = d)
  expect_equal(tbl$mechanism_status[[1]], "weakening")
  expect_equal(tbl$falsification_run_id[[1]], good)
})

test_that("an unknown mechanism_status aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, mechanism_status = "probably-fine"))
})

# ---- 5. seal v2 --------------------------------------------------------------

.ag_raw <- function(d) hd_rlog_query("hypotheses", base_dir = d)

# Edit one field inside extra_json (what a tamperer with file access would do).
.ag_tamper <- function(rows, field, value) {
  x <- jsonlite::fromJSON(rows$extra_json[[1]], simplifyVector = FALSE)
  x[[field]] <- value
  rows$extra_json[[1]] <- as.character(jsonlite::toJSON(
    x, auto_unbox = TRUE, null = "null", na = "null", digits = NA
  ))
  rows
}

test_that("new admission rows carry seal_method sha256-v2-admission and verify", {
  d <- .ag_dir()
  .ag_prereg(d, combination_rule = "equal weight, monthly rebalance",
             expected = list(incr_sharpe = 0.08, target_regime = "all-weather"),
             expected_sharpe = 0.6)
  rows <- .ag_raw(d)
  expect_equal(rows$seal_method[[1]], "sha256-v2-admission")
  v <- hd_rlog_seal_verify(rows)
  expect_true(v$ok[[1]])
})

test_that("editing a sealed kill_criterion fails verification", {
  d <- .ag_dir()
  .ag_prereg(d)
  rows <- .ag_tamper(.ag_raw(d), "kill_criterion", "never; keep it running")
  expect_error(hd_rlog_seal_verify(rows, strict = TRUE), "no longer match")
})

test_that("editing a sealed combination_rule fails verification", {
  d <- .ag_dir()
  .ag_prereg(d, combination_rule = "equal weight")
  rows <- .ag_tamper(.ag_raw(d), "combination_rule", "top decile only")
  expect_error(hd_rlog_seal_verify(rows, strict = TRUE), "no longer match")
})

test_that("editing counterparty, mechanism or a pre-registered expectation fails verification", {
  d <- .ag_dir()
  .ag_prereg(d, expected = list(incr_sharpe = 0.08), expected_sharpe = 0.6)
  rows <- .ag_raw(d)
  expect_error(hd_rlog_seal_verify(.ag_tamper(rows, "counterparty", "a bank"),
                                   strict = TRUE), "no longer match")
  expect_error(hd_rlog_seal_verify(.ag_tamper(rows, "mechanism", "luck [#1]"),
                                   strict = TRUE), "no longer match")
  expect_error(hd_rlog_seal_verify(.ag_tamper(rows, "expected_sharpe", 2.5),
                                   strict = TRUE), "no longer match")
  expect_error(hd_rlog_seal_verify(.ag_tamper(rows, "expected_incr_sharpe", 0.5),
                                   strict = TRUE), "no longer match")
})

test_that("mechanism_status is NOT hashed: it can move without breaking the seal", {
  d <- .ag_dir()
  .ag_prereg(d)
  rows <- .ag_tamper(.ag_raw(d), "mechanism_status", "weakening")
  expect_true(hd_rlog_seal_verify(rows, strict = TRUE)$ok[[1]])
})

test_that("positive control: a v1 row still verifies, and v1 ignores extra_json", {
  rows <- tibble::tibble(
    uuid = hd_rlog_uuid(), economic_claim = "claim", dependent_var = "dv",
    predictor = "p", sample_spec = "s", null_hypothesis = "null",
    status = "proposed", extra_json = '{"kill_criterion":"orig"}'
  )
  sealed <- hd_rlog_seal(rows)
  expect_equal(sealed$seal_method[[1]], "sha256-v1")
  expect_true(hd_rlog_seal_verify(sealed, strict = TRUE)$ok[[1]])
  # v1 covers six fields only: an extra_json edit is invisible to it (that is
  # the gap v2 closes), so it must still verify.
  sealed$extra_json <- '{"kill_criterion":"edited"}'
  expect_true(hd_rlog_seal_verify(sealed, strict = TRUE)$ok[[1]])
  # ... and an edit to a v1 field is still caught.
  sealed$economic_claim <- "reworded"
  expect_error(hd_rlog_seal_verify(sealed, strict = TRUE), "no longer match")
})

test_that("a legacy row with NA seal_method verifies as v1", {
  rows <- tibble::tibble(
    uuid = hd_rlog_uuid(), economic_claim = "claim", dependent_var = "dv",
    predictor = "p", sample_spec = "s", null_hypothesis = "null"
  )
  sealed <- hd_rlog_seal(rows)
  sealed$seal_method <- NA_character_
  expect_true(hd_rlog_seal_verify(sealed, strict = TRUE)$ok[[1]])
})

# ---- 6. exported validators --------------------------------------------------

test_that("validators agree with the writer", {
  expect_true(hd_admission_kill_ok("the VIX closes above 35 on five consecutive trading days"))
  expect_identical(hd_admission_kill_ok(c("Sharpe < 0", NA, "")), c(FALSE, FALSE, FALSE))
  expect_true(hd_admission_mechanism_ok("x [doi:10.1/abc]"))
  expect_identical(hd_admission_mechanism_ok(c("x", NA, "x [#1]\ny")), c(FALSE, FALSE, FALSE))
  runs <- tibble::tibble(run_uuid = c("r1", "r2"),
                         strategy_id = c("s", "s"),
                         pipeline_version = c("falsification", "phase1"))
  expect_true(hd_admission_c1_ok("untested", NA, "s", runs))
  expect_true(hd_admission_c1_ok("confirmed", "r1", "s", runs))
  expect_false(hd_admission_c1_ok("confirmed", "r2", "s", runs))
  expect_false(hd_admission_c1_ok("confirmed", "r1", "t", runs))
  expect_false(hd_admission_c1_ok("confirmed", NA, "s", runs))
})

# ---- 7. review round 1: input hygiene ---------------------------------------

test_that("a nested sealed field fails verification instead of crashing", {
  d <- .ag_dir()
  .ag_prereg(d)
  rows <- .ag_tamper(.ag_raw(d), "counterparty", list(a = list(1, 2)))
  expect_error(hd_rlog_seal_verify(rows, strict = TRUE), "no longer match")
  rows2 <- .ag_tamper(.ag_raw(d), "kill_criterion", list("x", "y"))
  expect_error(hd_rlog_seal_verify(rows2, strict = TRUE), "no longer match")
})

test_that("a line break in counterparty, kill_criterion or combination_rule aborts", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, counterparty = "a\nb"), "counterparty")
  expect_error(.ag_prereg(d, kill_criterion = "the VIX closes\nabove 35"),
               "kill_criterion")
  expect_error(.ag_prereg(d, combination_rule = "equal\r\nweight"),
               "combination_rule")
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("a vector combination_rule aborts with a clear message", {
  d <- .ag_dir()
  expect_error(.ag_prereg(d, combination_rule = c("a", "b")),
               "must be NA or a non-empty character string")
  expect_error(.ag_prereg(d, combination_rule = c(NA_character_, NA_character_)),
               "must be NA or a non-empty character string")
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})

test_that("a connection without bt.run gives a clear error", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- .ag_dir()
  expect_error(
    .ag_prereg(d, mechanism_status = "confirmed",
               falsification_run_id = "r1", con = con),
    "has no .*bt\\.run.* table"
  )
  expect_equal(nrow(hd_admission_read(base_dir = d)), 0L)
})
