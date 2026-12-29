# Tests for the backtest registry bootstrap helpers (#347 PR 1/4)

test_that("hd_registry_path returns a sensible default path", {
  withr::local_envvar(HD_REGISTRY_PATH = "")
  p <- hd_registry_path()
  expect_type(p, "character")
  expect_match(p, "registry\\.duckdb$")
})

test_that("HD_REGISTRY_PATH env var overrides default", {
  withr::local_envvar(HD_REGISTRY_PATH = "/tmp/override.duckdb")
  expect_equal(hd_registry_path(), "/tmp/override.duckdb")
})

test_that("hd_registry_init creates a DuckDB file with all bt and art tables", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")

  tmp <- tempfile(fileext = ".duckdb")
  withr::defer(if (file.exists(tmp)) unlink(tmp))

  hd_registry_init(tmp)

  expect_true(file.exists(tmp))

  con <- hd_registry_open(tmp, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))

  # Both schemas exist: a known table is reachable in each. (DBI has no call
  # that lists schemas, so this is checked through their tables.)
  expect_true(.hd_registry_has_table(con, "strategy", "bt"))
  expect_true(.hd_registry_has_table(con, "vignette", "art"))

  bt_expected <- c("cost_model", "diagnostic", "metric", "output",
                   "params", "run", "strategy", "universe")
  expect_true(all(vapply(
    bt_expected, .hd_registry_has_table, logical(1), con = con, schema = "bt"
  )))

  art_expected <- c("dependency", "deploy", "diagram", "vignette")
  expect_true(all(vapply(
    art_expected, .hd_registry_has_table, logical(1), con = con, schema = "art"
  )))

  # Nothing extra: across every schema the registry holds exactly these tables
  # plus schema_version.
  # Compared as sorted vectors (multisets): expect_setequal() would ignore a
  # stray table that reuses an expected name in another schema.
  expect_equal(
    sort(DBI::dbListTables(con)),
    sort(c(bt_expected, art_expected, "schema_version"))
  )

  # schema_version rows inserted by the bootstrap (1.1.0 added by #839's
  # leg_count migration; see schema.sql's "Schema version metadata" section)
  sv <- .hd_registry_read(con, "schema_version")
  expect_setequal(sv$version, c("1.0.0", "1.1.0"))
})

test_that("hd_registry_init is idempotent (second call is a no-op)", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")

  tmp <- tempfile(fileext = ".duckdb")
  withr::defer(if (file.exists(tmp)) unlink(tmp))

  hd_registry_init(tmp)
  expect_no_error(hd_registry_init(tmp))

  # Still exactly one row per version after re-init (2 versions as of #839:
  # 1.0.0 + 1.1.0's leg_count migration)
  con <- hd_registry_open(tmp, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  n <- nrow(.hd_registry_read(con, "schema_version"))
  expect_equal(n, 2L)
})

test_that("hd_registry_schema_version returns the current version", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")

  tmp <- tempfile(fileext = ".duckdb")
  withr::defer(if (file.exists(tmp)) unlink(tmp))

  # Before init: NA
  expect_true(is.na(hd_registry_schema_version(tmp)))

  hd_registry_init(tmp)
  # hd_registry_schema_version() returns the LATEST applied version
  # (ORDER BY applied_at DESC LIMIT 1) -- 1.1.0 as of #839's leg_count
  # migration, up from 1.0.0.
  expect_equal(hd_registry_schema_version(tmp), "1.1.0")
})

test_that("hd_registry_open errors if the file does not exist", {
  tmp <- tempfile(fileext = ".duckdb")
  expect_error(
    hd_registry_open(tmp),
    regexp = "Registry file not found"
  )
})

test_that("foreign keys on bt.run reject orphan strategy_id", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("duckdb")

  tmp <- tempfile(fileext = ".duckdb")
  withr::defer(if (file.exists(tmp)) unlink(tmp))
  hd_registry_init(tmp)

  con <- hd_registry_open(tmp, read_only = FALSE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))

  expect_error(
    DBI::dbAppendTable(
      con,
      DBI::Id(schema = "bt", table = "run"),
      data.frame(run_uuid = "test-uuid", strategy_id = "nonexistent_strategy")
    ),
    regexp = "Constraint|FOREIGN KEY|Violates|foreign|not present"
  )
})
