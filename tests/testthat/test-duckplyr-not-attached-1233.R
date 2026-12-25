testthat::local_edition(3)

# Refs #1233. Attaching duckplyr (library(duckplyr), or targets' require() of
# every entry in tar_option_set(packages = ...)) runs duckplyr's .onAttach(),
# which overwrites 54 dplyr *.data.frame methods for the whole session. Under
# duckplyr left_join(), summarise(.by=) and distinct() can return rows in a
# different order than dplyr, so dated series were stored out of date order.
#
# This test asks the owner of the method, not the package list: it sources the
# REAL docs/_targets.R in a fresh process, attaches exactly what targets would
# attach for a target build (targets:::load_packages(), the function tar_make()
# uses), and reads which namespace's left_join.data.frame is in force. A
# positive control (library(duckplyr) in another fresh process) proves the
# assertion can go red. Both run in callr processes, so nothing here attaches
# duckplyr in the test process itself and later test files are unaffected.

skip_if_not_installed("callr")
skip_if_not_installed("targets")

repo_root <- normalizePath(here::here(), mustWork = TRUE)

# The default-lookup method owner, as test-crypto-row-order-1233.R reads it.
owner_probe <- function() {
  list(
    left_join_ns = environmentName(
      environment(getS3method("left_join", "data.frame"))
    ),
    summarise_ns = environmentName(
      environment(getS3method("summarise", "data.frame"))
    ),
    distinct_ns = environmentName(
      environment(getS3method("distinct", "data.frame"))
    ),
    duckplyr_attached = "package:duckplyr" %in% search()
  )
}

run_targets_attach <- function(root) {
  callr::r(
    function(root, probe) {
      setwd(root)
      suppressPackageStartupMessages({
        # Same as a real tar_make(): the pipeline script is sourced, then the
        # `packages` option is attached by targets itself.
        source(file.path(root, "docs", "_targets.R"), local = new.env())
        targets:::load_packages(targets::tar_option_get("packages"), NULL)
      })
      environment(probe) <- globalenv()
      probe()
    },
    args = list(root = root, probe = owner_probe),
    show = FALSE
  )
}

test_that("the targets package list does not attach duckplyr (#1233)", {
  pkgs <- callr::r(
    function(root) {
      setwd(root)
      suppressPackageStartupMessages(
        source(file.path(root, "docs", "_targets.R"), local = new.env())
      )
      targets::tar_option_get("packages")
    },
    args = list(root = repo_root),
    show = FALSE
  )
  expect_false("duckplyr" %in% pkgs)
  expect_true("dplyr" %in% pkgs)
})

test_that("after targets attaches its packages, dplyr owns the data.frame verbs (#1233)", {
  res <- run_targets_attach(repo_root)
  expect_identical(res$left_join_ns, "dplyr")
  expect_identical(res$summarise_ns, "dplyr")
  expect_identical(res$distinct_ns, "dplyr")
  expect_false(res$duckplyr_attached)
})

test_that("positive control: attaching duckplyr hands the verbs to duckplyr (#1233)", {
  skip_if_not_installed("duckplyr")
  res <- callr::r(
    function(probe) {
      suppressPackageStartupMessages({
        library(dplyr)
        library(duckplyr)
      })
      environment(probe) <- globalenv()
      probe()
    },
    args = list(probe = owner_probe),
    show = FALSE
  )
  expect_identical(res$left_join_ns, "duckplyr")
  expect_true(res$duckplyr_attached)
})
