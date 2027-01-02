testthat::local_edition(3)

# #1258: the macro_daily publish job of .github/workflows/data-poll.yml fails closed. Read from the
# file itself (the job cannot be run here). Script-level cases (policy refusals, read-back) live in
# test-hf-upload-commit.R and are not repeated.

.mp_path <- function() here::here(".github", "workflows", "data-poll.yml")
.mp_exact_if <- "${{ github.event.inputs.dry_run_publish != 'true' }}"

# Each fact is TRUE for a correct workflow. `path` is a YAML file (the real one, or a planted copy).
.mp_facts <- function(path = .mp_path()) {
  job <- yaml::read_yaml(path)$jobs[["publish-macro-daily"]]
  steps <- job$steps
  nm <- vapply(steps, function(s) s$name %||% "", "")
  run <- vapply(steps, function(s) paste(s$run %||% "", collapse = "\n"), "")
  has_token <- vapply(steps, function(s) "HF_TOKEN" %in% names(s$env), logical(1))
  pub <- which(grepl("hf_upload_commit.sh", run, fixed = TRUE))
  chk <- which(nm == "HF secret configured")
  bld <- which(grepl("build_macro_daily.R", run, fixed = TRUE))
  pf <- which(grepl("whoami-v2", run, fixed = TRUE))
  pin <- any(grepl("huggingface_hub==2.4.0", run, fixed = TRUE))
  list(
    publish_calls_upload_on_stage = length(pub) == 1L && grepl("hf_upload_commit.sh hf_stage", run[pub], fixed = TRUE),
    publish_has_policy_env = length(pub) == 1L &&
      identical(steps[[pub]]$env$HD_HF_REPO_VISIBILITY, "public") &&
      identical(steps[[pub]]$env$HD_HF_ALLOW_EXACT, "macro_daily.parquet") &&
      "HF_TOKEN" %in% names(steps[[pub]]$env),
    no_if_on_token = !any(vapply(steps, function(s) grepl("HF_TOKEN", s$`if` %||% "", fixed = TRUE), logical(1))),
    publish_if_is_dry_run_expression = length(pub) == 1L && identical(steps[[pub]]$`if`, .mp_exact_if),
    token_not_in_job_env = !("HF_TOKEN" %in% names(job$env)),
    token_in_exactly_check_preflight_publish =
      length(chk) == 1L && length(pf) == 1L && length(pub) == 1L &&
      identical(which(has_token), sort(c(chk, pf, pub))),
    check_exits_3_before_build = length(chk) == 1L && length(bld) == 1L && chk < bld &&
      grepl("(^|\n)\\s*exit 3\\s*($|\n)", run[chk]),
    pin_is_2_4_0 = pin,
    no_unpinned_install = !any(grepl("upgrade huggingface_hub", run, fixed = TRUE)),
    old_uploader_not_called = !any(grepl("upload_hf.sh", run, fixed = TRUE))
  )
}

# Plant one fault in a copy of the workflow (a text edit), return its facts.
.mp_planted <- function(from, to) {
  txt <- readLines(.mp_path(), warn = FALSE)
  expect_true(any(grepl(from, txt, fixed = TRUE)), info = from)
  tf <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(sub(from, to, txt, fixed = TRUE), tf)
  .mp_facts(tf)
}

test_that("the publish job is fail-closed: every fact holds on the real workflow", {
  f <- .mp_facts()
  expect_true(all(unlist(f)), info = paste(names(f)[!unlist(f)], collapse = ", "))
  expect_snapshot(print(unlist(f)))
})

test_that("a planted fault turns exactly its fact red", {
  plant <- list(
    publish_calls_upload_on_stage = c("hf_upload_commit.sh hf_stage", "hf_upload_commit.sh data/raw"),
    publish_has_policy_env        = c("HD_HF_REPO_VISIBILITY: public", "HD_HF_REPO_VISIBILITY: private"),
    publish_if_is_dry_run_expression = c("dry_run_publish != 'true' }}", "dry_run_publish == 'true' }}"),
    no_if_on_token                = c("      - name: Stage macro_daily.parquet",
                                      "      - name: Stage macro_daily.parquet\n        if: env.HF_TOKEN != ''"),
    pin_is_2_4_0                  = c("huggingface_hub==2.4.0", "huggingface_hub==2.3.0"),
    no_unpinned_install           = c("pip install --quiet 'huggingface_hub==2.4.0'",
                                      "pip install --quiet --upgrade huggingface_hub"),
    check_exits_3_before_build    = c("\n            exit 3\n", "\n            exit 1\n"),
    token_not_in_job_env          = c("    runs-on: ubuntu-latest\n    steps:\n      - uses: actions/checkout@v4\n        with:\n          ref: ${{ github.ref_name }}\n\n      - name: HF secret configured",
                                      "    runs-on: ubuntu-latest\n    env:\n      HF_TOKEN: ${{ secrets.HF_TOKEN }}\n    steps:\n      - uses: actions/checkout@v4\n        with:\n          ref: ${{ github.ref_name }}\n\n      - name: HF secret configured")
  )
  txt <- paste(readLines(.mp_path(), warn = FALSE), collapse = "\n")
  res <- vapply(names(plant), function(k) {
    tf <- withr::local_tempfile(fileext = ".yml")
    expect_true(grepl(plant[[k]][1], txt, fixed = TRUE), info = k)
    writeLines(sub(plant[[k]][1], plant[[k]][2], txt, fixed = TRUE), tf)
    f <- .mp_facts(tf)
    !f[[k]]
  }, logical(1))
  expect_true(all(res), info = paste(names(res)[!res], collapse = ", "))
  expect_snapshot(print(res))
})

test_that("the dispatch form still offers dry_run_publish, as a boolean that defaults to false", {
  wf <- yaml::read_yaml(.mp_path())
  trig <- wf[["on"]] %||% wf[["TRUE"]]   # YAML 1.1 reads the key `on` as TRUE
  inp <- trig$workflow_dispatch$inputs$dry_run_publish
  expect_identical(inp$type, "boolean")
  expect_false(inp$default)
})

test_that("the fail-soft uploaders are gone and nothing in the tree names them", {
  expect_false(file.exists(here::here("scripts", "upload_hf.sh")))
  expect_false(file.exists(here::here("scripts", "upload_kraken_hf.sh")))
  # a tracked file that still tells a reader to run one is a stale instruction
  files <- c(list.files(here::here("scripts"), full.names = TRUE),
             list.files(here::here(".github", "workflows"), full.names = TRUE),
             here::here("RECOVERY.md"))
  hit <- Filter(function(f) {
    any(grepl("upload_hf.sh|upload_kraken_hf", readLines(f, warn = FALSE)))
  }, files[!grepl("hf_upload_commit.sh$", files)])
  expect_identical(basename(unlist(hit)) |> as.character(), character())
})
