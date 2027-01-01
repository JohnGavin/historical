#' Get the local cache directory path
#'
#' Uses `tools::R_user_dir()` for platform-appropriate caching.
#'
#' @return Path to cache directory
#' @family infrastructure
#' @export
hd_cache_path <- function() {
  path <- Sys.getenv("HD_CACHE_DIR", unset = "")
  if (nzchar(path)) return(path)
  tools::R_user_dir("historicaldata", "cache")
}

#' Translate an `hf://` address to the https URL that serves the same file
#'
#' `utils::download.file()` cannot read `hf://`; Hugging Face serves each file
#' at `https://huggingface.co/datasets/<owner>/<repo>/resolve/<rev>/<path>`.
#'
#' @param url `hf://datasets/<owner>/<repo>[@rev]/<path>`.
#' @return The https URL (revision `main` when none is given).
#' @noRd
hd_hf_https_url <- function(url) {
  pattern <- "^hf://datasets/([^/@]+)/([^/@]+)(@[^/]+)?/(.+)$"
  ok <- is.character(url) && length(url) == 1L && !is.na(url) && grepl(pattern, url)
  if (!ok) {
    cli::cli_abort(c(
      "Not an {.val hf://datasets/<owner>/<repo>[@rev]/<path>} address.",
      "x" = "Got {.val {as.character(url)}}."
    ), call = NULL)
  }
  m <- regmatches(url, regexec(pattern, url))[[1]]
  rev <- if (nzchar(m[4])) substring(m[4], 2L) else "main"
  sprintf("https://huggingface.co/datasets/%s/%s/resolve/%s/%s", m[2], m[3], rev, m[5])
}

#' Download one https URL to a file (a seam so tests need no network)
#' @param url,dest Source URL and destination path.
#' @return Whatever `utils::download.file()` returns (0 on success); an error otherwise.
#' @noRd
hd_download_file <- function(url, dest) {
  utils::download.file(url, dest, mode = "wb", quiet = TRUE, method = "libcurl")
}

#' Download dataset(s) to local cache
#'
#' Downloads Parquet files from Hugging Face for offline use. Each `hf://`
#' address is fetched from its `https://huggingface.co/.../resolve/...` URL,
#' into a temporary file inside the cache folder that is renamed on success, so
#' a failed or interrupted download leaves no file behind.
#'
#' With `dataset = NULL` every registered dataset that has an `hf://` address is
#' downloaded except the `hl_*` Hyperliquid tables (about 400 MB together,
#' #1169); those are downloaded only when named. Datasets without an `hf://`
#' address (`alphavantage_daily`, `jst_macrohistory`) are skipped: use their own
#' helpers.
#'
#' @param dataset Dataset name(s). If NULL, downloads every registered
#'   `hf://` dataset except the `hl_*` tables.
#' @param force If TRUE, re-download even if cached file exists.
#' @return Invisibly, a named character vector of cached file paths. An
#'   unknown name, a dataset without an `hf://` address and a failed download
#'   give `NA` for that name (a warning says why for a failed download).
#' @family infrastructure
#' @export
hd_download <- function(dataset = NULL, force = FALSE) {
  cache_dir <- hd_cache_path()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  registry <- hd_datasets()
  if (is.null(dataset)) {
    has_hf <- vapply(
      registry,
      function(e) !is.na(e$url) && startsWith(e$url, "hf://"),
      logical(1)
    )
    dataset <- setdiff(names(registry)[has_hf], grep("^hl_", names(registry), value = TRUE))
  }

  # The larger files take longer than R's default 60 s timeout.
  old <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old), add = TRUE)

  paths <- rep(NA_character_, length(dataset))
  names(paths) <- dataset

  for (ds_name in dataset) {
    ds <- registry[[ds_name]]
    if (is.null(ds)) {
      cli::cli_warn("Unknown dataset: {ds_name}, skipping.")
      next
    }
    # Skip non-HF-parquet datasets: API-only (alphavantage_daily, url=NA) and
    # non-parquet URLs (jst_macrohistory .dta). These must be fetched via
    # their own dedicated helpers (hd_alphavantage(), hd_jst()).
    if (is.na(ds$url) || !grepl("hf://", ds$url, fixed = TRUE)) {
      cli::cli_inform(c("i" = "Skipping {ds_name}: not an HF parquet dataset. Use the dedicated helper instead."))
      next
    }

    local_path <- file.path(cache_dir, paste0(ds_name, ".parquet"))

    if (file.exists(local_path) && !force) {
      cli::cli_inform("Cache hit: {ds_name} ({local_path})")
      paths[ds_name] <- local_path
      next
    }

    cli::cli_inform("Downloading {ds_name} from HF...")
    tmp <- tempfile(pattern = paste0(ds_name, "_"), tmpdir = cache_dir, fileext = ".part")
    done <- tryCatch(
      {
        hd_download_file(hd_hf_https_url(ds$url), tmp)
        if (!isTRUE(file.rename(tmp, local_path))) {
          cli::cli_abort("Could not move the download into the cache folder.", call = NULL)
        }
        TRUE
      },
      error = function(e) {
        cli::cli_warn("Failed to download {ds_name}: {conditionMessage(e)}")
        FALSE
      }
    )
    unlink(tmp)  # the failed-download stub; already gone after a successful rename

    if (isTRUE(done) && file.exists(local_path)) {
      paths[ds_name] <- local_path
      size_mb <- round(file.info(local_path)$size / 1e6, 1)
      cli::cli_inform(c("v" = "Cached {ds_name}: {size_mb} MB"))
    }
  }

  invisible(paths)
}

#' Clear the local cache
#'
#' @param dataset If NULL, clears all cached datasets.
#' @family infrastructure
#' @export
hd_cache_clear <- function(dataset = NULL) {
  cache_dir <- hd_cache_path()

  if (is.null(dataset)) {
    files <- list.files(cache_dir, full.names = TRUE)
  } else {
    files <- file.path(cache_dir, paste0(dataset, ".parquet"))
    files <- files[file.exists(files)]
  }

  if (length(files) == 0) {
    cli::cli_inform("Cache is empty.")
    return(invisible())
  }

  file.remove(files)
  cli::cli_inform(c("v" = "Removed {length(files)} cached file{?s}."))
  invisible()
}
