#' Create a DuckDB connection for remote Parquet access
#'
#' Returns a DBI connection to an ephemeral DuckDB instance.
#' DuckDB 0.10+ understands `hf://datasets/...` URLs, but the httpfs extension
#' serves them, so it is installed and loaded here. A clean CI runner without it
#' failed every `hf://` read (run 52810402149 of dashboard-freshness.yml).
#' When the extension cannot be installed or loaded the connection is closed and
#' an error is raised: a connection that cannot read `hf://` is not returned.
#'
#' @return DBI connection object
#' @family infrastructure
#' @export
hd_connect <- function() {
  con <- DBI::dbConnect(duckdb::duckdb())
  # hf:// is served by the httpfs extension: a clean runner without it failed
  # every hf:// read (run 52810402149). It also serves other HTTPS URLs.
  # Two calls (not one "INSTALL httpfs; LOAD httpfs;"): same effect, and the
  # raw-SQL matcher treats exactly these two statements as built in.
  tryCatch(
    {
      invisible(DBI::dbExecute(con, "INSTALL httpfs"))
      invisible(DBI::dbExecute(con, "LOAD httpfs"))
    },
    error = function(e) {
      DBI::dbDisconnect(con, shutdown = TRUE)
      cause <- gsub("\\s+", " ", conditionMessage(e))
      cli::cli_abort(c(
        "The httpfs extension could not be installed or loaded.",
        "x" = "{cause}",
        "i" = "Every {.val hf://} and other remote read needs it."
      ), call = NULL)
    }
  )
  con
}

# Once-per-session record of the httpfs set-up done on duckplyr's connection.
# The flag is set only after both statements succeeded, so a failure is retried.
.hd_httpfs_state <- local({
  s <- new.env(parent = emptyenv())
  s$done <- FALSE
  s
})

#' Make sure the httpfs extension is loaded on the connection duckplyr reads through
#'
#' DuckDB cannot read `hf://` (or any remote) Parquet until httpfs is installed
#' and loaded; a fresh machine fails every remote read with 'Extension "httpfs"
#' not found' (run 52810402149). Done once per `state`, with exactly the two
#' statements the raw-SQL matcher treats as built in. The executor argument is
#' deliberately named `dbExecute` (the matcher keys on the call name) and is
#' injectable for tests, as in `cdc_ensure_httpfs()` of
#' `scripts/check_dataset_cadence.R`.
#'
#' @param dbExecute Function taking one statement string.
#' @param state Environment holding the `done` flag.
#' @return `TRUE`, invisibly.
#' @noRd
hd_ensure_httpfs <- function(dbExecute = function(sql) duckplyr::db_exec(sql),
                             state = .hd_httpfs_state) {
  if (isTRUE(state$done)) return(invisible(TRUE))
  tryCatch(
    {
      dbExecute("INSTALL httpfs")
      dbExecute("LOAD httpfs")
    },
    error = function(e) {
      cause <- gsub("\\s+", " ", conditionMessage(e))
      cli::cli_abort(c(
        "The httpfs extension could not be installed or loaded.",
        "x" = "{cause}",
        "i" = "Every {.val hf://} and other remote read needs it."
      ), call = NULL)
    }
  )
  state$done <- TRUE
  invisible(TRUE)
}

#' Lazily read one Parquet file or URL, loading httpfs first for a remote source
#'
#' The one reader for the package and for the pipeline code that reads registry
#' or Hugging Face URLs: every read goes through here so a remote `hf://` source
#' never reaches DuckDB before httpfs is loaded (#1284). Call it instead of
#' `duckplyr::read_parquet_duckdb()` on any URL.
#'
#' @param src A local path or a URL (`scheme://...`).
#' @param ensure Function run first for a remote source. A test seam: leave it
#'   at the default.
#' @param reader Function that opens the Parquet source. A test seam: leave it
#'   at the default.
#' @return A lazy duckplyr data frame.
#' @family infrastructure
#' @export
hd_read_parquet <- function(src, ensure = hd_ensure_httpfs,
                            reader = duckplyr::read_parquet_duckdb) {
  if (is.character(src) && length(src) == 1L && !is.na(src) &&
        grepl("^[A-Za-z0-9]+://", src)) {
    ensure()
  }
  reader(src)
}

#' Create a DuckDB connection over local cached Parquet files
#'
#' Each cached `<name>.parquet` is registered on the connection as a view
#' called `<name>` (an Arrow dataset handed to DuckDB, so no SQL text is
#' built). Query a view by name, for example `DBI::dbReadTable(con, "name")`;
#' `DBI::dbListTables()` does not list registered views.
#'
#' The views are a snapshot: the list of cached files is fixed when this
#' function runs, so a file downloaded afterwards has no view on an open
#' connection. Reconnect after downloading.
#'
#' @param cache_dir Path to local cache directory
#' @return DBI connection with views registered
#' @family infrastructure
#' @export
hd_connect_local <- function(cache_dir = hd_cache_path()) {

  if (!dir.exists(cache_dir)) {
    cli::cli_abort(c(
      "Cache directory does not exist: {cache_dir}",
      "i" = "Run {.fn hd_download} first."
    ))
  }

  rlang::check_installed("arrow", reason = "to register the cached Parquet files.")

  con <- DBI::dbConnect(duckdb::duckdb())

  # Register a view for each cached dataset. The file is handed to DuckDB as an
  # Arrow dataset object, so no SQL text (and no path quoting) is involved.
  parquet_files <- list.files(cache_dir, pattern = "\\.parquet$", full.names = TRUE)
  for (f in parquet_files) {
    view_name <- tools::file_path_sans_ext(basename(f))
    duckdb::duckdb_register_arrow(con, view_name, arrow::open_dataset(f))
  }

  con
}
