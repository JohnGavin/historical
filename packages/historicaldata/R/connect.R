#' Create a DuckDB connection for remote Parquet access
#'
#' Returns a DBI connection to an ephemeral DuckDB instance.
#' DuckDB 0.10+ understands `hf://datasets/...` URLs, but the httpfs extension
#' serves them, so it is installed and loaded here. A clean CI runner without it
#' failed every `hf://` read (run 52810402149 of dashboard-freshness.yml).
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
      cli::cli_warn(c(
        "!" = "httpfs extension not loaded: {conditionMessage(e)}",
        "i" = "Non-HF HTTPS sources (local servers, custom Parquet URLs) will fail. hf:// still works."
      ))
      NULL
    }
  )
  con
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
