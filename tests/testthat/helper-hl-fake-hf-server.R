# A local HTTP server standing in for huggingface.co (#1103), so the REAL listing and download
# functions (hl_drain_hf_client: httr2, URL encoding, retries, status handling) run against
# stubbed responses. It runs in a background R process (callr + httpuv) and answers from `routes`:
#   routes[["/api/datasets/.../tree/main/<path>"]] = list(list(status = 200L, body = "<json>"), ...)
# The n-th request to a path gets the n-th spec; the last spec repeats. A path with no route is
# a 404. Every request path is appended to a log file. Stopped when the calling test ends.
.fake_hf_server <- function(routes, .local_envir = parent.frame()) {
  testthat::skip_if_not_installed("httpuv")
  testthat::skip_if_not_installed("callr")
  log <- withr::local_tempfile(.local_envir = .local_envir)
  port <- httpuv::randomPort()
  proc <- callr::r_bg(function(routes, port, log) {
    state <- new.env()
    app <- list(call = function(req) {
      path <- utils::URLdecode(req$PATH_INFO)
      cat(path, "\n", file = log, append = TRUE, sep = "")
      specs <- routes[[path]]
      if (is.null(specs)) {
        return(list(status = 404L, headers = list("Content-Type" = "text/plain"), body = "not found"))
      }
      n <- (if (is.null(state[[path]])) 0L else state[[path]]) + 1L
      state[[path]] <- n
      s <- specs[[min(n, length(specs))]]
      type <- if (is.character(s$body)) "application/json" else "application/octet-stream"
      list(status = s$status, headers = list("Content-Type" = type), body = s$body)
    })
    httpuv::runServer("127.0.0.1", port, app)
  }, args = list(routes, port, log), supervise = TRUE)
  withr::defer(proc$kill(), envir = .local_envir)
  base <- sprintf("http://127.0.0.1:%d", port)
  up <- FALSE
  for (i in 1:100) {
    up <- tryCatch({
      httr2::request(base) |> httr2::req_timeout(1) |> httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_perform()
      TRUE
    }, error = function(e) FALSE)
    if (up) break
    Sys.sleep(0.1)
  }
  if (!up) stop("the fake Hugging Face server did not start")
  file.remove(log)                       # drop the readiness probe's own request
  file.create(log)
  list(base = base, hits = function(path) sum(readLines(log, warn = FALSE) == path), all_hits = function() readLines(log, warn = FALSE))
}

.hf_repo <- "JohnGavin/finance-data"
.srv_list_path <- function(rel_dir) sprintf("/api/datasets/%s/tree/main/%s", .hf_repo, rel_dir)
.srv_file_path <- function(rel) sprintf("/datasets/%s/resolve/main/%s", .hf_repo, rel)
.srv_list_json <- function(paths) {
  as.character(jsonlite::toJSON(lapply(paths, function(p) list(type = "file", path = p)), auto_unbox = TRUE))
}
.parquet_raw <- function(df) {
  f <- tempfile(fileext = ".parquet")
  on.exit(unlink(f), add = TRUE)
  arrow::write_parquet(df, f)
  readBin(f, "raw", file.size(f))
}
