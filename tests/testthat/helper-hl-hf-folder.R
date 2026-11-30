# A fake Hugging Face client over a local folder (#1103): hf_list(path) lists the files in a
# repo folder (no folder = character(), like HTTP 404), hf_download(path, dest) copies one.
# `fail_list` / `fail_download` are fixed strings: a path containing one of them makes that call
# stop, standing in for a non-404 HTTP error. The real listing and download functions are tested
# separately against a local HTTP server (test-hl-day-partitions.R).
.hf_folder_client <- function(remote, fail_list = character(), fail_download = character()) {
  hits <- function(patterns, path) any(vapply(patterns, grepl, logical(1), x = path, fixed = TRUE))
  state <- new.env()
  state$downloads <- character()
  client <- list(
    hf_list = function(path) {
      if (hits(fail_list, path)) stop("HF unavailable (listing)")
      d <- file.path(remote, path)
      if (!dir.exists(d)) return(character())
      f <- list.files(d)
      f <- f[!dir.exists(file.path(d, f))]
      if (length(f) == 0L) character() else paste0(path, "/", f)
    },
    hf_download = function(path, dest) {
      if (hits(fail_download, path)) stop("HF unavailable (download)")
      state$downloads <- c(state$downloads, path)
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      stopifnot(file.copy(file.path(remote, path), dest, overwrite = TRUE))
      invisible(TRUE)
    }
  )
  attr(client, "state") <- state
  client
}

# Copy a staging folder into the fake HF folder (what the upload does).
.hf_folder_publish <- function(stage, remote) {
  for (f in list.files(stage, recursive = TRUE)) {
    dir.create(dirname(file.path(remote, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(stage, f), file.path(remote, f), overwrite = TRUE)
  }
  invisible(remote)
}
