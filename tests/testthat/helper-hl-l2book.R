# Shared builders for the order-book drain tests (#1103): D1 rows framed exactly as
# cloudflare/hl-book-collector/worker.js writes them, from recorded l2Book replies
# (tests/testthat/fixtures/hl_l2book/), and a fake client (D1 rows + a folder standing in
# for the Hugging Face dataset). No network anywhere.

.bkfx <- function(name) {
  p <- here::here("tests", "testthat", "fixtures", "hl_l2book", name)
  paste(readLines(p, warn = FALSE), collapse = "\n")
}

# The recorded reply, with another coin's name swapped in (the shape is what matters).
.bk_reply <- function(coin, sf = 0L) {
  base <- if (coin == "xyz:SP500") "xyz_sp500" else "btc"
  txt <- .bkfx(sprintf("l2book_%s_%s.json", base, if (sf > 0L) "sf4" else "full"))
  if (base == "btc" && coin != "BTC") txt <- sub('"coin":"BTC"', sprintf('"coin":"%s"', coin), txt, fixed = TRUE)
  txt
}

# "2026-11-22T12:05:00.000Z" for minute `m` of a day.
.bk_time <- function(day, minute) sprintf("%sT%02d:%02d:00.000Z", day, minute %/% 60L, minute %% 60L)

# One Worker row. `replies` overrides: a function(coin, pass, sf) -> list(status, text) .
.bk_value <- function(run_time, coins = c("BTC", "xyz:SP500"), sf = c(0L, 0L, 4L), reply = NULL,
                      set_source = "hf") {
  t0 <- as.numeric(as.POSIXct(sub("Z$", "", run_time), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
  entries <- list()
  bodies <- character()
  for (p in seq_along(sf)) {
    for (cn in coins) {
      r <- if (is.null(reply)) list(status = 200L, text = .bk_reply(cn, sf[p])) else reply(cn, p - 1L, sf[p])
      text <- r$text   # a non-200 reply may carry its error body (the Worker keeps 512 bytes, #1121)
      entries[[length(entries) + 1L]] <- list(
        coin = cn, pass = p - 1L, n_sig_figs = sf[p],
        fetched_at_us = sprintf("%.0f", (t0 + 1 + (p - 1L) * 20) * 1e6),
        status = r$status, ok = r$status == 200L, bytes = nchar(text, "bytes"))
      bodies <- c(bodies, text)
    }
  }
  hdr <- list(format = "hl-l2book-v1", collector = "cf-2", slot = run_time, set_source = set_source,
              coins = I(coins), skipped = I(character()), snapshots = I(sf),
              budget = list(limit = 50L, overhead = 2L, requests = length(coins) * length(sf)),
              replies = entries)
  paste0(jsonlite::toJSON(hdr, auto_unbox = TRUE), "\n", paste(bodies, collapse = ""))
}

# A fake client. `d1` is a named list run_time -> body text (a list(error = TRUE) entry
# fails to read). `remote` is a folder standing in for the dataset.
.bk_client <- function(d1, remote) {
  state <- new.env()
  state$d1 <- d1
  state$gets <- character()
  state$deleted <- character()
  state$hf_fail <- character()           # path fragments whose HF listing errors
  state$bytes <- 0
  client <- list(
    d1_list = function() sort(names(state$d1)),
    d1_get = function(run_times) {
      state$gets <- c(state$gets, run_times)
      keep <- intersect(run_times, names(state$d1))
      keep <- keep[!vapply(state$d1[keep], is.list, logical(1))]        # an unreadable row is simply not returned
      data.frame(run_time = keep, body = as.character(unlist(state$d1[keep], use.names = FALSE)), stringsAsFactors = FALSE)
    },
    d1_bytes = function() state$bytes,
    d1_delete = function(run_times) {
      state$deleted <- c(state$deleted, run_times)
      state$d1[run_times] <- NULL
      invisible(length(run_times))
    },
    hf_list = function(path) {
      if (any(vapply(state$hf_fail, grepl, logical(1), x = path, fixed = TRUE))) stop("HF unavailable")
      d <- file.path(remote, path)
      if (!dir.exists(d)) return(character())
      paste0(path, "/", list.files(d))
    },
    hf_download = function(path, dest) {
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      stopifnot(file.copy(file.path(remote, path), dest, overwrite = TRUE))
      invisible(TRUE)
    }
  )
  attr(client, "state") <- state
  client
}

.bk_rows_d1 <- function(day, minutes, ...) {
  rt <- .bk_time(day, minutes)
  stats::setNames(lapply(rt, .bk_value, ...), rt)
}

# Standing in for the upload: copy a staging folder into the fake dataset folder.
.bk_publish <- function(stage, remote) {
  file.copy(list.files(stage, full.names = TRUE), remote, recursive = TRUE, overwrite = TRUE)
  invisible(remote)
}

.bk_run <- function(client, stage, ...) {
  suppressMessages(hl_book_drain_run(client, stage, work_dir = withr::local_tempdir(.local_envir = parent.frame()), ...))
}

# The real HTTP functions' stub: a Hugging Face tree listing and file download served from the
# `remote` folder; `state$list_status` maps a listed path to a non-200 status to return.
.bk_mock <- function(remote, state) {
  function(req) {
    url <- req$url
    if (grepl("/api/datasets/.+/tree/main/", url)) {
      path <- utils::URLdecode(sub("^.*/tree/main/", "", url))
      st <- state$list_status[[path]] %||% NULL
      if (!is.null(st) && st != 200L) return(httr2::response(status_code = st, body = charToRaw("{}")))
      d <- file.path(remote, path)
      if (!dir.exists(d)) return(httr2::response(status_code = 404L, body = charToRaw("{}")))
      items <- lapply(list.files(d), function(f) list(type = "file", path = paste0(path, "/", f)))
      return(httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"),
                             body = charToRaw(as.character(jsonlite::toJSON(items, auto_unbox = TRUE)))))
    }
    if (grepl("/resolve/main/", url)) {
      path <- utils::URLdecode(sub("^.*/resolve/main/", "", url))
      f <- file.path(remote, path)
      if (!file.exists(f)) return(httr2::response(status_code = 404L, body = charToRaw("missing")))
      return(httr2::response(status_code = 200L, body = readBin(f, "raw", file.size(f))))
    }
    stop("unexpected request: ", url)
  }
}

.bk_read <- function(stage, dir, day) {
  p <- file.path(stage, "hyperliquid", dir, paste0("date=", day), "cf-2.parquet")
  if (file.exists(p)) .book_norm(arrow::read_parquet(p)) else NULL
}
