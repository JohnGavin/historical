# Checks of the Hyperliquid stablecoin page's build and page (Refs #1099). Each returns a list with
# a `status` of 0 (pass), 1 (fail) or 3 (could not decide), never a bare TRUE: an error path and a
# negative-result path must not share an exit.
# Called by scripts/hl_dashboard_build.R and by .github/workflows/hl-dashboard.yml.

# ── Did every target build? ────────────────────────────────────────────────────────────────────
# `meta`: targets::tar_meta(fields = "error") of the throw-away store. tar_make() is not trusted
# to say so (a target that errored can leave the run's exit status 0): the stored errors are read.
# 3 = the metadata is empty or unreadable, so nothing can be said; 1 = at least one target errored.
hl_dash_meta_gate <- function(meta) {
  if (!is.data.frame(meta) || nrow(meta) == 0L || !all(c("name", "error") %in% names(meta))) {
    return(list(status = 3L, errored = character(),
                why = "the targets metadata is empty or unreadable, so no target can be said to have built"))
  }
  err <- !is.na(meta$error) & nzchar(as.character(meta$error))
  list(status = if (any(err)) 1L else 0L, errored = as.character(meta$name[err]),
       why = if (any(err)) paste("target(s) errored:", paste(meta$name[err], collapse = ", ")) else "")
}

# ── Facts ──────────────────────────────────────────────────────────────────────────────────────
# `html`: the page's text (one string or many lines); `facts`: the parsed facts.json (a named list).
# Fails (status 1) when a data-fact key of the page is not a key of facts.json or its value is
# empty: the page would print "MISSING FACT". Keys of facts.json the page never uses are returned
# as `unused` and reported, never failed (a fact may be for the next tab).
hl_dash_check_facts <- function(html, facts) {
  txt <- paste(html, collapse = "\n")
  m <- gregexpr('data-fact="([^"]*)"', txt)
  used <- unique(sub('data-fact="([^"]*)"', "\\1", regmatches(txt, m)[[1L]]))
  if (length(used) == 0L) {
    return(list(status = 3L, missing = character(), unused = names(facts),
                why = "the page holds no data-fact key, so nothing was checked"))
  }
  empty <- function(v) is.null(v) || length(v) == 0L || (length(v) == 1L && (is.na(v) || identical(v, "")))
  missing <- used[!used %in% names(facts) | vapply(used, function(k) k %in% names(facts) && empty(facts[[k]]), logical(1))]
  list(status = if (length(missing) > 0L) 1L else 0L, missing = missing,
       unused = setdiff(names(facts), used),
       why = if (length(missing) > 0L) paste("no value in facts.json for:", paste(missing, collapse = ", ")) else "")
}

# ── Hand-typed numbers ─────────────────────────────────────────────────────────────────────────
# A number typed into the page's prose is a second copy of a value that has one home. This finds
# them in the page source (`js = FALSE`: a .qmd, visible text plus title / aria-label / alt
# attributes) or in the page script (`js = TRUE`: string literals that read as a sentence, two
# words or more, and hold a number). The only escape is an element with data-fixed="<reason>"
# (the reason must be non-empty) in the page, or the same attribute text on the line in the script.
# Returns a data frame (line, literal, text); zero rows = clean.
.hld_num <- "(?<![\\w.#@/-])\\d[\\d,]*(?:\\.\\d+)?%?(?![\\w])"

hl_dash_find_literals <- function(text, js = FALSE) {
  lines <- unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE), use.names = FALSE)
  out <- list()
  add <- function(i, lit, txt) out[[length(out) + 1L]] <<- data.frame(line = i, literal = lit, text = txt, stringsAsFactors = FALSE)
  nums <- function(s) {
    m <- gregexpr(.hld_num, s, perl = TRUE)
    regmatches(s, m)[[1L]]
  }
  if (js) {
    for (i in seq_along(lines)) {
      ln <- lines[i]
      if (grepl("^\\s*(//|/\\*|\\*)", ln) || grepl("data-fixed=[\"'][^\"']+[\"']", ln)) next
      strs <- regmatches(ln, gregexpr("'(?:[^'\\\\]|\\\\.)*'|\"(?:[^\"\\\\]|\\\\.)*\"", ln, perl = TRUE))[[1L]]
      for (s in strs) {
        body <- substr(s, 2L, nchar(s) - 1L)
        words <- regmatches(body, gregexpr("[A-Za-z]{2,}", body))[[1L]]
        n <- nums(body)
        if (length(words) >= 2L && length(n) > 0L) add(i, n[[1L]], ln)
      }
    }
  } else {
    hdr <- which(trimws(lines) == "---")
    if (length(hdr) >= 2L && hdr[1L] == 1L) lines[seq_len(hdr[2L])] <- ""
    fence <- FALSE
    for (i in seq_along(lines)) {
      ln <- lines[i]
      if (grepl("^\\s*```", ln)) { fence <- !fence; next }
      if (fence) next
      # an element the author has justified, with its content
      ln <- gsub("<(\\w+)[^>]*data-fixed=\"[^\"]+\"[^>]*>.*?</\\1>", "", ln, perl = TRUE)
      ln <- gsub("<(\\w+)[^>]*data-fact=\"[^\"]*\"[^>]*>.*?</\\1>", "", ln, perl = TRUE)
      attrs <- regmatches(ln, gregexpr("(?:title|aria-label|alt)=\"[^\"]*\"", ln, perl = TRUE))[[1L]]
      vis <- gsub("<[^>]*>", " ", ln)
      vis <- gsub("\\]\\([^)]*\\)", "]", vis)
      vis <- gsub("https?://\\S+", "", vis)
      vis <- gsub("`[^`]*`", "", vis)
      vis <- gsub("&#?\\w+;", "", vis)
      vis <- paste(c(vis, gsub("^[^=]+=\"|\"$", "", attrs)), collapse = " ")
      for (n in nums(vis)) add(i, n, lines[i])
    }
  }
  if (length(out) == 0L) return(data.frame(line = integer(), literal = character(), text = character(), stringsAsFactors = FALSE))
  do.call(rbind, out)
}
