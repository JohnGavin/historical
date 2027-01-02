testthat::local_edition(3)

# The page docs/hyperliquid-data.{qmd,js,css,html} (Refs #1099). The page itself needs a browser; these are
# the facts a wrong edit would break and a browser check would catch late: the node tests of its pure
# functions, every data-fact key having a home, no hand-typed number, the pinned plotly tag, and every
# diagram node pointing at a line that still holds what the node names. Fixtures: helper-hl-dashboard.R.

.pg <- function(...) file.path(.hdf_root(), "docs", ...)
.pg_run <- function(args) {
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c(shQuote(file.path(.hdf_root(), "scripts", "hl_dashboard_build.R")), args),
                                  stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = out)
}

test_that("the page's node tests pass (pure functions; the page run against a stand-in browser; the site menu)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  test_files <- file.path(.hdf_root(), "tests", "hl_dashboard_page", c("page.test.mjs", "page_dom.test.mjs", "nav.test.mjs"))
  expect_true(all(file.exists(test_files)))
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_files)), stdout = TRUE, stderr = TRUE))
  expect_equal(attr(out, "status") %||% 0L, 0L, info = paste(out, collapse = "\n"))
  expect_node_summary(out)
})

test_that("every data-fact key of the rendered page, and every facts key the script reads, is a key the build writes", {
  skip_on_cran()
  out <- withr::local_tempdir()
  r <- .pg_run(c("make", paste0("--in=", .hdf_folder()), paste0("--out=", out),
                 paste0("--store=", file.path(withr::local_tempdir(), "store"))))
  expect_identical(r$status, 0L, info = paste(tail(r$out, 10), collapse = "\n"))
  facts_file <- file.path(out, "facts.json")
  ok <- .pg_run(c("check-facts", paste0("--page=", .pg("hyperliquid-data.html")), paste0("--facts=", facts_file)))
  expect_identical(ok$status, 0L, info = paste(ok$out, collapse = "\n"))
  # Planted fault: a page that names a fact the build does not write must fail, naming it.
  bad <- withr::local_tempfile(fileext = ".html")
  writeLines(c(readLines(.pg("hyperliquid-data.html"), warn = FALSE), '<span data-fact="no_such_fact"></span>'), bad)
  nok <- .pg_run(c("check-facts", paste0("--page=", bad), paste0("--facts=", facts_file)))
  expect_identical(nok$status, 1L)
  expect_match(paste(nok$out, collapse = " "), "no_such_fact")
  # The script reads some facts by name (S.facts.<key>); each must exist in the file the build writes.
  js <- paste(readLines(.pg("hyperliquid-data.js"), warn = FALSE), collapse = "\n")
  used <- unique(sub("^S\\.facts\\.", "", regmatches(js, gregexpr("S\\.facts\\.[a-z_0-9]+", js))[[1L]]))
  expect_gt(length(used), 5L)
  expect_setequal(setdiff(used, names(jsonlite::fromJSON(facts_file))), character())
  # ... and every file it names in getJson() is a file the build wrote: the eight fixed names, each one
  # listed as required, and the three per-pair families, whose name the script builds piece by piece.
  init <- regmatches(js, regexpr("\\[('[a-z_]+',? ?)+\\]\\.map\\(function \\(k\\) \\{ return getJson\\(k \\+ '\\.json'\\)", js))
  expect_length(init, 1L)
  fixed <- paste0(regmatches(init, gregexpr("(?<=')[a-z_]+(?=')", init, perl = TRUE))[[1L]], ".json")
  expect_setequal(fixed, HL_DASH_REQUIRED_FILES)
  built <- list.files(out)
  expect_true(all(fixed %in% built), info = paste(setdiff(fixed, built), collapse = ", "))
  families <- c("'peg_' + S.pair.key + '_' + grain + '.json'", "'liq_' + S.pair.key + '.json'",
                "'trades_' + S.pair.key + '_' + month + '.json'")
  for (f in families) expect_true(grepl(f, js, fixed = TRUE), info = f)
  expect_true(any(grepl("^peg_150_(1d|1h|15m)\\.json$", built)))
  expect_true("liq_150.json" %in% built)
  expect_true(any(grepl("^trades_150_[0-9]{4}-[0-9]{2}\\.json$", built)))
})

test_that("no number is typed into the page's text or script, and a planted one is found", {
  ok <- .pg_run(c("check-literals", paste0("--page=", .pg("hyperliquid-data.qmd")), paste0("--js=", .pg("hyperliquid-data.js"))))
  expect_identical(ok$status, 0L, info = paste(ok$out, collapse = "\n"))
  bad <- withr::local_tempfile(fileext = ".qmd")
  writeLines(c(readLines(.pg("hyperliquid-data.qmd"), warn = FALSE), "", "There are 42 markets on this page."), bad)
  nok <- .pg_run(c("check-literals", paste0("--page=", bad)))
  expect_identical(nok$status, 1L)
  expect_match(paste(nok$out, collapse = " "), "42")
})

test_that("the page loads the pinned plotly tag with its integrity hash and the bundled tippy", {
  html <- paste(readLines(.pg("hyperliquid-data.html"), warn = FALSE), collapse = "\n")
  tag <- regmatches(html, regexpr("<script[^>]*plotly-[^>]*>", html))
  expect_length(tag, 1L)
  expect_match(tag, "plotly-2\\.27\\.0\\.min\\.js")                       # an exact version, never "latest"
  expect_match(tag, 'integrity="sha384-[A-Za-z0-9+/]{64}"')
  expect_match(tag, 'crossorigin="anonymous"', fixed = TRUE)
  expect_match(html, "tippy.umd.min.js", fixed = TRUE)
  expect_match(html, "hyperliquid-data.js", fixed = TRUE)
  expect_false(grepl("plotly-latest", html, fixed = TRUE))
})

test_that("the site navigation reaches the page from the Data menu, and the inventory counts it", {
  nav <- paste(readLines(.pg("vignette-shared.js"), warn = FALSE), collapse = "\n")
  expect_match(nav, "hyperliquid-data.html", fixed = TRUE)
  inv <- readLines(.pg("DASHBOARDS.md"), warn = FALSE)
  expect_true(any(grepl("^\\| `hyperliquid-data.qmd`", inv)))
  expect_true(any(grepl("^\\| `hyperliquid.qmd`", inv)))                  # it had been left out of the inventory
  expect_match(inv[grepl("Current count", inv)][1L], "14 standalone dashboards")
})

test_that("each diagram node's line still holds the symbol it names", {
  source(file.path(.hdf_root(), "R", "diagram_node_links.R"), local = TRUE)
  links <- diagram_node_links()
  links <- links[grepl("^HLD_", links$node), ]
  expected <- c(HLD_SD = "HL_HIST_TABLES", HLD_SH = "HL_HIST_TABLES", HLD_S15 = "HL_HIST_TABLES",
                HLD_ST = "spot trades", HLD_STR = "spot trades", HLD_QR = "HLQ_RESULTS_COLS", HLD_WK = "COINS",
                HLD_DR = "hl_trades_drain_run", HLD_PC = "hl_pairs_listed", HLD_TC = "hl_tcov_check",
                HLD_WKL = "Quality report", HLD_Q7 = "hl_q7_peg_outliers", HLD_Q8 = "hl_q8_trades_vs_bars",
                HLD_QB = "hl_qr_build", HLD_TG = "dashboard_files", HLD_JF = "hl_dash_write",
                HLD_WF = "", HLD_PG = "hl-top-tabs", HLD_T1 = "card-quality", HLD_T2 = "card-peg",
                HLD_T3 = "card-depeg", HLD_T4 = "card-volume", HLD_T5 = "card-liq", HLD_T6 = "card-schema",
                HLD_HW = "title:", HLD_DB = "hyperliquid-data.qmd", HLD_NAV = "HD_SITE_NAV")
  expect_setequal(links$node, names(expected))
  for (i in seq_len(nrow(links))) {
    f <- file.path(.hdf_root(), links$file[i])
    if (!file.exists(f)) { expect_identical(links$node[i], "HLD_WF"); next }   # the workflow file arrives in the next commit
    ln <- readLines(f, warn = FALSE)
    expect_gte(length(ln), links$line[i])
    want <- expected[[links$node[i]]]
    expect_true(grepl(want, ln[links$line[i]], ignore.case = TRUE),
                info = sprintf("%s: %s line %d is %s", links$node[i], links$file[i], links$line[i], ln[links$line[i]]))
  }
  expect_snapshot(print(as.data.frame(links[, c("node", "file")]), row.names = FALSE))
})

test_that("the maximise guard lists every element with a job of its own", {
  js <- paste(readLines(.pg("hyperliquid-data.js"), warn = FALSE), collapse = "\n")
  line <- regmatches(js, regexpr("var NO_MAX = '[^']*'", js))
  expect_length(line, 1L)
  for (sel in c(".modebar", "rangeslider", "tr", "summary", "details", "a", "button:not(.hl-max)", "input", "select")) {
    expect_true(grepl(sel, line, fixed = TRUE), info = sel)
  }
  expect_snapshot(cat(line, "\n"))
})
