testthat::local_edition(3)

# Replay of the frozen merge (#1246) on real data: every committed weekly version of
# data/raw/commodities.parquet up to the 2026-12-19 commit, read from git history at
# test time (scripts/replay_commodities_merge.R). Each committed version was that
# week's live reply, so this shows how the rules would have classed every
# series-week. The end commit is pinned so the expected counts do not move as new
# weekly versions are committed. The tolerance is the committed one.
#
# Expected (measured by the plan reviewer and reproduced here, 1,221 series-weeks):
#   pairwise: B 1 (CC=F 2026-12-19), C 1,218, D 1 (PDBC 2026-12-12, ratio about 0.750),
#             E 1 (GC=F 2026-09-19)
#   chained, GC=F never accepted: B 1, C 1,205, D 1, E 14
#   chained with pending revisions carried (fm_confirm, the weekly fetch since the
#   auto-accept change): GC=F PENDING at 2026-09-19_10d74a4 (1,509 revised values),
#   auto-accepted at 2026-09-26_2516ff0, nothing else accepted, final GC=F equal to
#   the last version (6,602 rows): B 1, C 1,217, D 1, E 2

source(here::here("scripts", "replay_commodities_merge.R"))

RPL_END <- "0de46bde08c144357698db56d4afcf5810937038"   # data: commodities 2026-12-19

.rpl_versions <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- rcm_load_versions(here::here(), RPL_END)
    cache
  }
})
.rpl_skip <- function() {
  why <- rcm_history_problem(here::here(), RPL_END)
  if (!is.null(why)) testthat::skip(paste("git history of the commodity file unavailable:", why))
}
.rpl_tol <- function() fm_read_tolerance(here::here("data", "data_tolerance.tsv"), "commodities")
.rpl_counts <- function(r) {
  tab <- table(factor(r$rule, levels = c("A", "B", "C", "D", "E", "new")))
  stats::setNames(as.integer(tab), names(tab))
}

test_that("pairwise replay classes the three known events as measured, every other series-week C", {
  .rpl_skip()
  v <- .rpl_versions()
  expect_length(v, 34L)
  r <- rcm_replay(v, .rpl_tol(), "pair")
  expect_identical(nrow(r), 1221L)
  expect_identical(.rpl_counts(r), c(A = 0L, B = 1L, C = 1218L, D = 1L, E = 1L, new = 0L))
  odd <- r[r$rule != "C", ]
  odd <- odd[order(odd$to), ]
  expect_identical(paste(odd$to, odd$series_id, odd$rule),
                   c("2026-09-19_10d74a4 GC=F E", "2026-12-12_0e740f6 PDBC D",
                     "2026-12-19_0de46bd CC=F B"))
  pdbc <- odd[odd$series_id == "PDBC", ]
  expect_equal(pdbc$ratio, 0.75, tolerance = 1e-3)
  expect_identical(pdbc$break_date, "2026-12-03")
  expect_identical(odd$rows_reply[odd$series_id == "CC=F"], 1L)
})

test_that("chained replay: GC=F stays held every week until it is accepted, then is replaced", {
  .rpl_skip()
  v <- .rpl_versions()
  tol <- .rpl_tol()
  r <- rcm_replay(v, tol, "chain")
  expect_identical(.rpl_counts(r), c(A = 0L, B = 1L, C = 1205L, D = 1L, E = 14L, new = 0L))
  expect_true(all(r$series_id[r$rule == "E"] == "GC=F"))
  st <- attr(r, "state")
  expect_identical(max(st$date[st$series_id == "GC=F"]), as.Date("2026-09-11"))   # held
  expect_identical(sum(st$series_id == "CC=F"), 6758L)                            # collapse held

  acc_week <- "2026-10-03_d7fa4dd"
  ra <- rcm_replay(v, tol, "chain", accept = stats::setNames(list("GC=F"), acc_week))
  g <- ra[ra$series_id == "GC=F", ]
  g <- g[order(g$to), ]
  at <- which(g$to == acc_week)
  expect_length(at, 1L)   # the label exists, so a label-format change fails here, readably
  expect_true(all(g$rule[seq_len(at - 1L)][g$to[seq_len(at - 1L)] >= "2026-09-19"] == "E"))
  expect_identical(unlist(g[at, c("rule", "verdict", "label", "accept")], use.names = FALSE),
                   c("E", "PASS", "accepted", "applied"))
  expect_identical(g$rows_written[at], g$rows_reply[at])
  expect_true(all(g$rule[g$to > acc_week] == "C"))
  st2 <- attr(ra, "state")
  last <- v[[length(v)]]
  expect_identical(max(st2$date[st2$series_id == "GC=F"]), max(last$date[last$series_id == "GC=F"]))
})

test_that("chained replay with pending carried: GC=F pending one week, auto-accepted the next, nothing else accepted", {
  .rpl_skip()
  v <- .rpl_versions()
  tol <- .rpl_tol()
  r <- rcm_replay_confirm(v, tol)
  expect_identical(nrow(r), 1221L)
  expect_identical(.rpl_counts(r), c(A = 0L, B = 1L, C = 1217L, D = 1L, E = 2L, new = 0L))
  odd <- r[r$rule != "C" | r$label != "merged", ]
  odd <- odd[order(odd$to, odd$series_id), ]
  expect_identical(paste(odd$to, odd$series_id, odd$verdict, odd$label),
                   c("2026-09-19_10d74a4 GC=F PENDING revision pending",
                     "2026-09-26_2516ff0 GC=F PASS auto-accepted",
                     "2026-12-12_0e740f6 PDBC PASS re-based",
                     "2026-12-19_0de46bd CC=F FAIL collapse"))
  expect_identical(odd$rows_revised[odd$series_id == "GC=F"], c(1509L, 1509L))
  led <- attr(r, "ledger")
  expect_identical(nrow(led), 1L)
  expect_identical(unlist(led[c("accepted_at", "series_id", "how", "first_seen", "rows_revised")],
                          use.names = FALSE),
                   c("2026-09-26", "GC=F", "auto", "2026-09-19", "1509"))
  expect_identical(nrow(attr(r, "pending")), 0L)
  st <- attr(r, "state")
  last <- v[[length(v)]]
  g <- st[st$series_id == "GC=F", ]
  g <- g[order(g$date), ]
  l <- last[last$series_id == "GC=F", ]
  l <- l[order(l$date), ]
  expect_identical(nrow(g), 6602L)
  expect_identical(g$date, l$date)
  expect_true(all(abs(g$value - l$value) / abs(l$value) <= tol))
})
