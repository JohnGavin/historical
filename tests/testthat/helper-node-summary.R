# Reads the summary of a `node --test` run (lines such as "ℹ pass 22", "ℹ fail 0"). The count is
# parsed, never hard-coded: it changes whenever a node test is added. A run with no summary line,
# a "fail" above 0, or a "pass" of 0 is not a pass.
node_summary <- function(out) {
  txt <- paste(out, collapse = "\n")
  grab <- function(key) {
    m <- regmatches(txt, regexec(paste0("(?m)^\\S*\\s*", key, " ([0-9]+)\\s*$"), txt, perl = TRUE))[[1]]
    if (length(m) == 2L) as.integer(m[2]) else NA_integer_
  }
  c(pass = grab("pass"), fail = grab("fail"))
}

node_ok <- function(out) {
  s <- node_summary(out)
  !anyNA(s) && s[["fail"]] == 0L && s[["pass"]] > 0L
}

expect_node_summary <- function(out) {
  testthat::expect_true(
    node_ok(out),
    info = paste(c("no clean 'pass N' / 'fail 0' summary in the node output:", utils::tail(out, 12)), collapse = "\n")
  )
}
