# Shared helper for tests that `git init` and `git commit` inside a scratch
# (temp-dir) repository.
#
# A scratch repo must not depend on the machine it runs on. Two things in the
# surrounding environment can silently stop its commits from happening:
#   * a global `core.hooksPath` pointing at a pre-commit hook (for example an
#     identity gate that refuses commits whose author is not a given address);
#   * GIT_AUTHOR_* / GIT_COMMITTER_* environment variables, which override the
#     repo's own `user.email` / `user.name`.
# When the commit is refused the repo history is empty, and the test then fails
# on a query for history that never existed.
#
# `.init_scratch_git_repo()` therefore (1) initialises the repo, (2) gives it an
# empty, repo-specific hooks directory, and (3) sets the test identity in both
# the repo config and the environment for the duration of the calling test.
# It deliberately does not use `--no-verify` or any hook-bypass variable.

.scratch_git_identity <- function() {
  c(
    GIT_AUTHOR_NAME = "Test",
    GIT_AUTHOR_EMAIL = "test@example.com",
    GIT_COMMITTER_NAME = "Test",
    GIT_COMMITTER_EMAIL = "test@example.com"
  )
}

# `env` is the frame whose exit ends the identity override (the caller's
# test_that() block, by default).
.init_scratch_git_repo <- function(dir, env = parent.frame()) {
  system2("git", c("-C", dir, "init", "-q"))
  hooks_dir <- withr::local_tempdir(.local_envir = env)
  system2("git", c("-C", dir, "config", "core.hooksPath", hooks_dir))
  system2("git", c("-C", dir, "config", "user.email", "test@example.com"))
  system2("git", c("-C", dir, "config", "user.name", "Test"))
  withr::local_envvar(.scratch_git_identity(), .local_envir = env)
  invisible(dir)
}
