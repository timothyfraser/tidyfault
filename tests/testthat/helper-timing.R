# Wall-clock limits catch a slow path coming back. They hold on GitHub Actions
# and on a developer machine (NOT_CRAN=true), not on CRAN's shared or
# instrumented machines (valgrind runs the suite many times slower), so there
# only the results are checked.
expect_elapsed_below = function(elapsed, limit) {
  if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
    return(invisible(elapsed))
  }
  expect_lt(elapsed, limit)
}
