scenario_rates <- function() {
  rates = it_security_rates()
  scenario_table(unlist(rates), list(A = c(MN = 0.1), B = c(PO = 0.1), AB = c(MN = 0.1, PO = 0.1)))
}

test_that("the size of a block never changes the numbers", {
  f = it_security_f()
  grid = scenario_rates()
  times = seq(0, 87600, by = 4380)
  run = function(rows) {
    withr::local_options(tidyfault.chunk_rows = rows)
    list(quantify_ci(f, grid, time = times, n = 500, seed = 1),
         quantify_sim(f, grid, time = times, n = 500, seed = 1))
  }
  whole = run(Inf)
  expect_identical(run(1e3), whole)
  expect_identical(run(1e5), whole)
  expect_identical(run(37), whole)   # a block smaller than one cell
})

test_that("no block is larger than `tidyfault.chunk_rows`, even when one cell is", {
  f = it_security_f()
  withr::local_options(tidyfault.chunk_rows = 100)
  sizes = integer(0)
  real = cell_probs
  local_mocked_bindings(cell_probs = function(...) {
    P = real(...)
    sizes <<- c(sizes, nrow(P))
    P
  })
  quantify_ci(f, it_security_rates(), time = 8760, n = 250, seed = 1)
  expect_identical(sizes, c(100L, 100L, 50L))
  sizes = integer(0)
  quantify_sim(f, it_security_rates(), time = c(1, 8760), n = 250, seed = 1, binomial = TRUE)
  expect_identical(sizes, rep(c(100L, 100L, 50L), 2))
})

test_that("quantify_sim() returns the draws behind quantify_ci() and needs a time", {
  f = it_security_f()
  rates = it_security_rates()
  expect_identical(quantify_sim(f, rates, time = 8760, n = 200, seed = 1),
                   quantify_ci(f, rates, time = 8760, n = 200, seed = 1, draws = TRUE))
  expect_error(quantify_sim(f, rates), "needs `time`")
  expect_error(quantify_sim(f, rates, time = 1, keep_events = TRUE), "binomial = TRUE")
})

test_that("`cv` of 0 gives no interval, and a `cv` above 1/3 warns once", {
  f = it_security_f()
  rates = it_security_rates()
  out = quantify_ci(f, rates, time = 8760, n = 50, cv = 0)
  expect_identical(out$lower, out$p_top)
  expect_identical(out$upper, out$p_top)
  expect_length(testthat::capture_warnings(quantify_ci(f, rates, time = 1, n = 5, cv = 0.5)), 1)
  expect_no_warning(quantify_ci(f, rates, time = 1, n = 5, cv = 0.3))
})

test_that("quantify_ci() on probabilities warns once per session", {
  f = it_security_f()
  assign("no_time", FALSE, envir = session_flags)
  on.exit(assign("no_time", TRUE, envir = session_flags))
  expect_warning(quantify_ci(f, it_security_probs, n = 5), "will be removed")
  expect_no_warning(quantify_ci(f, it_security_probs, n = 5))
})
