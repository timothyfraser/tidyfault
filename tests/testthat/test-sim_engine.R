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

exponential_table = function() {
  r = it_security_outcomes_rates
  tibble::tibble(event = r$event, dist = "exponential", p1 = r$lambda, p2 = NA_real_)
}

mixed_table = function() {
  tab = exponential_table()
  tab$dist[1:3] = "weibull"
  tab$p1[1:3] = 20000
  tab$p2[1:3] = 1.5
  tab$dist[4:5] = "lognormal"
  tab$p1[4:5] = 20000
  tab$p2[4:5] = 0.5
  tab$dist[6] = "normal"
  tab$p1[6] = 30000
  tab$p2[6] = 5000
  tab
}

run_both = function(f, data, time, ...) {
  go = function() {
    set.seed(99)
    out = quantify_sim(f, data, time = time, n = 20000, binomial = TRUE, ...)
    list(out = out, state = .Random.seed)
  }
  whole = go()
  by_event = withr::with_options(list(tidyfault.draw_bytes = 0), go())
  list(whole = whole, by_event = by_event)
}

test_that("a run too large for its draws is the same run, event by event", {
  f = it_security_f()
  tables = list(exponential = exponential_table(), mixed = mixed_table())
  for (name in names(tables)) {
    for (cv in c(0.2, 0)) for (keep in c(FALSE, TRUE)) {
      r = run_both(f, tables[[name]], time = 8760, cv = cv, keep_events = keep)
      expect_identical(r$by_event, r$whole)
    }
    share = mean(run_both(f, tables[[name]], 8760)$whole$out$top)
    expect_gt(share, 0.01)
    expect_lt(share, 0.2)
  }
})

test_that("the event-by-event run holds for three times, and with a seed", {
  f = it_security_f()
  times = c(100, 8760, 20000)
  once = quantify_sim(f, mixed_table(), time = times, n = 20000, seed = 3, binomial = TRUE,
                      keep_events = TRUE)
  by_event = withr::with_options(list(tidyfault.draw_bytes = 0),
    quantify_sim(f, mixed_table(), time = times, n = 20000, seed = 3, binomial = TRUE,
                 keep_events = TRUE))
  expect_identical(by_event, once)
  expect_type(by_event$top, "logical")
  expect_type(by_event$DA, "integer")
})

test_that("the block size does not change an event-by-event run", {
  f = it_security_f()
  withr::local_options(tidyfault.draw_bytes = 0)
  whole = quantify_sim(f, mixed_table(), time = 8760, n = 5000, seed = 1, binomial = TRUE)
  withr::local_options(tidyfault.chunk_rows = 37)
  expect_identical(quantify_sim(f, mixed_table(), time = 8760, n = 5000, seed = 1,
                                binomial = TRUE), whole)
})

test_that("another normal generator stops an event-by-event run", {
  f = it_security_f()
  withr::local_options(tidyfault.draw_bytes = 0)
  withr::defer(RNGkind(normal.kind = "Inversion"))
  RNGkind(normal.kind = "Box-Muller")
  expect_error(quantify_sim(f, exponential_table(), time = 8760, n = 100, seed = 1, binomial = TRUE),
               "Simulations this large need R's default normal generator", fixed = TRUE)
})

test_that("a run with no uncertainty draws is not changed by the threshold", {
  f = it_security_f()
  rates = it_security_rates()
  whole = quantify_ci(f, rates, time = 8760, n = 100, seed = 1)
  expect_identical(withr::with_options(list(tidyfault.draw_bytes = 0),
                     quantify_ci(f, rates, time = 8760, n = 100, seed = 1)), whole)
})
