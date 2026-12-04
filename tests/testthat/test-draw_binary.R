times = seq(0, 87600, length.out = 21)

binary_run = function(n = 20000, ...) {
  quantify_sim(it_security_f(), it_security_rates(), time = times, n = n, seed = 1,
               binomial = TRUE, ...)
}

test_that("draw_binary() returns the top event and the 0/1 events", {
  f = it_security_f()
  ev = unlist(it_security_rates()) %>% names() %>% rev()
  P = matrix(c(1, 0), nrow = 2, ncol = 10, dimnames = list(NULL, ev))
  u = matrix(0.5, nrow = 2, ncol = 10)
  out = draw_binary(f, P, u, keep_events = TRUE)
  expect_equal(names(out), c("top", "events"))
  expect_type(out$events, "integer")
  expect_equal(colnames(out$events), ev)
  expect_equal(unname(out$events[, 1]), c(1L, 0L))
  expect_equal(length(out$top), 2)
  expect_null(draw_binary(f, P, u)$events)
})

test_that("events never recover and the top event stays once it has happened", {
  out = binary_run(keep_events = TRUE) %>% dplyr::arrange(sim, time)
  ev = setdiff(names(out), c("time", "sim", "top"))
  steps = out %>% dplyr::group_by(sim) %>%
    dplyr::summarise(dplyr::across(c(top, dplyr::all_of(ev)), \(x) min(diff(as.integer(x)))))
  expect_gte(min(unlist(steps[-1])), 0)
})

test_that("the events equal the exponential failure time being below the time", {
  n = 2000
  out = binary_run(n = n, keep_events = TRUE)
  rates = unlist(it_security_rates())
  k = length(rates)
  set.seed(1)
  z = matrix(rnorm(n * k), n, k)
  u = matrix(runif(n * k), n, k)
  K = pmax(1 + 0.2 * z, 0)
  for (j in seq_len(k)) {
    expected = as.integer(outer(stats::qexp(u[, j], rates[j] * K[, j]), times, "<"))
    expect_identical(out[[names(rates)[j]]], expected)
  }
})

test_that("the share of failed systems matches the exact probability", {
  n = 20000
  out = binary_run(n = n)
  share = tapply(out$top, out$time, mean)
  exact = quantify_sim(it_security_f(), it_security_rates(), time = times, n = n, seed = 1)
  p = tapply(exact$p_top, exact$time, mean)
  se = sqrt(p * (1 - p) / n)
  expect_true(all(abs(share - p) <= 4 * pmax(se, 1e-12)))
  expect_equal(unname(share[1]), 0)

  f = it_security_f()
  big = quantify_sim(f, it_security_rates(), time = 8760, n = 200000, cv = 0, seed = 1,
                     binomial = TRUE)
  exact0 = quantify_ci(f, it_security_rates(), time = 8760, cv = 0, n = 1)$p_top
  expect_lte(abs(mean(big$top) - exact0), 4 * sqrt(exact0 * (1 - exact0) / 200000))
})

test_that("the same seed gives the same table", {
  expect_identical(binary_run(n = 500, keep_events = TRUE),
                   binary_run(n = 500, keep_events = TRUE))
})

test_that("a scenario with lower probabilities never has an event the other lacks", {
  rates = it_security_rates()
  grid = scenario_table(unlist(rates), list(Fixed = c(MN = 0.1, PO = 0.1)))
  out = quantify_sim(it_security_f(), grid, time = times, n = 3000, seed = 2,
                     binomial = TRUE, keep_events = TRUE) %>%
    dplyr::select(-top) %>%
    tidyr::pivot_longer(-c(scenario, time, sim), names_to = "event", values_to = "x") %>%
    tidyr::pivot_wider(names_from = scenario, values_from = x)
  expect_true(all(out$Fixed <= out$Neither))
})

test_that("the size of a block never changes the table", {
  run = function(rows) {
    withr::local_options(tidyfault.chunk_rows = rows)
    binary_run(n = 2000, keep_events = TRUE)
  }
  expect_identical(run(1e3), run(1e5))
  expect_identical(run(333), run(1e5))
})
