# The event table, the life distributions and the simulated systems together.
wide_to_table = function() {
  dplyr::transmute(it_security_outcomes_rates, event, dist = "exponential", p1 = lambda, p2 = NA_real_)
}

mixed_table = function() {
  tab = wide_to_table()
  new = tibble::tribble(
    ~event, ~dist, ~p1, ~p2,
    "MN", "weibull", 35000, 1.5,
    "VS", "lognormal", 20000, 0.8,
    "WB", "normal", 40000, 8000,
    "IM", "gamma", 1e-4, 2
  )
  dplyr::rows_update(tab, new, by = "event")
}

# The answer by R's own distribution functions and the truth table.
by_hand = function(f, tab, time) {
  cdf = function(d, a, b) switch(d,
    exponential = pexp(time, a), weibull = pweibull(time, b, a), gamma = pgamma(time, b, a),
    lognormal = plnorm(time, log(a), b), normal = pnorm(time, a, b))
  p = stats::setNames(mapply(cdf, tab$dist, tab$p1, tab$p2), tab$event)
  quantify(f, tibble::as_tibble(as.list(p)), prob = TRUE, fast = FALSE)
}

test_that("an exponential event table gives the same results as a row of rates", {
  f = it_security_f()
  rates = it_security_rates()
  tab = wide_to_table()
  expect_identical(quantify_ci(f, tab, time = 8760, n = 200, seed = 1),
                   quantify_ci(f, rates, time = 8760, n = 200, seed = 1))
  expect_identical(quantify_when(f, tab, "Fix A" = c(MN = 0.1), time = c(0, 8760), n = 200, seed = 1),
                   quantify_when(f, rates, "Fix A" = c(MN = 0.1), time = c(0, 8760), n = 200, seed = 1))
  expect_identical(quantify_sim(f, tab, time = 8760, n = 200, seed = 1),
                   quantify_sim(f, rates, time = 8760, n = 200, seed = 1))
  expect_equal(quantify_if(f, tab, time = 8760), quantify_if(f, rates, time = 8760))
  expect_equal(quantify_importance(f, tab, time = 8760), quantify_importance(f, rates, time = 8760))
})

test_that("mixed life distributions match a hand calculation, and a fix slows the event", {
  f = it_security_f()
  tab = mixed_table()
  times = c(8760, 43800)
  expect_equal(quantify_ci(f, tab, time = times, cv = 0)$p_top,
               vapply(times, function(t) by_hand(f, tab, t), 1))

  # 0.1 divides a life by 0.1 and multiplies a rate by 0.1; time is unchanged.
  fixed = tab
  fixed$p1[fixed$event == "MN"] = 35000 / 0.1
  fixed$p1[fixed$event == "IM"] = 1e-4 * 0.1
  out = quantify_when(f, tab, "fix" = c(MN = 0.1, IM = 0.1), time = times, ci = FALSE)
  expect_equal(out$p_top[out$scenario == "fix"], vapply(times, function(t) by_hand(f, fixed, t), 1))
})

test_that("simulated systems match the exact curve and never un-fail", {
  f = it_security_f()
  tab = mixed_table()
  times = 8760 * 0:10
  n = 5000
  sims = quantify_sim(f, tab, time = times, n = n, cv = 0, seed = 2, binomial = TRUE)
  exact = quantify_ci(f, tab, time = times, cv = 0)$p_top
  top = matrix(sims$top, nrow = n)
  expect_true(all(abs(colMeans(top) - exact) <= 4 * sqrt(exact * (1 - exact) / n) + 1e-12))
  expect_false(any(apply(top, 1, function(x) any(diff(x) < 0))))
})
