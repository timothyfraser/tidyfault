ref_rows = data.frame(
  dist = c("weibull", "weibull", "weibull", "gamma", "lognormal", "lognormal", "normal"),
  p1 = c(10000, 10000, 10000, 1e-4, 10000, 10000, 10000),
  p2 = c(0.7, 1.5, 3, 2, 0.5, 1.5, 2000),
  p = c(0.5981, 0.5595, 0.4894, 0.2187, 0.3956, 0.4648, 0.2676),
  p_half = c(0.4294, 0.2516, 0.0806, 0.0720, 0.0494, 0.2910, 0.0025)
)

test_that("life_prob() reproduces the reference values", {
  for (i in seq_len(nrow(ref_rows))) {
    r = ref_rows[i, ]
    expect_lt(abs(life_prob(r$dist, 8760, r$p1, r$p2) - r$p), 1e-4)
    expect_lt(abs(life_prob(r$dist, 8760, r$p1, r$p2, mult = 0.5) - r$p_half), 1e-4)
  }
  expect_equal(life_prob("exponential", 8760, 1e-4), 0.5836, tolerance = 1e-4)
  expect_equal(life_prob("exponential", 8760, 1e-4, mult = 0.5), 0.3547, tolerance = 1e-4)
})

test_that("shape 1 equals the exponential", {
  t = c(0, 100, 8760, 87600)
  expect_equal(life_prob("weibull", t, 10000, 1), stats::pexp(t, 1e-4))
  expect_equal(life_prob("gamma", t, 1e-4, 1), stats::pexp(t, 1e-4))
})

test_that("the lognormal is 0.5 at its median", {
  expect_equal(life_prob("lognormal", 10000, 10000, 0.7), 0.5)
})

test_that("a factor a equals time a * t", {
  for (i in seq_len(nrow(ref_rows))) {
    r = ref_rows[i, ]
    expect_equal(
      life_prob(r$dist, 8760, r$p1, r$p2, mult = 0.3),
      life_prob(r$dist, 2628, r$p1, r$p2, mult = 1)
    )
  }
})

test_that("a factor of 0 gives 0, and time 0 gives the mass before zero", {
  for (i in seq_len(nrow(ref_rows))) {
    r = ref_rows[i, ]
    expect_equal(life_prob(r$dist, 8760, r$p1, r$p2, mult = 0), 0)
    expect_equal(
      life_prob(r$dist, 0, r$p1, r$p2),
      if (r$dist == "normal") stats::pnorm(-r$p1 / r$p2) else 0
    )
  }
  expect_equal(life_prob("weibull", c(1, 2), 10, 2, mult = c(0, 1)), c(0, stats::pweibull(2, 2, 10)))
})

test_that("very small probabilities do not round to zero", {
  expect_equal(life_prob("weibull", 1e-3, 1e4, 3), stats::pweibull(1e-3, 3, 1e4))
  expect_gt(life_prob("weibull", 1e-3, 1e4, 3), 0)
  expect_equal(life_prob("lognormal", 1, 1e4, 0.5, mult = 2), stats::plnorm(1, log(5000), 0.5))
})

test_that("a mixed call over 1e5 rows returns no NA and recycles", {
  n = 1e5
  m = matrix(runif(n * 4, 0, 2), n, 4)
  tm = rep(c(0, 100, 8760, 87600), length.out = n)
  out = cbind(
    life_prob("weibull", tm, 1e4, 1.5, mult = m[, 1], K = m[, 2]),
    life_prob("gamma", tm, 1e-4, 2, mult = m[, 3]),
    life_prob("lognormal", tm, 1e4, 0.5, K = m[, 4]),
    life_prob("normal", 8760, 1e4, 2000, mult = m[, 1])
  )
  expect_false(anyNA(out))
  expect_true(all(out >= 0 & out <= 1))
  expect_equal(nrow(out), n)
})

test_that("life_cdf() does not warn", {
  expect_no_warning(life_cdf("normal", 100, 1, 1, 5))
})

test_that("check_life() warns once, naming the low normal events", {
  expect_warning(
    check_life(c("A", "B", "C"), c("normal", "normal", "weibull"), c(5, 2, 1), c(1, 1, 1)),
    "B"
  )
  w = testthat::capture_warnings(
    check_life(c("A", "B", "C"), c("normal", "normal", "normal"), c(5, 2, 1), c(1, 1, 1))
  )
  expect_length(w, 1)
  expect_match(w, "B, C")
  expect_no_warning(check_life("A", "normal", 3, 1))
  expect_no_warning(check_life("A", "exponential", 1e-4, NA))
})

test_that("quantify_ci() runs end to end on a table with every distribution", {
  testthat::local_mocked_bindings(
    read_event_table = function(data, f) {
      d = data[data$event %in% methods::formalArgs(f), , drop = FALSE]
      list(events = as.character(d$event), dist = as.character(d$dist),
           p1 = as.numeric(d$p1), p2 = as.numeric(d$p2))
    }
  )
  f = it_security_f()
  r = it_security_outcomes_rates
  tab = tibble::tibble(event = r$event, dist = "exponential", p1 = r$lambda, p2 = NA_real_)
  kinds = c("weibull", "gamma", "lognormal", "normal")
  for (i in seq_along(kinds)) {
    tab$dist[i] = kinds[i]
    tab$p1[i] = if (kinds[i] == "gamma") 1e-4 else 10000
    tab$p2[i] = if (kinds[i] == "normal") 2000 else 1.5
  }
  out = quantify_ci(f, tab, time = 8760, n = 100, seed = 1)
  expect_false(anyNA(out))
  expect_true(all(out$p_top > 0 & out$p_top < 1))
})
