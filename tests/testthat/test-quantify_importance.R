f3 = function(A, B, C) (A * B) + (A * C)
p3 = c(A = 0.5, B = 0.5, C = 0.5)

test_that("quantify_importance() gives the textbook values on A(B + C)", {
  out = quantify_importance(f3, p3)
  expect_named(out, c("event", "p", "birnbaum", "criticality", "fussell_vesely", "raw", "rrw"))
  expect_equal(out$event, c("A", "B", "C"))
  expect_equal(out$birnbaum, c(0.75, 0.25, 0.25))
  expect_equal(out$fussell_vesely[-1], 1 - 1 / out$rrw[-1])
  expect_equal(out$fussell_vesely[1], 1)
  expect_true(is.na(out$rrw[1]))
  P = quantify(f3, p3, prob = TRUE)
  expect_equal(out$criticality, out$birnbaum * out$p / P)
})

test_that("birnbaum equals the numerical derivative", {
  p = c(A = 0.3, B = 0.2, C = 0.6)
  out = quantify_importance(f3, p)
  h = 1e-4
  for (e in names(p)) {
    up = dn = p
    up[e] = p[e] + h
    dn[e] = p[e] - h
    d = (quantify(f3, up, prob = TRUE) - quantify(f3, dn, prob = TRUE)) / (2 * h)
    expect_equal(out$birnbaum[out$event == e], unname(d), tolerance = 1e-8)
  }
})

test_that("raw of an event in an AND of events is 1 / p", {
  g = function(A, B, C) A * B * C
  p = c(A = 0.1, B = 0.2, C = 0.4)
  out = quantify_importance(g, p)
  expect_equal(out$raw, 1 / out$p)
})

test_that("a zero probability gives NA ratios and no warning", {
  expect_no_warning(out <- quantify_importance(f3, c(A = 0, B = 0.5, C = 0.5)))
  expect_true(all(is.na(out$criticality)))
  expect_true(all(is.na(out$fussell_vesely)))
  expect_true(all(is.na(out$raw)))
  g = function(A, B) A * B
  expect_no_warning(out <- quantify_importance(g, c(A = 0.5, B = 0.5)))
  expect_true(all(is.na(out$rrw)))
})

test_that("rates with time, sorting, events and ties", {
  f = it_security_f()
  rates = it_security_rates()
  out = quantify_importance(f, rates, time = 8760)
  expect_false(is.unsorted(rev(out$birnbaum)))
  expect_equal(out$p, unname(stats::pexp(8760, unlist(rates))[out$event]))
  two = quantify_importance(f, rates, time = 8760, events = c("PO", "MN"))
  expect_setequal(two$event, c("PO", "MN"))
  expect_equal(two, out[out$event %in% c("PO", "MN"), ], ignore_attr = TRUE)
  tied = quantify_importance(f3, p3)
  expect_equal(tied$event, c("A", "B", "C"))
})

test_that("ci = TRUE adds intervals that bracket sensibly and are reproducible", {
  f = it_security_f()
  rates = it_security_rates()
  a = quantify_importance(f, rates, time = 8760, ci = TRUE, n = 100, seed = 1)
  b = quantify_importance(f, rates, time = 8760, ci = TRUE, n = 100, seed = 1)
  expect_identical(a, b)
  expect_true(all(c("birnbaum_lower", "birnbaum_upper", "rrw_lower", "rrw_upper") %in% names(a)))
  expect_true(all(a$birnbaum_lower <= a$birnbaum_upper))
  expect_true(all(a$birnbaum >= a$birnbaum_lower * 0.8 & a$birnbaum <= a$birnbaum_upper * 1.2))
  small = withr::with_options(list(tidyfault.chunk_rows = 50),
    quantify_importance(f, rates, time = 8760, ci = TRUE, n = 100, seed = 1))
  expect_equal(small, a)
})

test_that("ci = TRUE equals the draws done by hand", {
  rates = c(A = 1e-4, B = 2e-4, C = 3e-4)
  out = quantify_importance(f3, rates, time = 1000, ci = TRUE, n = 50, cv = 0.2, seed = 2,
                            level = 0.8)
  set.seed(2)
  K = pmax(1 + 0.2 * matrix(stats::rnorm(150), 50, 3), 0)
  P = stats::pexp(1000, K * rep(rates, each = 50))
  p1 = apply(P, 1, function(r) { r[1] = 1; quantify(f3, c(A = r[[1]], B = r[[2]], C = r[[3]]), prob = TRUE) })
  p0 = apply(P, 1, function(r) { r[1] = 0; quantify(f3, c(A = r[[1]], B = r[[2]], C = r[[3]]), prob = TRUE) })
  expect_equal(out$birnbaum_lower[out$event == "A"],
               unname(stats::quantile(p1 - p0, 0.1)))
  expect_equal(out$birnbaum_upper[out$event == "A"],
               unname(stats::quantile(p1 - p0, 0.9)))
})

test_that("an event table gives the same answer as the wide rates", {
  testthat::local_mocked_bindings(
    read_event_table = function(data, f) {
      d = data[data$event %in% methods::formalArgs(f), , drop = FALSE]
      list(events = as.character(d$event), dist = as.character(d$dist),
           p1 = as.numeric(d$p1), p2 = rep(NA_real_, nrow(d)))
    },
    life_cdf = function(dist, time, a, p1, p2) stats::pexp(time, a * p1)
  )
  f = it_security_f()
  r = it_security_outcomes_rates
  tab = tibble::tibble(event = r$event, dist = "exponential", p1 = r$lambda, p2 = NA_real_)
  expect_equal(quantify_importance(f, tab, time = 8760),
               quantify_importance(f, it_security_rates(), time = 8760))
  expect_error(quantify_importance(f, tab), "needs `time`")
})

test_that("bad arguments say what to do", {
  f = it_security_f()
  rates = it_security_rates()
  expect_error(quantify_importance(f, rates, time = 8760, ci = TRUE, n = 0), "`n`")
  expect_error(quantify_importance(f, it_security_probs, ci = TRUE), "needs `time`")
  expect_error(quantify_importance(f, rates, time = c(1, 2)), "single positive")
  expect_error(quantify_importance(f, rates, time = 8760, events = "ZZ"), "not basic events")
  expect_error(quantify_importance(f, rates, time = 8760, events = c("MN", "MN")), "repeat")
  expect_error(quantify_importance(f, rbind(rates, rates), time = 8760), "exactly one row")
  expect_error(quantify_importance(f, rates, time = 8760, ci = NA), "`ci`")
})

test_that("it stays fast on the IT security tree", {
  skip_on_cran()
  f = it_security_f()
  rates = it_security_rates()
  expect_lt(system.time(quantify_importance(f, rates, time = 8760))[["elapsed"]], 1)
  expect_lt(system.time(quantify_importance(f, rates, time = 8760, ci = TRUE, n = 1000,
                                            seed = 1))[["elapsed"]], 3)
})
