tree_f = function() formulate("A + B")

tab = function(...) {
  tibble::tibble(event = c("A", "B"), dist = "exponential", p1 = c(1e-4, 2e-4),
                 p2 = NA_real_) %>% dplyr::mutate(...)
}

test_that("a table is read in the order of its rows", {
  f = tree_f()
  out = read_event_table(tab(), f)
  expect_named(out, c("events", "dist", "p1", "p2"))
  expect_identical(out$events, c("A", "B"))
  expect_identical(out$p1, c(1e-4, 2e-4))
  expect_identical(out$p2, c(NA_real_, NA_real_))
  rev = read_event_table(tab()[2:1, ], f)
  expect_identical(rev$events, c("B", "A"))
  expect_identical(rev$p1, c(2e-4, 1e-4))
})

test_that("extra rows, extra columns, a missing p2, factors and groups work", {
  f = tree_f()
  ref = read_event_table(tab(), f)
  extra = dplyr::bind_rows(tab(), tibble::tibble(event = "Z", dist = "nonsense", p1 = -1))
  expect_identical(read_event_table(extra, f), ref)
  expect_identical(read_event_table(tab(note = "x", unit = "1/h"), f), ref)
  expect_identical(read_event_table(tab()[c("event", "dist", "p1")], f), ref)
  expect_identical(read_event_table(tab(p2 = NA), f), ref)
  expect_identical(read_event_table(tab(event = factor(event), dist = factor(dist)), f), ref)
  expect_identical(read_event_table(dplyr::group_by(tab(), dist), f), ref)
  dt = structure(as.data.frame(tab()), class = c("data.table", "data.frame"))
  expect_identical(read_event_table(dt, f), ref)
})

test_that("dist matches case-insensitively and all five are read", {
  f = tree_f()
  d = tibble::tibble(event = c("A", "B"), dist = c("Weibull", "LOGNORMAL"),
                     p1 = c(1e4, 1e4), p2 = c(1.5, 0.5))
  out = read_event_table(d, f)
  expect_identical(out$dist, c("weibull", "lognormal"))
  expect_identical(out$p2, c(1.5, 0.5))
  for (nm in c("gamma", "normal")) {
    d = tibble::tibble(event = c("A", "B"), dist = nm, p1 = c(1e-4, 1e4), p2 = 2)
    expect_identical(read_event_table(d, f)$dist, c(nm, nm))
  }
})

test_that("p2 is ignored and returned as NA for the exponential", {
  d = tab(p2 = c(5, -3))
  expect_identical(read_event_table(d, tree_f())$p2, c(NA_real_, NA_real_))
})

test_that("a rate of zero is allowed for the exponential and gamma only", {
  f = tree_f()
  expect_identical(read_event_table(tab(p1 = c(0, 1e-4)), f)$p1, c(0, 1e-4))
  g = tibble::tibble(event = c("A", "B"), dist = "gamma", p1 = c(0, 1e-4), p2 = 2)
  expect_identical(read_event_table(g, f)$p1, c(0, 1e-4))
  w = tab(dist = "weibull", p1 = c(0, 1e4), p2 = 2)
  expect_error(read_event_table(w, f), "above zero for a life.*: A\\.")
})

test_that("each rule has its own error naming the events", {
  f = tree_f()
  expect_error(read_event_table(tab()[1, ], f), "no row.*: B\\. Add")
  expect_error(read_event_table(dplyr::bind_rows(tab(), tab()[1, ]), f),
               "more than one row.*: A\\. Keep")
  expect_error(read_event_table(tab(dist = c("exponential", "pareto")), f),
               "Unknown `dist` for: B.*\"exponential\", \"weibull\", \"gamma\", \"lognormal\", \"normal\"")
  expect_error(read_event_table(tab(dist = c(NA, "gamma")), f), "Unknown `dist` for: A")
  expect_error(read_event_table(tab(p1 = c(-1, 1)), f), "p1.*Fix it for: A\\.")
  expect_error(read_event_table(tab(p1 = c(1, NA)), f), "p1.*Fix it for: B\\.")
  expect_error(read_event_table(tab(p1 = c(1, Inf)), f), "p1.*Fix it for: B\\.")
  expect_error(read_event_table(tab(p1 = c("1", "2")), f), "`p1` must be a numeric")
  w = tab(dist = c("weibull", "exponential"), p1 = 1e4)
  expect_error(read_event_table(w, f), "p2.*Fix it for: A\\.")
  w = tab(dist = "normal", p1 = 1e4, p2 = c(0, 5))
  expect_error(read_event_table(w, f), "p2.*Fix it for: A\\.")
  w = tab(dist = "gamma", p2 = c(2, Inf))
  expect_error(read_event_table(w, f), "p2.*Fix it for: B\\.")
  w = tab(dist = "weibull")[c("event", "dist", "p1")]
  expect_error(read_event_table(w, f), "p2.*A, B")
})

test_that("reordering the rows changes the draws and nothing else", {
  f = it_security_f()
  r = it_security_outcomes_rates
  a = tibble::tibble(event = r$event, dist = "exponential", p1 = r$lambda, p2 = NA_real_)
  b = a[rev(seq_len(nrow(a))), ]
  p = quantify_ci(f, a, time = 8760, cv = 0, n = 200, seed = 1)
  q = quantify_ci(f, b, time = 8760, cv = 0, n = 200, seed = 1)
  expect_identical(p$p_top, q$p_top)
  expect_false(is.null(p$p_top))
  p = quantify_ci(f, a, time = 8760, cv = 0.2, n = 200, seed = 1)
  q = quantify_ci(f, b, time = 8760, cv = 0.2, n = 200, seed = 1)
  expect_false(isTRUE(all.equal(p$lower, q$lower)))
})
