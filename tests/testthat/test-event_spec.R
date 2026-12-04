# The event-table readers and the non-exponential distributions are separate
# pieces; these tests stand in small, correct versions of them.
mock_table = function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    read_event_table = function(data, f) {
      d = data[data$event %in% methods::formalArgs(f), , drop = FALSE]
      p2 = if ("p2" %in% names(d)) as.numeric(d$p2) else rep(NA_real_, nrow(d))
      list(events = as.character(d$event), dist = as.character(d$dist),
           p1 = as.numeric(d$p1), p2 = p2)
    },
    life_cdf = function(dist, time, a, p1, p2) {
      switch(dist,
        weibull = stats::pweibull(time, shape = p2, scale = p1 / a),
        gamma = stats::pgamma(time, shape = p2, rate = a * p1),
        lognormal = stats::plnorm(time, meanlog = log(p1 / a), sdlog = p2),
        normal = stats::pnorm(time, mean = p1 / a, sd = p2 / a))
    },
    draw_binary = function(f, P, u, keep_events = FALSE) {
      failed = vapply(seq_len(ncol(P)), function(j) as.integer(u[, j] < P[, j]),
                      integer(nrow(P)))
      colnames(failed) = colnames(P)
      list(top = as.logical(do.call(f, as.data.frame(failed))),
           events = if (keep_events) failed)
    },
    .env = env
  )
}

events_of = function(f) methods::formalArgs(f)

event_table = function(dist = "exponential", p2 = NA_real_) {
  r = it_security_outcomes_rates
  tibble::tibble(event = r$event, dist = dist, p1 = r$lambda, p2 = p2)
}

test_that("an exponential event table equals the wide rates in all four functions", {
  mock_table()
  f = it_security_f()
  tab = event_table()
  rates = it_security_rates()
  expect_identical(quantify_ci(f, tab, time = 8760, n = 100, seed = 1),
                   dplyr::select(quantify_ci(f, rates, time = 8760, n = 100, seed = 1), -any_of("scenario")))
  expect_identical(quantify_sim(f, tab, time = c(100, 8760), n = 50, seed = 1),
                   quantify_sim(f, rates, time = c(100, 8760), n = 50, seed = 1))
  expect_identical(quantify_if(f, tab, cut = 0.5, time = 8760, ci = TRUE, n = 50, seed = 1),
                   quantify_if(f, rates, cut = 0.5, time = 8760, ci = TRUE, n = 50, seed = 1))
  scenarios = list("Fix" = c(MN = 0.1), "Both" = c(MN = 0.1, PO = 0.5))
  expect_identical(
    do.call(quantify_when, c(list(f, tab, time = c(100, 8760), n = 50, seed = 1), scenarios)),
    do.call(quantify_when, c(list(f, rates, time = c(100, 8760), n = 50, seed = 1), scenarios)))
})

test_that("a multiplier of 0.5 on a Weibull event divides its life, and 0 never fails", {
  mock_table()
  f = it_security_f()
  tab = event_table()
  tab$dist[tab$event == "MN"] = "weibull"
  tab$p1[tab$event == "MN"] = 10000
  tab$p2[tab$event == "MN"] = 1.5
  t = 8760
  expect_equal(life_prob("weibull", t, 10000, 1.5, mult = 0.5),
               stats::pweibull(t, shape = 1.5, scale = 20000))
  expect_equal(life_prob("weibull", t, 10000, 1.5, mult = 0), 0)

  out = quantify_when(f, tab, "Half" = c(MN = 0.5), "Off" = c(MN = 0), time = t, ci = FALSE)
  spec = event_spec(f, tab, t)
  mn = match("MN", spec$events)
  by_hand = function(a) {
    p = vapply(seq_along(spec$events), function(j)
      if (j == mn) life_prob("weibull", t, 10000, 1.5, mult = a)
      else stats::pexp(t, spec$p1[1, j]), numeric(1))
    quantify(f, newdata = stats::setNames(as.list(p), spec$events), prob = TRUE)
  }
  expect_equal(out$p_top, c(by_hand(1), by_hand(0.5), by_hand(0)))
})

test_that("quantify_if() cuts an event table through its rate factor", {
  mock_table()
  f = it_security_f()
  tab = event_table()
  tab$dist[tab$event == "PO"] = "lognormal"
  tab$p1[tab$event == "PO"] = 10000
  tab$p2[tab$event == "PO"] = 0.5
  out = quantify_if(f, tab, cut = 1, time = 8760, events = "PO")
  expect_equal(out$event, "PO")
  expect_lt(out$p_top, out$baseline)
  expect_gt(out$p_top, 0)   # the other events still fail
})

test_that("the binomial branch returns the top event and the events, in any block size", {
  mock_table()
  f = it_security_f()
  tab = event_table()
  tab$dist[tab$event == "MN"] = "weibull"
  tab$p1[tab$event == "MN"] = 10000
  tab$p2[tab$event == "MN"] = 1.5
  grid = c(100, 8760, 87600)
  run = function(rows) {
    withr::local_options(tidyfault.chunk_rows = rows)
    quantify_sim(f, tab, time = grid, n = 300, seed = 2, binomial = TRUE, keep_events = TRUE)
  }
  small = run(1e3)
  expect_identical(run(1e5), small)
  expect_identical(nrow(small), 3L * 300L)
  expect_identical(small$time, rep(grid, each = 300))
  expect_identical(small$sim, rep(1:300, times = 3))
  expect_true(all(as.matrix(small[events_of(f)]) %in% 0:1))
  # The top event agrees with the tree applied to the drawn events.
  expect_identical(small$top, as.logical(do.call(f, as.list(small[events_of(f)]))))
  # A failed event stays failed: later times fail at least the earlier events.
  by_time = split(small[events_of(f)], small$time)
  expect_true(all(by_time[[2]] >= by_time[[1]]) && all(by_time[[3]] >= by_time[[2]]))
  expect_false("MN" %in% names(quantify_sim(f, tab, time = 1, n = 5, binomial = TRUE)))
})

test_that("an event table without `time` is an error", {
  mock_table()
  f = it_security_f()
  tab = event_table()
  expect_error(quantify_ci(f, tab), "needs `time`")
  expect_error(quantify_if(f, tab), "needs `time`")
  expect_error(quantify_when(f, tab, "Fix" = c(MN = 0.1), time = NULL), "finite")
})
