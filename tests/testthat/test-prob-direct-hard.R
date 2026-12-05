formula_function = function(e, ev) {
  f = function() NULL
  formals(f) = stats::setNames(rep(list(quote(expr = )), length(ev)), ev)
  body(f) = e
  f
}

# A formula over e1..en in which most events appear several times.
random_formula = function(n, depth) {
  ev = paste0("e", seq_len(n))
  build = function(d) {
    if (d == 0L) return(as.name(sample(ev, 1L)))
    op = if (d %% 2L == 0L) "+" else "*"
    kids = lapply(seq_len(sample(2:3, 1L)), function(i) build(d - sample(1:min(2L, d), 1L)))
    call("(", Reduce(function(a, b) call(op, a, b), kids))
  }
  formula_function(build(depth), ev)
}

# Sum over all 2^n states.
enumerate_prob = function(f, p) {
  states = as.matrix(expand.grid(rep(list(0:1), length(p))))
  failed = do.call(f, unname(as.data.frame(states))) > 0
  weight = apply(states, 1L, function(s) prod(ifelse(s == 1, p, 1 - p)))
  sum(weight[failed])
}

test_that("probabilities equal full enumeration on formulas with many repeats", {
  set.seed(1)
  for (i in 1:60) {
    f = random_formula(8L, 5L)
    P = matrix(runif(16), nrow = 2L)
    expect_equal(quantify_prob_direct(f, P),
                 c(enumerate_prob(f, P[1L, ]), enumerate_prob(f, P[2L, ])))
  }
})

test_that("a long chain of entangled gates is solved within the split limit", {
  # Fails when two neighbours in a row of 200 fail: nearly every event is shared.
  n = 200L
  ev = paste0("x", seq_len(n))
  terms = lapply(seq_len(n - 1L), function(i) call("*", as.name(ev[i]), as.name(ev[i + 1L])))
  f = formula_function(Reduce(function(a, b) call("+", a, b), terms), ev)
  p = 0.1
  ok = c(1, 0)  # no failed pair so far, ending in a working or a failed event
  for (i in seq_len(n)) ok = c((1 - p) * sum(ok), p * ok[1L])
  expect_equal(quantify_prob_direct(f, matrix(p, 1L, n), max_splits = 1000L), 1 - sum(ok))
})

test_that("formulas nested 1,000 levels deep are solved", {
  n = 1000L
  ev = paste0("x", seq_len(n))
  e = as.name(ev[1L])
  value = 0.5
  for (i in 2:n) {
    op = if (i %% 2L) "+" else "*"
    e = call("(", call(op, as.name(ev[i]), e))
    value = if (op == "*") 0.5 * value else 0.5 + 0.5 * value
  }
  expect_equal(quantify_prob_direct(formula_function(e, ev), matrix(0.5, 1L, n)), value)
})

test_that("split limit, missing values and other formulas", {
  f = function(a, b, c) (a * b) + (b * c) + (a * c)
  P = matrix(0.5, 2L, 3L)
  expect_error(quantify_prob_direct(f, P, max_splits = 0L), class = "tidyfault_too_many_splits")
  P[2L, 3L] = NA
  expect_equal(quantify_prob_direct(f, P), c(0.5, NA))
  # c has no effect here, but a missing value still makes the row missing.
  g = function(a, b, c) a + (a * c)
  expect_equal(quantify_prob_direct(g, P), c(0.5, NA))
  expect_null(quantify_prob_direct(function(a, b) a - b, P[, 1:2]))
  expect_null(quantify_prob_direct(function(a, b) a + z, P[, 1:2]))
})

test_that("an OR of tiny probabilities keeps its relative accuracy", {
  f = function(a, b, c) a + b + c
  P = matrix(c(1e-15, 2e-15, 3e-15), 1L, dimnames = list(NULL, c("a", "b", "c")))
  expect_equal(quantify_prob_direct(f, P), 6e-15, tolerance = 1e-12)
})
