# A hand-written formula as a function that knows not(), xor() and vote().
gate_function = function(e, ev = all.vars(e)) {
  f = function() NULL
  formals(f) = stats::setNames(rep(list(quote(expr = )), length(ev)), ev)
  body(f) = e
  environment(f) = asNamespace("tidyfault")
  f
}

# Exact probability of `e`, with one probability per event in order of mention.
p_of = function(e, p) quantify_prob_direct(gate_function(e), matrix(p, 1L, length(all.vars(e))))

test_that("each gate type has its textbook probability", {
  expect_equal(p_of(quote(xor(A, B)), 0.5), 0.5)
  expect_equal(p_of(quote(not(A * B)), 0.5), 0.75)
  expect_equal(p_of(quote((A * B) + (not(A) * C)), c(0.3, 0.5, 0.2)), 0.29)
  expect_equal(p_of(quote(vote(2, A, B, C)), 0.1), 0.028)
  expect_equal(p_of(quote(vote(3, A, B, C, D, E)), 0.2),
               stats::pbinom(2, 5, 0.2, lower.tail = FALSE))
  expect_equal(p_of(quote(vote(2L, A, B + C, D)), c(0.1, 0.2, 0.3, 0.4)),
               0.1 * 0.44 * 0.6 + 0.1 * 0.56 * 0.4 + 0.9 * 0.44 * 0.4 + 0.1 * 0.44 * 0.4)
})

test_that("an input given twice cancels in xor() and counts twice in vote()", {
  expect_equal(p_of(quote(xor(A, A)), 0.3), 0)
  expect_equal(p_of(quote(xor(xor(A, B), A)), c(0.3, 0.2)), 0.2)
  expect_equal(p_of(quote(vote(2, A, A, B)), c(0.3, 0.2)), 0.3)
  expect_equal(p_of(quote(vote(3, A, A, B, C)), c(0.3, 0.2, 0.1)), 0.3 * 0.28)
  expect_equal(p_of(quote(vote(2, A * B, A * B, C)), c(0.3, 0.2, 0.1)), 0.06)
  expect_equal(p_of(quote(vote(2, A, not(A), B)), c(0.3, 0.2)), 0.2)
})

test_that("an input beside its own negation decides the gate", {
  expect_equal(p_of(quote(A * not(A)), 0.3), 0)
  expect_equal(p_of(quote((A * B) + not(A * B)), 0.3), 1)
  expect_equal(p_of(quote(xor(A + B, not(A + B))), 0.3), 1)
  expect_equal(p_of(quote(not(not(A))), 0.3), 0.3)
  # xor(A, B) does not cover A * B * C, although its inputs are among theirs
  expect_equal(p_of(quote(xor(A, B) + (A * B * C)), 0.5), 0.625)
})

test_that("house events fold away", {
  expect_equal(p_of(quote(A * 1 + 0), 0.3), 0.3)
  expect_equal(p_of(quote(xor(A, 1)), 0.3), 0.7)
  expect_equal(p_of(quote(vote(2, 1, A, 0, B)), c(0.3, 0.2)), 0.44)
  expect_equal(p_of(quote(vote(2, 1, 1L, A)), 0.3), 1)
  expect_equal(p_of(quote(vote(3, A, B)), 0.3), 0)
  expect_equal(quantify_prob_fast(gate_function(quote(not(1 * 0))), numeric(0)), 1)
})

test_that("a voting gate keeps the digits of a tiny probability", {
  p = 1e-9
  expect_equal(p_of(quote(vote(3, A, B, C, D)), p) / (4 * p^3), 1, tolerance = 1e-8)
})

test_that("mixed formulas equal the truth table", {
  ev = LETTERS[1:10]
  build = function(d, n) {
    if (d == 0L || stats::runif(1) < 0.1)
      return(if (stats::runif(1) < 0.04) sample(c(0, 1), 1L) else as.name(sample(ev[seq_len(n)], 1L)))
    kid = function(i) build(d - 1L, n)
    switch(
      sample(c("and", "or", "not", "xor", "vote"), 1L),
      and = call("(", call("*", kid(), kid())),
      or = call("(", call("+", call("+", kid(), kid()), kid())),
      not = call("not", kid()),
      xor = call("xor", kid(), kid()),
      vote = as.call(c(list(as.name("vote"), sample(1:4, 1L)), lapply(1:4, kid)))
    )
  }
  set.seed(42)
  worst = 0
  for (i in 1:200) {
    n = sample(3:10, 1L)
    f = gate_function(build(sample(2:5, 1L), n), ev[seq_len(n)])
    P = matrix(stats::runif(5L * n), 5L, n, dimnames = list(NULL, ev[seq_len(n)]))
    P[2L, ] = sample(c(0, 1, 0.5), n, replace = TRUE)
    P[3L, ] = sample(0:1, n, replace = TRUE)
    P[4L, ] = P[4L, ] * 1e-4
    P[5L, sample(n, 1L)] = NA
    direct = quantify_prob_direct(f, P)
    states = as.matrix(expand.grid(rep(list(0:1), n)))
    failed = rep_len(do.call(f, unname(as.data.frame(states))) >= 1, nrow(states))
    truth = apply(P[1:4, ], 1L, function(p) {
      weight = Reduce(`*`, lapply(seq_len(n), function(j) ifelse(states[, j] == 1, p[j], 1 - p[j])))
      sum(weight[failed])
    })
    worst = max(worst, abs(direct[1:4] - truth))
    expect_identical(is.na(direct), c(FALSE, FALSE, FALSE, FALSE, TRUE))
  }
  expect_lt(worst, 1e-12)
})

test_that("other calls are left to the truth table", {
  for (e in list(quote(max(A, B)), quote(A - B), quote(not(A, B)), quote(xor(A, B, C)),
                 quote(vote(A, B, C)), quote(vote(1.5, A, B)), quote(vote(2)),
                 quote(A + 2), quote(A * !B), quote(not(max(A, B)))))
    expect_null(p_of(e, 0.5))
})

test_that("trees with the new gates need no truth table", {
  for (gate in list(tiny_tree("xor"), tiny_tree("not", "A"), tiny_tree("vote", LETTERS[1:4], k = 3),
                    tiny_tree("or", leaf = c("basic", "true")))) {
    f = tree_f(gate)
    P = matrix(0.2, 1L, length(formals(f)))
    expect_equal(quantify_prob_direct(f, P),
                 quantify_prob_fast(f, P[1L, ], truth_table = calculate(f)))
  }
})
