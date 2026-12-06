table_fn = function(e, ev) {
  f = function() NULL
  formals(f) = stats::setNames(rep(list(quote(expr = )), length(ev)), ev)
  body(f) = e
  environment(f) = asNamespace("tidyfault")
  f
}

# A formula over e1..en with every gate type; events repeat.
any_gate_formula = function(n, depth) {
  ev = paste0("e", seq_len(n))
  build = function(d) {
    if (d == 0L) return(as.name(sample(ev, 1L)))
    kids = lapply(seq_len(sample(2:3, 1L)), function(i) build(d - sample(1:min(2L, d), 1L)))
    switch(sample(c("+", "*", "not", "xor", "vote"), 1L),
      "+" = call("(", Reduce(function(a, b) call("+", a, b), kids)),
      "*" = call("(", Reduce(function(a, b) call("*", a, b), kids)),
      not = call("not", kids[[1L]]),
      xor = as.call(c(as.name("xor"), kids[1:2])),
      vote = as.call(c(as.name("vote"), sample(length(kids), 1L), kids))
    )
  }
  table_fn(build(depth), ev)
}

both_engines = function(f, P) {
  list(quantify_prob_direct(f, P), quantify_prob_direct(f, P, engine = "table"))
}

test_that("the two engines agree on every bundled tree", {
  set.seed(7)
  for (tree in golden_trees()) {
    f = formulate(equate(curate(tree$nodes, tree$edges)))
    ev = names(formals(f))
    P = matrix(stats::runif(20 * length(ev), 0.01, 0.5), 20, length(ev))
    out = both_engines(f, P)
    expect_equal(out[[2L]], out[[1L]], tolerance = 1e-12)
  }
})

test_that("the two engines agree on random formulas with every gate type", {
  set.seed(11)
  for (i in 1:500) {
    f = any_gate_formula(sample(3:8, 1L), sample(2:5, 1L))
    P = matrix(stats::runif(20 * length(formals(f))), 20)
    out = both_engines(f, P)
    expect_equal(out[[2L]], out[[1L]], tolerance = 1e-12)
  }
})

test_that("too many rows gives a classed error that names the option", {
  tree = and_of_ors_tree(5L, 4L)
  f = formulate(equate(curate(tree$nodes, tree$edges)))
  P = matrix(0.1, 1L, length(formals(f)))
  expect_error(
    quantify_prob_direct(f, P, engine = "table", max_nodes = 10),
    "tidyfault.max_nodes", class = "tidyfault_too_many_nodes"
  )
})

test_that("a block of named sub-formulas equals the written-out formula", {
  compact = function(A, B, C, D) {
    G3 <- (C * D)
    ((G3 + A) * (G3 + B))
  }
  long = function(A, B, C, D) ((C * D) + A) * ((C * D) + B)
  environment(compact) = environment(long) = asNamespace("tidyfault")
  set.seed(3)
  P = matrix(stats::runif(400), 100, 4)
  for (engine in c("split", "table")) {
    expect_equal(
      quantify_prob_direct(compact, P, engine = engine),
      quantify_prob_direct(long, P, engine = engine),
      tolerance = 1e-12
    )
  }
})

test_that("a block that is not a list of new names is not a formula", {
  status = function(e) {
    prob_direct_cpp_impl(e, c("A", "B"), matrix(0.1, 1, 2), 1e6, "table")$status
  }
  expect_equal(status(quote({ A + B; A })), "not a formula")
  expect_equal(status(quote({ A <- B; A })), "not a formula")
  expect_equal(status(quote({ G1 <- (G2 * A); G2 <- B; G1 })), "not a formula")
  expect_equal(status(quote({ G1 = (A * B); G1 })), "ok")
})

test_that("freeing rows on a small table keeps the two engines equal", {
  set.seed(19)
  n_ok = 0L
  for (i in 1:200) {
    f = any_gate_formula(sample(5:8, 1L), sample(3:5, 1L))
    ev = names(formals(f))
    P = matrix(stats::runif(5 * length(ev)), 5)
    small = prob_direct_cpp_impl(body(f), ev, P, 1e6, "table", 40)
    if (small$status != "ok") next
    n_ok = n_ok + 1L
    expect_equal(small$prob, quantify_prob_direct(f, P), tolerance = 1e-12)
  }
  expect_gt(n_ok, 50L)
})
