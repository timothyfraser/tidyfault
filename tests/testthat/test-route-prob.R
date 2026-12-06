M2 = function(n) paste0(
  "This tree is too large for the default method (pivotal decomposition passed ", n,
  " splits), so the exact probability was found with a binary decision diagram. ",
  "The answer is the same. Choose with `method`.")
M3 = paste0(
  "The equation of this tree is in compact form (a very large tree), so the exact ",
  "probability was found with a binary decision diagram. The answer is the same. ",
  "Choose with `method`.")

shared_tree = function() {
  data.frame(
    gate = c("T", "G0", "G1", "G2", "G3"),
    type = c("top", "and", "or", "or", "and"),
    set = "",
    items = I(list("G0", c("G1", "G2"), c("G3", "A"), c("G3", "B"), c("C", "D")))
  )
}
tree_f = function(tree) formulate(equate(curate(tree$nodes, tree$edges)))
prob_matrix = function(f, n = 5) {
  matrix(stats::runif(n * length(formals(f)), 0.01, 0.5), n, dimnames = list(NULL, names(formals(f))))
}
splits_of = function(f, P) {
  tidyfault:::prob_direct_cpp_impl(body(f), names(formals(f)), P, 2e6)$splits
}
# A bundled tree that needs at least one split
split_tree = function() {
  for (tree in golden_trees()) {
    f = tree_f(tree)
    if (length(formals(f)) > 0L && splits_of(f, prob_matrix(f, 1)) >= 1L) return(f)
  }
  NULL
}

test_that("auto gives no message and the pivotal value on every bundled tree", {
  set.seed(3)
  for (tree in golden_trees()) {
    f = tree_f(tree)
    if (length(formals(f)) == 0L) next
    P = prob_matrix(f)
    expect_no_message(a <- quantify(f, P, prob = TRUE))
    expect_identical(a, quantify(f, P, prob = TRUE, method = "pivotal"))
  }
})

test_that("auto passing the split budget gives one message and the same answer", {
  set.seed(4)
  f = split_tree()
  skip_if(is.null(f))
  P = prob_matrix(f)
  ref = quantify(f, P, prob = TRUE, method = "pivotal")
  withr::local_options(tidyfault.switch_splits = 0)
  expect_message(a <- quantify(f, P, prob = TRUE), class = "tidyfault_switch")
  expect_message(quantify(f, P, prob = TRUE), M2("0"), fixed = TRUE)
  expect_equal(a, ref, tolerance = 1e-12)
  expect_no_message(quantify(f, P, prob = TRUE, method = "pivotal"))
})

test_that("pivotal keeps its error and bdd never messages", {
  tree = and_of_ors_tree(n_or = 6L)
  tree$edges$to[tree$edges$from == 4L][1] = tree$edges$to[tree$edges$from == 3L][1]
  f = tree_f(tree)
  expect_gt(length(formals(f)), 20L)
  P = prob_matrix(f, 2)
  withr::local_options(tidyfault.max_splits = 0)
  expect_error(quantify(f, P, prob = TRUE, method = "pivotal"), "too many repeated basic events")
  expect_no_message(b <- quantify(f, P, prob = TRUE, method = "bdd"))
  withr::local_options(tidyfault.max_splits = 2e6)
  expect_equal(b, quantify(f, P, prob = TRUE, method = "pivotal"), tolerance = 1e-12)
})

test_that("a compact function gives message M3 once and the value of the full function", {
  set.seed(5)
  eq = equate(shared_tree(), form = "compact")
  fc = formulate(eq)
  ff = formulate(equate(shared_tree(), form = "full"))
  P = prob_matrix(ff)
  expect_message(a <- quantify(fc, P, prob = TRUE), M3, fixed = TRUE)
  expect_equal(a, quantify(ff, P, prob = TRUE), tolerance = 1e-12)
  msgs = 0
  withCallingHandlers(quantify(fc, P, prob = TRUE),
                      tidyfault_switch = function(m) { msgs <<- msgs + 1; invokeRestart("muffleMessage") })
  expect_equal(msgs, 1)
})

test_that("method needs prob = TRUE and fast = TRUE", {
  f = tree_f(list(nodes = fakenodes, edges = fakeedges))
  x = c(TRUE, TRUE, TRUE, FALSE)
  expect_error(quantify(f, x, method = "bdd"), "needs `prob = TRUE` and `fast = TRUE`", fixed = TRUE)
  expect_error(quantify(f, x, prob = TRUE, fast = FALSE, method = "bdd"), "needs `prob = TRUE`", fixed = TRUE)
  expect_error(quantify(f, x, prob = TRUE, method = "nope"))
})

test_that("simulations and importance give one message per call and the same results", {
  f = split_tree()
  skip_if(is.null(f))
  rates = tibble::as_tibble(as.list(stats::setNames(rep(1e-4, length(formals(f))), names(formals(f)))))
  count = function(expr) {
    n = 0
    value = withCallingHandlers(expr, tidyfault_switch = function(m) {
      n <<- n + 1
      invokeRestart("muffleMessage")
    })
    list(value = value, n = n)
  }
  withr::local_options(tidyfault.switch_splits = 1e9)
  ref_sim = quantify_sim(f, rates, time = 8760, n = 50, seed = 1)
  ref_imp = quantify_importance(f, rates, time = 8760)
  withr::local_options(tidyfault.switch_splits = 0, tidyfault.chunk_rows = 100)
  s = count(quantify_sim(f, rates, time = 8760, n = 50, seed = 1))
  i = count(quantify_importance(f, rates, time = 8760))
  expect_equal(s$n, 1)
  expect_equal(i$n, 1)
  expect_equal(s$value$p_top, ref_sim$p_top, tolerance = 1e-12)
  expect_equal(i$value$birnbaum, ref_imp$birnbaum, tolerance = 1e-12)
})
