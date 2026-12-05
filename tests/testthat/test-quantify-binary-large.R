# The arithmetic evaluation that quantify_binary_fast() used before: `+` and `*`
# on integer columns.
arithmetic_eval = function(f, X) {
  args = as.list(as.data.frame(matrix(as.integer(X), nrow(X)), stringsAsFactors = FALSE))
  names(args) = formalArgs(f)
  as.logical(do.call(f, args) >= 1)
}

bundled_formulas = function() {
  list(
    db = curate(db_nodes, db_edges),
    ai = curate(ai_nodes, ai_edges),
    breach = curate(breach_nodes, breach_edges),
    security = curate(security_nodes, security_edges),
    it = curate(it_security_nodes, it_security_edges)
  ) %>% lapply(function(g) formulate(equate(g)))
}

test_that("matches the arithmetic evaluation wherever that returns TRUE or FALSE", {
  set.seed(1)
  for (f in bundled_formulas()) {
    n = length(formalArgs(f))
    X = if (n <= 12) {
      as.matrix(expand.grid(rep(list(0:1), n)))
    } else {
      matrix(rbinom(10000 * n, 1, 0.5), ncol = n)
    }
    colnames(X) = formalArgs(f)
    old = suppressWarnings(arithmetic_eval(f, X))
    ok = !is.na(old)
    expect_identical(quantify_binary_fast(f, X)[ok], old[ok])
  }
})

test_that("a tree whose count overflows an integer gives no NA and no warning", {
  # 4 events in each of 16 OR gates, all failed: 4^16 ways to fail, more than 2^31
  tr = and_of_ors_tree(n_or = 16L, per_or = 4L)
  f = formulate(equate(curate(tr$nodes, tr$edges)))
  X = matrix(1L, nrow = 3, ncol = 64, dimnames = list(NULL, formalArgs(f)))
  X[2, ] = 0L
  expect_true(anyNA(suppressWarnings(arithmetic_eval(f, X))))
  expect_no_warning(out <- quantify_binary_fast(f, X))
  expect_identical(out, c(TRUE, FALSE, TRUE))
})

test_that("a missing input gives a missing outcome", {
  f = formulate("A + B * C")
  X = cbind(A = c(0, 1, NA, NA), B = c(1, 1, 1, 0), C = c(1, 0, 0, NA))
  expect_identical(quantify_binary_fast(f, X), c(TRUE, TRUE, NA, NA))
  expect_identical(quantify_binary_fast(f, list(A = NA, B = 1, C = 1)), NA)
  expect_identical(quantify_binary_fast(f, list(A = 0, B = 1, C = 1)), TRUE)
})

test_that("a function from outside the package is called as before", {
  g = function(A, B) A + B
  X = cbind(A = c(0L, 1L, 1L), B = c(0L, 0L, 1L))
  expect_identical(quantify_binary_fast(g, X), c(FALSE, TRUE, TRUE))
  environment(g) = globalenv()
  h = function(A, B) (A + B) - 1
  expect_identical(quantify_binary_fast(h, X), c(FALSE, FALSE, TRUE))
})

test_that("not, xor, vote and house events work on logical columns", {
  f = formulate("not(A) * xor(B, C) + vote(2, A, B, C) + 0")
  X = as.matrix(expand.grid(A = 0:1, B = 0:1, C = 0:1))
  expect_identical(quantify_binary_fast(f, X), arithmetic_eval(f, X))
})
