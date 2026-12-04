test_that("quantify_prob_direct handles a formula whose key exceeds 20,000 bytes", {
  n = 2000L
  ev = c("s", paste0("a", seq_len(n)), paste0("b", seq_len(n)))
  terms = paste0("(s * a", seq_len(n), " * b", seq_len(n), ")")
  f = function() NULL
  body(f) = parse(text = paste(terms, collapse = " + "))[[1]]
  formals(f) = stats::setNames(rep(list(quote(expr = )), length(ev)), ev)

  tree = prob_direct_parse(body(f), ev)
  expect_gt(nchar(prob_direct_key(tree)), 20000L)

  p = c(s = 0.1, a = 0.01, b = 0.02)
  P = matrix(c(p[["s"]], rep(p[["a"]], n), rep(p[["b"]], n)), nrow = 1L)
  colnames(P) = ev
  expected = p[["s"]] * (1 - (1 - p[["a"]] * p[["b"]])^n)

  expect_equal(quantify_prob_direct(f, P), expected)
  expect_equal(quantify_prob_fast(f, P[1L, ]), expected)
})

test_that("quantify_prob_direct gives the same answer for matrix and data frame input", {
  f = function(a, b, c) (a * b) + (a * c)
  P = cbind(a = c(0.1, 0.2), b = c(0.3, 0.4), c = c(0.5, 0.6))
  expect_identical(quantify_prob_direct(f, P), quantify_prob_direct(f, as.data.frame(P)))
  expect_equal(quantify_prob_direct(f, P), P[, "a"] * (1 - (1 - P[, "b"]) * (1 - P[, "c"])),
               ignore_attr = TRUE)
})
