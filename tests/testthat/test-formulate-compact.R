test_that("formulate() reads the compact form", {
  eq <- c(T = "((G3 + A) * (G3 + B))", G3 = "(C * D)")
  f <- formulate(eq)
  expect_identical(formalArgs(f), c("A", "B", "C", "D"))
  expect_equal(f(1, 0, 1, 1), 2)
  expect_identical(f(0, 0, 1, 0), 0)
  expect_identical(environment(f), asNamespace("tidyfault"))
  expect_equal(length(body(f)), 3L)
})

test_that("formulate() stops on a compact equation that is wrong", {
  expect_error(formulate(c("(G3 + A)", G3 = "(C * D)")), "needs a name")
  expect_error(formulate(c(T = "(G3 + A)", G3 = "(C * D)", G3 = "(C + D)")), "G3 is defined twice")
  expect_error(formulate(c(T = "(C + A)", G3 = "(C * D)")), "G3 is never used")
  expect_error(formulate(c(T = "(G3 + A)", G3 = "(C * G3)")), "G3 is used by itself")
})
