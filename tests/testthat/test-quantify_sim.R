test_that("binomial = FALSE returns the exact probabilities, as quantify_ci(draws = TRUE)", {
  f = it_security_f()
  rates = it_security_rates()
  expect_identical(quantify_sim(f, rates, time = 8760, n = 100, seed = 3),
                   quantify_ci(f, rates, time = 8760, n = 100, seed = 3, draws = TRUE))
})

test_that("binomial = TRUE returns top, and the events only on request", {
  f = it_security_f()
  rates = it_security_rates()
  a = quantify_sim(f, rates, time = c(0, 8760), n = 50, seed = 1, binomial = TRUE)
  expect_equal(names(a), c("time", "sim", "top"))
  expect_type(a$top, "logical")
  b = quantify_sim(f, rates, time = c(0, 8760), n = 50, seed = 1, binomial = TRUE,
                   keep_events = TRUE)
  expect_equal(ncol(b), 3 + 10)
  expect_identical(a$top, b$top)
  expect_error(quantify_sim(f, rates, time = 1, binomial = NA), "TRUE or FALSE")
})
