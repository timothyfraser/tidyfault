test_that("compiled ordering matches the reference with mixed case and dots", {
  pool <- c("a", "B", "b", "A.1", "a.1", "Pump.A", "pump.a", "E10", "E2", "e2", "z", "Z")
  for (seed in 1:30) {
    set.seed(seed)
    products <- replicate(
      20L + seed,
      sample(pool, sample(1:4, 1L), replace = TRUE),
      simplify = FALSE
    )
    expect_identical(tidyfault:::absorb_cutsets(products), absorb_reference(products))
  }
})

test_that("absorb_strings_cpp keeps an event that is not in use out of the order", {
  expect_identical(
    tidyfault:::absorb_ids(c(3L, 1L, 3L), c(1L, 2L), c("b", "unused", "a")),
    "a"
  )
})
