test_that("a shared gate is written out once per parent", {
  nodes = tibble::tibble(
    id = 1:9,
    event = c("T", "R", "P", "Q", "S", "A", "B", "C", "D"),
    type = factor(c("top", "and", "or", "or", "and", rep("basic", 4)),
      levels = c("top", "and", "or", "basic"))
  )
  edges = tibble::tibble(
    from = c(1, 2, 2, 3, 3, 4, 4, 5, 5),
    to = c(2, 3, 4, 5, 6, 5, 7, 8, 9))
  expect_identical(
    equate(curate(nodes, edges)),
    " ( ( ( (C * D)  + A)  *  ( (C * D)  + B) ) ) ")
})

test_that("a chain of doubly shared gates stops with a clear message", {
  n = 30
  g = paste0("G", seq_len(n))
  gates = tibble::tibble(
    gate = c("T", g),
    type = c("top", rep("and", n)),
    set = c(" (G1) ", paste0(" (", g[-1], " * ", g[-1], ") "), " (A + B) "))
  elapsed = system.time(
    expect_error(equate(gates), "times (limit", fixed = TRUE))[["elapsed"]]
  expect_lt(elapsed, 1)
})

test_that("the limit can be raised or lowered", {
  gates = tibble::tibble(
    gate = c("T", "G"), type = c("top", "or"), set = c(" (G) ", " (A + B) "))
  withr::local_options(tidyfault.max_terms = 1)
  expect_error(equate(gates), "limit 1)", fixed = TRUE)
  withr::local_options(tidyfault.max_terms = 2)
  expect_identical(equate(gates), " ( (A + B) ) ")
})

test_that("a 400-gate tree is written out quickly", {
  n = 400
  g = paste0("G", seq_len(n))
  gates = tibble::tibble(
    gate = c("T", g),
    type = c("top", rep(c("and", "or"), length.out = n)),
    set = c(" (G1) ", paste0(" (E", seq_len(n - 1), " * ", g[-1], ") "), " (A + B) "))
  elapsed = system.time(eq <- equate(gates))[["elapsed"]]
  expect_lt(elapsed, 0.5)
  expect_match(eq, "A + B", fixed = TRUE)
})

test_that("equate() handles a tree thousands of gates deep", {
  n = 3000
  nodes = tibble::tibble(id = seq_len(n + 2), event = c("T", paste0("G", seq_len(n)), "A"),
                         type = c("top", rep("or", n), "basic"))
  edges = tibble::tibble(from = seq_len(n + 1), to = seq_len(n + 1) + 1L)
  eq = equate(suppressMessages(curate(nodes, edges)))
  expect_equal(gsub("[() ]", "", eq), "A")
  expect_equal(lengths(regmatches(eq, gregexpr("(", eq, fixed = TRUE))), n + 1)
})
