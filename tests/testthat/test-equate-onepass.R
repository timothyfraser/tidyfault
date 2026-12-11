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

test_that("a chain of doubly shared gates is written once per gate", {
  n = 30
  g = paste0("G", seq_len(n))
  gates = tibble::tibble(
    gate = c("T", g),
    type = c("top", rep("and", n - 1), "or"),
    set = c(" (G1) ", paste0(" (", g[-1], " * ", g[-1], ") "), " (A + B) "))
  elapsed = system.time(
    expect_error(equate(gates, form = "full"), "times (limit", fixed = TRUE))[["elapsed"]]
  expect_elapsed_below(elapsed, 1)
  elapsed = system.time(
    expect_message(eq <- equate(gates), class = "tidyfault_switch"))[["elapsed"]]
  expect_elapsed_below(elapsed, 1)
  expect_length(eq, 30)
  expect_identical(names(eq)[2:30], paste0("G", 2:30))
  f = formulate(eq)
  expect_true(quantify(f, c(A = 1, B = 0)))
  expect_false(quantify(f, c(A = 0, B = 0)))
})

test_that("the limit can be raised or lowered", {
  gates = tibble::tibble(
    gate = c("T", "G"), type = c("top", "or"), set = c(" (G) ", " (A + B) "))
  withr::local_options(tidyfault.max_terms = 1)
  expect_error(equate(gates, form = "full"), "limit 1)", fixed = TRUE)
  expect_no_message(expect_identical(equate(gates), " ( (A + B) ) "))
  withr::local_options(tidyfault.max_terms = 2)
  expect_no_message(expect_identical(equate(gates), " ( (A + B) ) "))
})

test_that("a 400-gate tree is written out quickly", {
  n = 400
  g = paste0("G", seq_len(n))
  gates = tibble::tibble(
    gate = c("T", g),
    type = c("top", rep(c("and", "or"), length.out = n)),
    set = c(" (G1) ", paste0(" (E", seq_len(n - 1), " * ", g[-1], ") "), " (A + B) "))
  elapsed = system.time(eq <- equate(gates))[["elapsed"]]
  expect_elapsed_below(elapsed, 0.5)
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
