# One tree with every gate type and both house events, from the tables to the
# plot. By hand, with every event at 0.1:
#   T = vote(2, P1, P2, P3) or (on and B and not C) or (C and P1) or
#       xor(D, E) or (off and F)
#   vote = 3 * 0.1^2 * 0.9 + 0.1^3 = 0.028, xor = 2 * 0.1 * 0.9 = 0.18
#   C works (0.9): vote or B  = 1 - 0.972 * 0.9 = 0.1252
#   C fails (0.1): P1 or (P2 and P3) = 1 - 0.9 * 0.99 = 0.109
#   T = 1 - (1 - 0.18) * (1 - (0.9 * 0.1252 + 0.1 * 0.109)) = 0.2813356
every_type = function() {
  nodes = tibble::tribble(
    ~id, ~event, ~type, ~k,
    1, "T", "top", NA,
    2, "G", "or", NA,
    3, "V", "vote", 2,
    4, "A1", "and", NA,
    5, "A2", "and", NA,
    6, "X", "xor", NA,
    7, "A3", "and", NA,
    8, "N", "not", NA,
    9, "On", "true", NA,
    10, "Off", "false", NA,
    11, "P1", "basic", NA,
    12, "P2", "basic", NA,
    13, "P3", "basic", NA,
    14, "B", "basic", NA,
    15, "C", "basic", NA,
    16, "D", "basic", NA,
    17, "E", "basic", NA,
    18, "F", "basic", NA
  )
  edges = tibble::tribble(
    ~from, ~to,
    1, 2, 2, 3, 2, 4, 2, 5, 2, 6, 2, 7,
    3, 11, 3, 12, 3, 13,
    4, 9, 4, 14, 4, 8,
    5, 15, 5, 11,
    6, 16, 6, 17,
    7, 10, 7, 18,
    8, 15
  )
  list(nodes = nodes, edges = edges)
}

# The tree's logic in plain R, independent of the package.
by_logic = function(d) with(d,
  (P1 + P2 + P3 >= 2) | (B & !C) | (C & P1) | (D != E))

test_that("every gate type works from the tables to the plot", {
  tr = every_type()
  gates = curate(tr$nodes, tr$edges)
  f = formulate(equate(gates))
  events = c("B", "C", "D", "E", "F", "P1", "P2", "P3")
  expect_identical(names(formals(f)), events)

  # Every one of the 256 states, by calculate() and by quantify()
  grid = calculate(f)
  expect_equal(nrow(grid), 256)
  expect_equal(grid$outcome == 1, by_logic(grid))
  expect_equal(quantify(f, grid[events]), by_logic(grid))

  # Exact probability: by hand, and against the sum over the failing states
  expect_equal(quantify(f, rep(0.1, 8), prob = TRUE), 0.2813356)
  p = stats::setNames(c(0.2, 0.05, 0.3, 0.1, 0.6, 0.01, 0.4, 0.15), events)
  weight = apply(as.matrix(grid[events]), 1, function(x) prod(ifelse(x == 1, p, 1 - p)))
  expect_equal(quantify(f, p, prob = TRUE), sum(weight[by_logic(grid)]))
  expect_equal(quantify(f, p, prob = TRUE, fast = FALSE), sum(weight[by_logic(grid)]))

  # Cut sets: the same seven by every method, and their OR is the top event
  expected = c("B*!C", "C*P1", "D*!E", "!D*E", "P1*P2", "P1*P3", "P2*P3")
  for (m in c("bottomup", "mocus_rcpp", "mocus_r", "mocus_original"))
    expect_identical(suppressMessages(concentrate(gates, method = m)), expected, info = m)
  expect_message(concentrate(gates), "negated events")
  holds = vapply(strsplit(expected, "*", fixed = TRUE), function(cut) {
    Reduce(`&`, lapply(cut, function(x) {
      if (startsWith(x, "!")) grid[[substring(x, 2)]] == 0 else grid[[x]] == 1
    }))
  }, logical(nrow(grid)))
  expect_equal(rowSums(holds) > 0, by_logic(grid))

  pic = plot(illustrate(tr$nodes, tr$edges, type = "both"))
  expect_s3_class(pic, "ggplot")
})

test_that("uncertainty and importance work on a tree with every gate type", {
  tr = every_type()
  f = formulate(equate(curate(tr$nodes, tr$edges)))
  events = names(formals(f))
  tab = tibble::tibble(event = events, dist = "weibull", p1 = 20000, p2 = 2)
  p = pweibull(8760, 2, 20000)
  point = quantify(f, rep(p, 8), prob = TRUE)
  out = quantify_ci(f, tab, time = 8760, n = 200, seed = 1)
  expect_true(out$lower < point && point < out$upper)
  expect_equal(quantify_ci(f, tab, time = 8760, cv = 0)$p_top, point)

  # By hand at 0.1: the top event given D, less the top event given not D, is
  # (P(not E) - P(E)) * (1 - 0.12358) = 0.8 * 0.87642; F never matters; C lowers
  # the risk: (1 - 0.18) * (0.109 - 0.1252) is negative.
  imp = quantify_importance(f, stats::setNames(rep(0.1, 8), events))
  b = stats::setNames(imp$birnbaum, imp$event)
  expect_equal(b[["D"]], 0.8 * 0.87642)
  expect_equal(b[["F"]], 0)
  expect_equal(b[["C"]], 0.82 * (0.109 - 0.1252))
})
