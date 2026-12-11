test_that("quantify_binary_fast matches quantify_binary", {
  data("it_security_nodes", package = "tidyfault")
  data("it_security_edges", package = "tidyfault")

  f <- curate(it_security_nodes, it_security_edges) |>
    equate() |>
    formulate()

  fa <- formalArgs(f)
  set.seed(1)
  n <- 1500L
  batch <- as.data.frame(setNames(lapply(fa, function(.) rbinom(n, 1L, 0.25)), fa))

  expect_equal(
    quantify_binary_fast(f, batch),
    quantify_binary(f, batch)
  )

  v <- setNames(sample(0:1, length(fa), replace = TRUE), fa)
  expect_equal(
    quantify_binary_fast(f, v),
    quantify_binary(f, v)
  )
})

test_that("quantify_prob_fast matches quantify_prob", {
  data("it_security_nodes", package = "tidyfault")
  data("it_security_edges", package = "tidyfault")

  f <- curate(it_security_nodes, it_security_edges) |>
    equate() |>
    formulate()

  fa <- formalArgs(f)
  tt <- calculate(f)

  set.seed(2)
  probs1 <- setNames(runif(length(fa), 0, 0.3), fa)
  expect_equal(
    quantify_prob_fast(f, probs1, truth_table = tt),
    quantify_prob(f, probs1, truth_table = tt)
  )

  set.seed(3)
  n <- 2000L
  batch <- as.data.frame(setNames(lapply(fa, function(.) runif(n, 0, 0.3)), fa))
  expect_equal(
    quantify_prob_fast(f, batch, truth_table = tt),
    quantify_prob(f, batch, truth_table = tt)
  )
})

test_that("quantify minimal OR tree: binary and probability", {
  tr <- minimal_or_top_tree()
  f <- curate(tr$nodes, tr$edges) |>
    equate() |>
    formulate()

  pa <- 0.2
  pb <- 0.3
  expected_p <- pa + pb - pa * pb

  expect_equal(
    quantify(f, c(pa, pb), prob = TRUE),
    expected_p,
    tolerance = 1e-12
  )

  row1 <- tibble::tibble(A = 1L, B = 0L)
  expect_equal(quantify(f, row1), quantify(f, c(A = 1L, B = 0L)))
  expect_true(quantify(f, c(1L, 0L)))
})

test_that("quantify fast flag dispatches consistently", {
  data("it_security_nodes", package = "tidyfault")
  data("it_security_edges", package = "tidyfault")

  f <- curate(it_security_nodes, it_security_edges) |>
    equate() |>
    formulate()

  fa <- formalArgs(f)

  set.seed(4)
  batch_bin <- as.data.frame(setNames(lapply(fa, function(.) rbinom(800L, 1L, 0.25)), fa))
  set.seed(4)
  batch_pr <- as.data.frame(setNames(lapply(fa, function(.) runif(800L, 0, 0.3)), fa))

  expect_equal(
    quantify(f, batch_bin, fast = TRUE),
    quantify(f, batch_bin, fast = FALSE)
  )

  expect_equal(
    quantify(f, batch_pr, prob = TRUE, fast = TRUE),
    quantify(f, batch_pr, prob = TRUE, fast = FALSE)
  )
})

test_that("direct probability matches the truth table on the bundled trees", {
  trees <- list(
    list(fakenodes, fakeedges), list(db_nodes, db_edges),
    list(ai_nodes, ai_edges), list(security_nodes, security_edges),
    list(it_security_nodes, it_security_edges), list(breach_nodes, breach_edges)
  )
  for (tr in trees) {
    f <- curate(tr[[1]], tr[[2]]) %>% equate() %>% formulate()
    fa <- formalArgs(f)
    set.seed(1)
    P <- as.data.frame(setNames(lapply(fa, function(.) runif(200L, 0, 0.6)), fa))
    expect_equal(quantify(f, P, prob = TRUE), quantify_prob(f, P))
  }
})

test_that("direct probability matches the truth table with repeated events", {
  set.seed(30)
  for (r in 1:100) {
    f <- random_formula(sample(3:12, 1L))
    fa <- formalArgs(f)
    P <- matrix(runif(6L * length(fa)), 6L, dimnames = list(NULL, fa))
    P[2L, ] <- 0
    P[3L, ] <- 1
    P[4L, 1L] <- 0
    P[5L, 1L] <- 1
    P[6L, 1L] <- NA
    expect_equal(quantify_prob_fast(f, P), quantify_prob(f, as.data.frame(P)))
  }
})

test_that("direct probability handles shared events and wide gates", {
  f <- function(A, B, C) ((A * B) + (A * C))
  expect_equal(quantify(f, c(A = 0.5, B = 0.5, C = 0.5), prob = TRUE), 0.375)

  tr <- and_of_ors_tree(5L, 5L)
  f <- curate(tr$nodes, tr$edges) %>% equate() %>% formulate()
  p <- 0.1
  expect_equal(
    quantify(f, rep(p, 25L), prob = TRUE),
    (1 - (1 - p)^5)^5
  )
})

test_that("an unrecognised formula uses the truth table", {
  f <- function(A, B) as.numeric(A + B >= 1)
  expect_null(quantify_prob_direct(f, matrix(0.5, 1L, 2L)))
  expect_equal(quantify(f, c(0.2, 0.3), prob = TRUE), 1 - 0.8 * 0.7)
})

test_that("the split cap falls back on small trees and stops on large ones", {
  old <- options(tidyfault.max_splits = 0L)
  on.exit(options(old), add = TRUE)
  f <- function(A, B, C) ((A * B) + (A * C))
  expect_equal(quantify(f, c(0.5, 0.5, 0.5), prob = TRUE), 0.375)

  tr <- and_of_ors_tree(3L, 7L)
  f <- curate(tr$nodes, tr$edges) %>% equate() %>% formulate()
  votes <- quote((X * Y) + (Y * Z) + (X * Z))
  fm <- c(formals(f), alist(X = , Y = , Z = ))
  g <- eval(call("function", as.pairlist(fm), call("*", body(f), votes)))
  expect_error(
    quantify(g, rep(0.1, 24L), prob = TRUE, method = "pivotal"),
    "too many repeated basic events"
  )
})

test_that("the truth table refuses trees with too many events", {
  nms <- sprintf("E%02d", 1:40)
  f <- function() NULL
  formals(f) <- setNames(rep(list(quote(expr = )), 40), nms)
  expect_error(calculate(f), "40 basic events", class = "tidyfault_too_many_rows")
  expect_error(
    quantify(f, newdata = rep(0.01, 40), prob = TRUE, fast = FALSE),
    "fast = TRUE", class = "tidyfault_too_many_rows"
  )
})

test_that("fast = FALSE gives 0/1 outcomes on trees whose failure count passes 2^31", {
  # (A1 + B1) * ... * (A32 + B32) counts 2^32 ways to fail when every event fails
  eq <- paste0("(A", 1:32, " + B", 1:32, ")", collapse = " * ")
  f <- formulate(eq)
  ones <- setNames(rep(1, 64), formalArgs(f))
  expect_no_warning(out <- quantify(f, ones, fast = FALSE))
  expect_identical(out, TRUE)
  rows <- as.data.frame(as.list(ones))[c(1, 1), ]
  rows[2, "A1"] <- 0
  rows[2, "B1"] <- 0
  expect_identical(quantify(f, rows, fast = FALSE), c(TRUE, FALSE))
  expect_identical(quantify(f, rows, fast = FALSE), quantify(f, rows, fast = TRUE))
})

test_that("fast = FALSE still matches fast = TRUE on a small tree", {
  data("fakenodes", package = "tidyfault")
  data("fakeedges", package = "tidyfault")
  f <- curate(fakenodes, fakeedges) |> equate() |> formulate()
  p <- c(0.1, 0.2, 0.05, 0.15)
  expect_equal(
    quantify(f, p, prob = TRUE, fast = FALSE),
    quantify(f, p, prob = TRUE, fast = TRUE)
  )
})
