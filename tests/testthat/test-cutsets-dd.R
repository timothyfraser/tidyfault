by_size <- function(cuts) {
  n <- table(lengths(strsplit(cuts, "*", fixed = TRUE)))
  tibble::tibble(order = as.integer(names(n)), n = as.numeric(n))
}

test_that("the decision diagram gives the bottom-up cut sets on the bundled trees", {
  trees <- golden_trees()
  for (nm in names(trees)) {
    gates <- curate(trees[[nm]]$nodes, trees[[nm]]$edges)
    if (isFALSE(attr(as_and_or(gates), "coherent"))) next
    for (m in list(NULL, 1, 2, 3)) {
      expect_identical(
        concentrate(gates, "bdd", max_order = m),
        concentrate(gates, max_order = m),
        info = paste(nm, m)
      )
    }
  }
})

# concentrate() turns the table with as_and_or() and returns character(0) for a
# constant tree before it picks a method, so the engines are compared directly.
expect_random_trees_agree <- function(seeds) {
  for (seed in seeds) {
    set.seed(seed)
    events <- LETTERS[seq_len(sample(5:10, 1L))]
    data <- as_and_or(gate_table(random_gates(c("and", "or", "vote"), sample(3:8, 1L), events)))
    if (!is.null(attr(data, "constant"))) next
    for (m in list(NULL, 1, 2, 3)) {
      cuts <- cutsets_bottomup(data, max_order = m)
      expect_identical(cutsets_dd(data, max_order = m), cuts, info = paste(seed, m))
      if (is.null(m)) all_cuts <- cuts
    }
    counts <- cutsets_dd(data, count_only = TRUE)
    expect_identical(sum(counts$n), as.numeric(length(all_cuts)), info = paste(seed))
    expect_identical(counts, by_size(all_cuts), info = paste(seed))
  }
}

test_that("the decision diagram gives the bottom-up cut sets on random trees", {
  expect_random_trees_agree(1:50)
})

test_that("the decision diagram gives the bottom-up cut sets on 450 more random trees", {
  skip_if_not(nzchar(Sys.getenv("TIDYFAULT_SLOW_TESTS")), "set TIDYFAULT_SLOW_TESTS=true to run")
  expect_random_trees_agree(51:500)
})

test_that("the counts by size keep to max_order", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- as_and_or(curate(tree$nodes, tree$edges))
  expect_identical(cutsets_dd(gates, count_only = TRUE), tibble::tibble(order = 5L, n = 1024))
  expect_identical(cutsets_dd(gates, max_order = 4, count_only = TRUE),
                   tibble::tibble(order = integer(0), n = numeric(0)))
})

test_that("method = \"bdd\" stops on trees with NOT or XOR gates", {
  data <- gate_table(list(G1 = list("xor", c("A", "B"))))
  expect_error(
    concentrate(data, "bdd"),
    "concentrate(method = \"bdd\") reads trees without NOT or XOR gates. Use method = \"auto\" or \"bottomup\".",
    fixed = TRUE
  )
})

test_that("the limits give classed errors", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  withr::local_options(tidyfault.max_sets = 5)
  expect_error(concentrate(gates, "bdd"), "This tree has 1,024 minimal cut sets",
               class = "tidyfault_too_many_sets")
  expect_identical(concentrate(gates, "bdd", max_order = 4), character(0))
  withr::local_options(tidyfault.max_sets = 2e7, tidyfault.max_nodes = 10)
  expect_error(concentrate(gates, "bdd"), "passed 10 rows", class = "tidyfault_too_many_nodes")
})
