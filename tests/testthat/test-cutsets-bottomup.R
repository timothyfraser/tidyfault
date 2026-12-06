test_that("bottom-up matches MOCUS on the bundled and simulated trees", {
  trees <- golden_trees()
  for (nm in names(trees)) {
    gates <- curate(trees[[nm]]$nodes, trees[[nm]]$edges)
    expect_identical(concentrate(gates), concentrate(gates, "mocus_rcpp"), info = nm)
  }
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  expect_identical(concentrate(gates), concentrate(gates, "mocus_rcpp"))
})

# Random gate tables whose gates share gates and events, with more than 64
# events when `n_events` is large.
shared_gates <- function(n_gates, n_events, seed) {
  set.seed(seed)
  gate <- paste0("G", seq_len(n_gates))
  events <- paste0("e", seq_len(n_events))
  items <- lapply(seq_len(n_gates), function(g) {
    below <- gate[seq_len(n_gates) > g]
    kids <- c(sample(below, min(length(below), sample(0:2, 1L))), sample(events, sample(2:3, 1L)))
    if (g < n_gates) unique(c(gate[g + 1L], kids)) else kids
  })
  tibble::tibble(
    gate = c("T", gate),
    type = c("top", sample(c("and", "or"), n_gates, replace = TRUE)),
    class = c("top", rep("gate", n_gates)),
    items = c(list("G1"), items)
  )
}

test_that("bottom-up matches MOCUS when gates and events are shared", {
  for (seed in 1:60) {
    gates <- shared_gates(3L + seed %% 5L, c(5L, 9L, 150L)[1L + seed %% 3L], seed)
    full <- concentrate(gates, "mocus_rcpp")
    expect_identical(concentrate(gates), full, info = seed)
    for (k in 1:3) {
      short <- full[lengths(strsplit(full, "*", fixed = TRUE)) <= k]
      expect_identical(concentrate(gates, max_order = k), short, info = seed)
      expect_identical(concentrate(gates, "mocus_rcpp", max_order = k), short, info = seed)
    }
  }
})

test_that("max_order keeps only cut sets up to that size", {
  gates <- curate(it_security_nodes, it_security_edges)
  for (m in c("bottomup", "mocus_rcpp", "mocus_r", "mocus_original")) {
    expect_identical(concentrate(gates, m, max_order = 2), character(0))
    expect_identical(
      concentrate(gates, m, max_order = 3),
      c("DA*EP*IM", "LR*MN*PM", "MN*PC*PM", "PO*VS*WB")
    )
  }
  for (bad in list(0, -1, 1.5, NA, "2", c(1, 2), Inf)) {
    expect_error(concentrate(gates, max_order = bad), "whole number")
  }
})

test_that("a gate with too many candidate sets stops and names max_order", {
  old <- options(tidyfault.max_sets = 100)
  on.exit(options(old), add = TRUE)
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  expect_error(concentrate(gates, "bottomup"), "Gate G0 produced more than 100 .*max_order")
  expect_identical(concentrate(gates, max_order = 3), character(0))
})

test_that("bottom-up refuses other gate types and loops", {
  gates <- shared_gates(3L, 5L, 1L)
  odd <- gates
  odd$type[3] <- "nand"
  expect_error(concentrate(odd), "AND and OR gates only; found type `nand`")
  loop <- gates
  loop$items[[4]] <- c("G2", "e1")
  expect_error(concentrate(loop), "in a loop: `G1`, `G2`, `G3`")
})
