test_that("each new shape returns a polygon of x and y", {
  for (f in list(gate_not, gate_xor, gate_vote, gate_house)) {
    g <- f(size = 1, res = 12)
    expect_named(g, c("x", "y"))
    expect_true(nrow(g) >= 5)
    expect_false(anyNA(g))
  }
  expect_equal(nrow(gate_vote(1, 12)), 6)
  expect_equal(nrow(gate_house(1, 12)), 5)
})

test_that("get_gate dispatches on the new names", {
  for (g in c("not", "xor", "vote", "house")) {
    out <- get_gate(1, 2, gate = g, size = 0.5, res = 10)
    expect_named(out, c("x", "y"))
    expect_equal(mean(range(out$x)), 1, tolerance = 1e-8)
  }
})

all_types_tree <- function() {
  nodes <- tibble::tibble(
    id = 1:14,
    event = c("Top", "A", "B", "N", "X", "V", "e1", "e2", "e3", "e4", "e5",
              "H1", "H0", "e6"),
    type = c("top", "and", "or", "not", "xor", "vote", "basic", "basic",
             "basic", "basic", "basic", "true", "false", "basic"),
    k = c(rep(NA, 5), 2, rep(NA, 8))
  )
  edges <- tibble::tibble(
    from = c(1, 1, 1, 2, 2, 3, 3, 4, 5, 5, 6, 6, 6),
    to = c(2, 3, 4, 5, 6, 7, 12, 8, 9, 13, 10, 11, 14)
  )
  list(nodes = nodes, edges = edges)
}

test_that("plot draws every type and the legend lists each once", {
  tr <- all_types_tree()
  p <- plot(illustrate(tr$nodes, tr$edges, type = "both"))
  expect_s3_class(p, "ggplot")
  b <- ggplot2::ggplot_build(p)
  expect_setequal(
    unlist(b$plot$scales$get_scales("fill")$get_labels()),
    c("Top Event", "And Gate", "Or Gate", "Not Gate", "Xor Gate",
      "Voting Gate", "Basic Event", "House Event (true)", "House Event (false)")
  )
})

test_that("a voting gate is labelled k/n", {
  tr <- all_types_tree()
  p <- plot(illustrate(tr$nodes, tr$edges, type = "both"))
  labs <- unlist(lapply(p$layers, function(l) if (is.data.frame(l$data)) l$data[["label"]]))
  expect_true("V\n2/3" %in% labs)
})

test_that("one tree per new type plots", {
  for (ty in c("not", "xor", "vote")) {
    nodes <- tibble::tibble(
      id = 1:4, event = c("T", "G", "a", "b"),
      type = c("top", ty, "basic", "basic"), k = c(NA, 1, NA, NA))
    edges <- tibble::tibble(from = c(1, 2, 2), to = c(2, 3, 4))
    if (ty == "not") { nodes <- nodes[1:3, ]; edges <- edges[1:2, ] }
    expect_s3_class(plot(illustrate(nodes, edges, type = "both")), "ggplot")
  }
  nodes <- tibble::tibble(id = 1:3, event = c("T", "a", "H"),
                          type = c("top", "basic", "true"))
  edges <- tibble::tibble(from = c(1, 1), to = 2:3)
  expect_s3_class(plot(illustrate(nodes, edges, type = "both")), "ggplot")
})
