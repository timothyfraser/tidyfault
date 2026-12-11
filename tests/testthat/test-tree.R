bundled = function() {
  list(fakenodes = list(fakenodes, fakeedges), ai = list(ai_nodes, ai_edges),
       security = list(security_nodes, security_edges), db = list(db_nodes, db_edges),
       it = list(it_security_nodes, it_security_edges), breach = list(breach_nodes, breach_edges))
}

test_that("bundled node tables use basic with levels top, and, or, basic", {
  for (tr in bundled()) {
    expect_identical(levels(tr[[1]]$type), c("top", "and", "or", "basic"))
  }
})

test_that("as_tree keeps row order and extra columns", {
  tr = minimal_or_top_tree()
  tr$nodes$label = c("a", "b", "c", "d")
  out = as_tree(tr$nodes, tr$edges)
  expect_identical(out$id, tr$nodes$id)
  expect_identical(out$label, tr$nodes$label)
  expect_identical(as.character(out$type), c("top", "or", "basic", "basic"))
})

test_that("old trees typed not read as basic, with one message per session", {
  rlang::reset_message_verbosity("tidyfault_not_is_basic")
  for (tr in bundled()) {
    old = tr[[1]]
    levels(old$type)[levels(old$type) == "basic"] = "not"
    new = tr[[1]]
    expect_message(g_old <- curate(old, tr[[2]]), "read as a basic event")
    expect_no_message(g_new <- curate(new, tr[[2]]))
    expect_identical(g_old, g_new)
    expect_identical(equate(g_old), equate(g_new))
    expect_identical(concentrate(g_old), concentrate(g_new))
    rlang::reset_message_verbosity("tidyfault_not_is_basic")
  }
  old = fakenodes
  old$type = as.character(old$type)
  old$type[old$type == "basic"] = "not"
  rlang::reset_message_verbosity("tidyfault_not_is_basic")
  expect_message(as_tree(old, fakeedges))
  expect_no_message(as_tree(old, fakeedges))
})

test_that("an unknown type errors and lists the allowed values", {
  tr = minimal_or_top_tree()
  tr$nodes$type = factor(c("top", "or", "basic", "leaf"))
  expect_error(as_tree(tr$nodes, tr$edges), "\"leaf\".*one of.*\"top\".*\"vote\".*\"false\"")
})

test_that("a leaf with a child errors", {
  tr = minimal_or_top_tree()
  tr$edges = rbind(tr$edges, data.frame(from = 3L, to = 4L))
  expect_error(as_tree(tr$nodes, tr$edges), "basic event `A` has 1 child")
})

test_that("a gate name with two types errors", {
  nodes = tibble::tibble(id = 1:5, event = c("T", "G", "G", "A", "B"),
                         type = c("top", "or", "and", "basic", "basic"))
  edges = tibble::tibble(from = c(1, 2, 3, 3), to = c(2, 4, 4, 5))
  expect_error(as_tree(nodes, edges), "gate `G` has more than one type")
})

test_that("event names that cannot be represented error", {
  for (bad in c("", "a`b", "a*b", "!A", "not", "xor", "vote")) {
    tr = minimal_or_top_tree()
    tr$nodes$event[3] = bad
    expect_error(as_tree(tr$nodes, tr$edges), "event name", info = bad)
  }
  tr = minimal_or_top_tree()
  tr$nodes$event[3] = NA
  expect_error(as_tree(tr$nodes, tr$edges), "empty or missing")
  tr = minimal_or_top_tree()
  tr$nodes$event[3:4] = c("A-1", "Pump 1")
  expect_no_error(as_tree(tr$nodes, tr$edges))
})

test_that("a factor `type` stays a factor, and text stays text", {
  expect_identical(levels(curate(fakenodes, fakeedges)$type), c("top", "and", "or", "basic"))
  expect_identical(levels(illustrate(fakenodes, fakeedges, type = "both")$nodes$type),
                   c("top", "and", "or", "basic"))
  old = fakenodes
  levels(old$type)[levels(old$type) == "basic"] = "not"
  expect_identical(suppressMessages(curate(old, fakeedges)), curate(fakenodes, fakeedges))
  text = dplyr::mutate(fakenodes, type = as.character(type))
  expect_type(curate(text, fakeedges)$type, "character")
})

test_that("a basic event that carries a gate's name stands for that gate", {
  nodes = tibble::tibble(
    id = 1:9, event = c("T", "G", "L", "R", "S", "A", "S", "B", "C"),
    type = c("top", "and", "or", "or", "and", "basic", "basic", "basic", "basic"))
  edges = tibble::tibble(from = c(1, 2, 2, 3, 3, 4, 4, 5, 5), to = c(2, 3, 4, 5, 6, 7, 6, 8, 9))
  gates = curate(nodes, edges)
  expect_identical(concentrate(gates), c("A", "B*C"))
  expect_identical(names(formals(formulate(equate(gates)))), c("A", "B", "C"))
})
