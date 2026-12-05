# A tree with one gate `G` of the given type over leaves. `events` are the names
# of its inputs, `leaf` their types and `k` the threshold of a voting gate.
tiny_tree <- function(type, events = LETTERS[1:2], leaf = "basic", k = NULL) {
  n <- length(events)
  nodes <- tibble::tibble(
    id = seq_len(n + 2L),
    event = c("T", "G", events),
    type = c("top", type, rep_len(leaf, n))
  )
  if (!is.null(k)) nodes$k <- c(NA, k, rep(NA, n))
  list(nodes = nodes, edges = tibble::tibble(from = c(1L, rep(2L, n)), to = seq_len(n + 1L) + 1L))
}

# The function of a tree, from its two tables.
tree_f <- function(tree) formulate(equate(curate(tree$nodes, tree$edges)))

# A chain of `n` gates of the given types, each over one basic event of its own
# (E1, E2, ...) and the next gate; the last gate is over two basic events. A NOT
# gate has only the next gate below it.
chain_tree <- function(n, types = c("and", "or")) {
  type <- rep_len(types, n)
  g <- paste0("G", seq_len(n))
  e <- paste0("E", seq_len(n + 1L))
  own <- type != "not"
  event <- c("T", g, e)
  nodes <- tibble::tibble(event = event, type = c("top", type, rep("basic", n + 1L)))
  if ("vote" %in% type) nodes$k <- ifelse(nodes$type == "vote", 1L, NA)
  nodes <- tibble::add_column(nodes, id = seq_along(event), .before = 1)
  edges <- tibble::tibble(
    from = c("T", g[own], g),
    to = c("G1", e[c(own, FALSE)], c(g[-1], e[n + 1L]))
  )
  edges$from <- match(edges$from, event)
  edges$to <- match(edges$to, event)
  list(nodes = nodes[nodes$id %in% c(1L, edges$to), ], edges = edges)
}
