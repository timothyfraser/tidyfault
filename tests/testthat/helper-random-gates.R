# A gate table as curate() writes it. Each gate is list(type, items, k).
gate_table <- function(gates, top = names(gates)[1]) {
  out <- tibble::tibble(
    gate = c("T", names(gates)),
    type = c("top", vapply(gates, function(g) g[[1]], "")),
    class = factor(c("top", rep("gate", length(gates))), levels = c("top", "gate")),
    items = c(list(top), unname(lapply(gates, function(g) g[[2]])))
  )
  out$k <- c(NA, vapply(gates, function(g) if (length(g) > 2L) g[[3]] else NA_real_, 0))
  out
}

# Gates that share gates, events and house events, parents first.
random_gates <- function(types, n_gates, events, house = c("0", "1")) {
  name <- paste0("G", seq_len(n_gates))
  gates <- lapply(seq_len(n_gates), function(g) {
    type <- sample(types, 1L)
    n <- switch(type, not = 1L, xor = 2L, vote = sample(2:5, 1L), sample(1:3, 1L))
    pool <- c(events, if (stats::runif(1) < 0.2) house)
    below <- name[seq_len(n_gates) > g]
    kids <- if (g < n_gates) name[g + 1L]
    kids <- unique(c(kids, sample(c(pool, below), n)))[seq_len(n)]
    list(type, kids, if (type == "vote") sample(n, 1L) else NA_real_)
  })
  stats::setNames(gates, name)
}
