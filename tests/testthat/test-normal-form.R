all_methods <- c("bottomup", "mocus_rcpp", "mocus_r", "mocus_original")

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

quiet_cuts <- function(...) suppressMessages(concentrate(...))

# The truth table, worked out from the gates alone: one row per state of the
# events, one column per gate. Gates come parents first.
truth <- function(gates, events) {
  x <- as.matrix(expand.grid(rep(list(0:1), length(events))))
  colnames(x) <- events
  x <- cbind(x, "0" = 0, "1" = 1)
  for (g in rev(names(gates))) {
    total <- rowSums(x[, gates[[g]][[2]], drop = FALSE])
    n <- length(gates[[g]][[2]])
    value <- switch(gates[[g]][[1]],
      and = total == n, or = total >= 1, not = total == 0, xor = total == 1,
      vote = total >= gates[[g]][[3]]
    )
    x <- cbind(x, as.integer(value))
    colnames(x)[ncol(x)] <- g
  }
  x
}

# In which rows does at least one of the cut sets happen?
covers <- function(cuts, x) {
  hit <- rep(FALSE, nrow(x))
  for (p in strsplit(cuts, "*", fixed = TRUE)) {
    ok <- rep(TRUE, nrow(x))
    for (e in p) ok <- ok & x[, sub("^!", "", e)] == !startsWith(e, "!")
    hit <- hit | ok
  }
  hit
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

# How many products the top-down search would list, before absorption. One
# random tree in a few hundred reaches millions.
raw_products <- function(data) {
  count <- function(x) {
    i <- match(x, data$gate)
    if (is.na(i)) return(1)
    kids <- vapply(data$items[[i]], count, 0)
    if (data$type[i] == "and") prod(kids) else sum(kids)
  }
  count(data$gate[1])
}

test_that("a voting gate gives its combinations", {
  two_of_three <- gate_table(list(G = list("vote", c("A", "B", "C"), 2)))
  for (m in all_methods) {
    expect_silent(cuts <- concentrate(two_of_three, m))
    expect_identical(cuts, c("A*B", "A*C", "B*C"), info = m)
  }
  x <- sprintf("e%02d", 1:20)
  for (k in c(1, 4, 19, 20)) {
    cuts <- concentrate(gate_table(list(G = list("vote", x, k))))
    expect_identical(cuts, as.vector(utils::combn(x, k, paste, collapse = "*")))
  }
  # Not "at least 2 of 3" is "at least 2 of 3 do not"
  not_vote <- gate_table(list(N = list("not", "G"), G = list("vote", c("A", "B", "C"), 2)))
  expect_identical(quiet_cuts(not_vote), c("!A*!B", "!A*!C", "!B*!C"))
})

test_that("a voting gate stays small where its combinations would not", {
  half <- gate_table(list(G = list("vote", paste0("e", 1:40), 20)))
  expect_lt(nrow(as_and_or(half)), 2 * 20 * 40)
})

test_that("house events fold away", {
  off <- gate_table(list(
    G = list("or", c("A", "H")), H = list("and", c("B", "0"))
  ))
  on <- gate_table(list(G = list("and", c("A", "H")), H = list("or", c("B", "1"))))
  kept <- gate_table(list(G = list("vote", c("A", "B", "1", "1"), 3)))
  for (m in all_methods) {
    expect_silent(cuts <- c(concentrate(off, m), concentrate(on, m), concentrate(kept, m)))
    expect_identical(cuts, c("A", "A", "A", "B"), info = m)
  }
})

test_that("an event that is itself named 1 is not a house event", {
  gates <- gate_table(list(G = list("and", c("1", "N")), N = list("not", "B")))
  gates$set <- c(" (G) ", " (`1` * N) ", " not(B) ")
  expect_identical(quiet_cuts(gates), "1*!B")
})

test_that("a constant top event gives no cut sets and says which constant", {
  never <- list(
    gate_table(list(G = list("and", c("A", "0")))),
    gate_table(list(G = list("xor", c("1", "1")))),
    gate_table(list(G = list("and", c("A", "N")), N = list("not", "A")))
  )
  for (g in never) {
    for (m in all_methods) {
      expect_message(cuts <- concentrate(g, m), "can never happen")
      expect_identical(cuts, character(0))
    }
  }
  always <- gate_table(list(G = list("or", c("A", "1"))))
  expect_message(cuts <- concentrate(always), "always happens")
  expect_identical(cuts, character(0))
})

test_that("NOT and XOR give negated events, with one message per call", {
  xor <- gate_table(list(G = list("xor", c("A", "B"))))
  for (m in all_methods) {
    msgs <- testthat::capture_messages(cuts <- concentrate(xor, m))
    expect_length(msgs, 1L)
    expect_match(msgs, "NOT or XOR gates")
    expect_identical(cuts, c("A*!B", "!A*B"), info = m)
  }
  expect_identical(quiet_cuts(gate_table(list(G = list("not", "A")))), "!A")
  twice <- gate_table(list(G = list("not", "H"), H = list("not", "A")))
  expect_identical(quiet_cuts(twice), "A")
  # A negated event counts as an event
  mixed <- gate_table(list(G = list("or", c("X", "C")), X = list("xor", c("A", "B"))))
  for (m in all_methods) {
    expect_identical(quiet_cuts(mixed, m, max_order = 1), "C", info = m)
  }
})

test_that("cut sets match the truth table for random trees with every gate type", {
  types <- c("and", "or", "not", "xor", "vote")
  for (seed in 1:100) {
    set.seed(seed)
    repeat {
      events <- LETTERS[seq_len(sample(5:8, 1L))]
      gates <- random_gates(types, sample(3:7, 1L), events)
      data <- gate_table(gates)
      if (raw_products(as_and_or(data)) <= 200) break
    }
    x <- truth(gates, events)
    cuts <- quiet_cuts(data)
    constant <- attr(as_and_or(data), "constant")
    expect_identical(covers(cuts, x) | isTRUE(constant), x[, "G1"] == 1, info = paste(seed))

    # No cut set needs an event both ways, or holds another cut set
    parts <- strsplit(cuts, "*", fixed = TRUE)
    expect_false(any(vapply(parts, function(p) anyDuplicated(sub("^!", "", p)) > 0L, NA)))
    expect_false(any(vapply(seq_along(parts), function(i) {
      any(vapply(parts[-i], function(p) all(p %in% parts[[i]]), NA))
    }, NA)), info = paste(seed))

    short <- cuts[lengths(parts) <= 2L]
    for (m in all_methods) {
      expect_identical(quiet_cuts(data, m), cuts, info = paste(seed, m))
      expect_identical(quiet_cuts(data, m, max_order = 2), short, info = paste(seed, m))
    }
  }
})

test_that("voting gates and house events alone give minimal cut sets and no message", {
  for (seed in 1:40) {
    set.seed(seed)
    events <- LETTERS[1:7]
    gates <- random_gates(c("and", "or", "vote"), 5L, events, house = "0")
    x <- truth(gates, events)
    data <- gate_table(gates)
    if (!is.null(attr(as_and_or(data), "constant"))) next
    expect_silent(cuts <- concentrate(data))
    expect_false(any(grepl("!", cuts, fixed = TRUE)))
    # A set of events causes the top event when nothing else has to happen
    fails <- x[x[, "G1"] == 1, events, drop = FALSE]
    parts <- apply(fails, 1L, function(s) events[s == 1], simplify = FALSE)
    expect_setequal(cuts, absorb_reference(parts))
  }
})

test_that("AND/OR tables are passed through as they are", {
  gates <- curate(it_security_nodes, it_security_edges)
  expect_identical(as_and_or(gates), gates)
})

test_that("each gate is written once, however often it is shared, at any depth", {
  # A chain of XOR gates with each gate used twice: 2^300 if written out
  n <- 300L
  g <- paste0("G", seq_len(n))
  gates <- lapply(seq_len(n), function(i) {
    if (i == n) return(list("xor", c("A", "B")))
    if (i %% 2L == 1L) list("xor", c(g[i + 1L], "1")) else list("vote", c(g[i + 1L], g[i + 1L], "A"), 2)
  })
  data <- gate_table(stats::setNames(gates, g))
  out <- as_and_or(data)
  expect_lt(nrow(out), 8L * n)
  expect_false(anyDuplicated(out$gate) > 0L)
  deep <- gate_table(stats::setNames(
    lapply(1:3000, function(i) list("not", if (i < 3000) paste0("G", i + 1L) else "A")),
    paste0("G", 1:3000)
  ))
  expect_identical(quiet_cuts(deep), "A")
})

test_that("malformed gates and loops are named", {
  expect_error(concentrate(gate_table(list(G = list("xor", c("A", "B", "C"))))), "`G` is an XOR gate")
  expect_error(concentrate(gate_table(list(G = list("not", c("A", "B"))))), "`G` is a NOT gate")
  expect_error(concentrate(gate_table(list(G = list("vote", c("A", "B"), 3)))), "`G` is a voting gate")
  no_k <- gate_table(list(G = list("vote", c("A", "B"), 2)))
  no_k$k <- NULL
  expect_error(concentrate(no_k), "`G` is a voting gate")
  loop <- gate_table(list(G = list("not", "H"), H = list("or", c("A", "G"))))
  expect_error(concentrate(loop), "in a loop: `G`, `H`")
})

test_that("tabulate() takes every method and refuses negated events", {
  gates <- curate(fakenodes, fakeedges)
  f <- formulate(equate(gates))
  cuts <- concentrate(gates)
  for (m in all_methods) {
    expect_identical(tabulate(cuts, f, method = m), tabulate(cuts, f), info = m)
  }
  expect_error(tabulate(cuts, f, method = "other"), "bottomup")
  for (bad in c("A*!B", "!A", "(A * !B)")) {
    expect_error(tabulate(bad, f), "negated events")
  }
})
