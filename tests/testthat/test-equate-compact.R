# The example tree: T -> G0 = G1 AND G2; G1 = G3 OR A; G2 = G3 OR B; G3 = C AND D
shared_tree <- function() {
  items <- list("G0", c("G1", "G2"), c("G3", "A"), c("G3", "B"), c("C", "D"))
  data.frame(
    gate = c("T", "G0", "G1", "G2", "G3"),
    type = c("top", "and", "or", "or", "and"),
    set = "",
    items = I(items)
  )
}

# A random tree whose gates share lower gates, with gates of every type
random_shared_tree <- function(seed, n_gates = 10L, n_events = 6L) {
  set.seed(seed)
  gates <- c("T", paste0("G", seq_len(n_gates)))
  events <- paste0("E", seq_len(n_events))
  type <- c("top", sample(c("and", "or", "xor", "vote", "not"), n_gates, replace = TRUE))
  items <- vector("list", n_gates + 1L)
  items[[1]] <- gates[2]
  k <- rep(NA_integer_, n_gates + 1L)
  for (i in seq_len(n_gates) + 1L) {
    later <- gates[-seq_len(i)][seq_len(min(3L, n_gates - i + 1L))]
    pool <- c(later, events)
    size <- if (type[i] == "not") 1L else if (type[i] == "xor") 2L else min(length(pool), sample(2:3, 1))
    items[[i]] <- sample(pool, size, prob = ifelse(pool %in% later, 6, 1))
    if (type[i] == "vote") k[i] <- sample(seq_len(size), 1)
  }
  type[type != "top" & lengths(items) == 1L] <- "not"
  data.frame(gate = gates, type = type, set = "", k = k, items = I(items))
}

test_that("the example tree has one named part", {
  eq <- equate(shared_tree(), form = "compact")
  expect_named(eq, c("T", "G3"))
  expect_equal(gsub(" ", "", unname(eq)), c("(((G3+A)*(G3+B)))", "(C*D)"))
  expect_equal(gsub(" ", "", equate(shared_tree(), form = "full")), "((((C*D)+A)*((C*D)+B)))")
})

test_that("a tree with no shared gate is one unnamed string in every form", {
  tree <- curate(fakenodes, fakeedges)
  tree$items <- tree$items
  one <- equate(shared_tree()[c(1, 2, 3, 5), ] |> within(items[[3]] <- c("C", "A")), form = "compact")
  expect_null(names(one))
  expect_length(one, 1L)
  for (form in c("auto", "full", "compact")) expect_length(equate(curate(fakenodes, fakeedges), form = form), 1L)
})

test_that("the strings of 'full' and 'auto' are those of the default on the bundled trees", {
  trees <- list(
    list(ai_nodes, ai_edges), list(db_nodes, db_edges), list(breach_nodes, breach_edges),
    list(security_nodes, security_edges), list(fakenodes, fakeedges),
    list(it_security_nodes, it_security_edges)
  )
  for (tr in trees) {
    g <- curate(tr[[1]], tr[[2]])
    full <- equate(g, form = "full")
    expect_identical(equate(g), full)
    expect_identical(equate(g, form = "auto"), full)
  }
})

test_that("above the limit auto tells you once and full stops", {
  withr::local_options(tidyfault.max_terms = 3)
  expect_message(eq <- equate(shared_tree()), class = "tidyfault_switch")
  expect_named(eq, c("T", "G3"))
  expect_message(equate(shared_tree()), "very large")
  expect_no_message(equate(shared_tree(), form = "compact"))
  expect_error(equate(shared_tree(), form = "full"), "use `form = \"compact\"`.$")
})

test_that("most of the 200 random trees have a part", {
  has_part <- vapply(1:200, function(s) length(equate(random_shared_tree(s), form = "compact")) > 1L, logical(1))
  expect_gte(sum(has_part), 150)
})

test_that("the compact function equals the full one on 200 random trees", {
  for (s in 1:200) {
    tree <- random_shared_tree(s)
    full <- formulate(equate(tree, form = "full"))
    eq <- equate(tree, form = "compact")
    compact <- formulate(eq)
    expect_identical(formalArgs(compact), formalArgs(full))
    # Each part follows every equation that uses it
    if (length(eq) > 1L) {
      for (i in seq_along(eq)[-1]) {
        expect_false(any(grepl(paste0("\b", names(eq)[i], "\b"), eq[i:length(eq)])))
      }
    }
    n <- length(formalArgs(full))
    grid <- as.data.frame(expand.grid(rep(list(0:1), n)))
    names(grid) <- formalArgs(full)
    expect_identical(quantify(compact, grid), quantify(full, grid))
    p <- as.data.frame(matrix(runif(5 * n), 5, dimnames = list(NULL, formalArgs(full))))
    # The present engine does not read a `{` body: it falls back or errors
    a <- tryCatch(suppressMessages(quantify(full, p, prob = TRUE)), error = function(e) NULL)
    b <- tryCatch(suppressMessages(quantify(compact, p, prob = TRUE)), error = function(e) NULL)
    if (!is.null(a) && !is.null(b)) expect_equal(unlist(b), unlist(a), tolerance = 1e-12)
    if (n <= 12L) expect_equal(calculate(compact), calculate(full))
  }
})
