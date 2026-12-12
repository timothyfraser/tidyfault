failing <- function(tree) {
  tt <- calculate(tree_f(tree))
  tt <- tt[tt$outcome == 1, setdiff(names(tt), "outcome")]
  sort(do.call(paste0, tt))
}

test_that("each gate type fails on the right rows of the truth table", {
  expect_identical(failing(tiny_tree("vote", c("A", "B", "C"), k = 2)), c("011", "101", "110", "111"))
  expect_identical(failing(tiny_tree("vote", c("A", "B", "C"), k = 1)),
                   failing(tiny_tree("or", c("A", "B", "C"))))
  expect_identical(failing(tiny_tree("vote", c("A", "B", "C"), k = 3)), "111")
  expect_identical(failing(tiny_tree("xor")), c("01", "10"))
  expect_identical(failing(tiny_tree("not", "A")), "0")
})

test_that("the gates table and the equation use the grammar of the new gates", {
  vote <- curate(tiny_tree("vote", c("A", "B", "C"), k = 2)$nodes,
                 tiny_tree("vote", c("A", "B", "C"), k = 2)$edges)
  expect_identical(vote$set, c(" (G) ", " vote(2, A, B, C) "))
  expect_identical(vote$k, c(NA, 2L))
  expect_identical(equate(vote), " ( vote(2, A, B, C) ) ")

  xor_tree <- tiny_tree("xor")
  gates <- curate(xor_tree$nodes, xor_tree$edges)
  expect_identical(gates$set[2], " xor(A, B) ")
  expect_named(gates, c("gate", "type", "class", "n", "set", "items"))
  not_tree <- tiny_tree("not", "A")
  expect_identical(curate(not_tree$nodes, not_tree$edges)$set[2], " not(A) ")
})

test_that("a NOT gate works under an AND gate, over a gate and over shared events", {
  nodes <- tibble::tibble(id = 1:6, event = c("T", "G", "N", "O", "A", "B"),
                          type = c("top", "and", "not", "or", "basic", "basic"))
  # A and not(B)
  edges <- tibble::tibble(from = c(1, 2, 2, 3), to = c(2, 5, 3, 6))
  expect_identical(failing(list(nodes = nodes[-4, ], edges = edges)), "10")
  # A and not(A or B): never
  edges <- tibble::tibble(from = c(1, 2, 2, 3, 4, 4), to = c(2, 5, 3, 4, 5, 6))
  expect_identical(failing(list(nodes = nodes, edges = edges)), character(0))
})

test_that("a house event is a constant in the gates table, the equation and the function", {
  on_and <- tiny_tree("and", c("A", "H"), c("basic", "true"))
  gates <- curate(on_and$nodes, on_and$edges)
  expect_identical(gates$items[[2]], c("A", "1"))
  expect_identical(gates$set[2], " (A * 1) ")
  expect_identical(failing(on_and), "1")
  expect_identical(failing(tiny_tree("or", c("A", "H"), c("basic", "true"))), c("0", "1"))
  expect_identical(failing(tiny_tree("and", c("A", "H"), c("basic", "false"))), character(0))
  expect_identical(failing(tiny_tree("or", c("A", "H"), c("basic", "false"))), "1")
  # Two different house events are two inputs
  expect_identical(failing(tiny_tree("vote", c("A", "H1", "H2"), c("basic", "true", "true"), k = 2)),
                   c("0", "1"))
  expect_error(tree_f(tiny_tree("or", c("1", "H"), c("basic", "true"))), "stands for a house event")
})

test_that("a tree of house events only gives a constant", {
  for (type in c("and", "or")) {
    f <- tree_f(tiny_tree(type, c("H1", "H2"), c("true", "false")))
    expect_length(formals(f), 0)
    expect_identical(calculate(f)$outcome, as.numeric(type == "or"))
    none <- tibble::tibble(scenario = 1:3)
    for (fast in c(TRUE, FALSE)) {
      expect_identical(quantify(f, none, fast = fast), rep(type == "or", 3))
      expect_equal(quantify(f, none, prob = TRUE, fast = fast), rep(as.numeric(type == "or"), 3))
    }
  }
})

test_that("wrong numbers of inputs and wrong thresholds are errors that name the gate", {
  abc <- c("A", "B", "C")
  for (bad in list(tiny_tree("vote", abc), tiny_tree("vote", abc, k = 0), tiny_tree("vote", abc, k = 1.5))) {
    expect_error(tree_f(bad), "voting gate `G` needs a whole number")
  }
  expect_error(tree_f(tiny_tree("vote", abc, k = 4)), "`G` needs at least `k` = 4 different inputs but has 3")
  expect_error(tree_f(tiny_tree("xor", abc)), "xor gate `G` needs exactly 2 different inputs but has 3")
  expect_error(tree_f(tiny_tree("xor", c("A", "A"))), "xor gate `G` needs exactly 2 different inputs but has 1")
  expect_error(tree_f(tiny_tree("not", c("A", "B"))), "not gate `G` needs exactly 1 input but has 2")
  expect_error(tree_f(tiny_tree("or", character())), "or gate `G` needs at least 1 input but has 0")
  lost <- tiny_tree("or")
  lost$edges$to[3] <- 99L
  expect_error(tree_f(lost), "`G` has an edge to id 99, which is not in `nodes`")
})

test_that("gates are identified by name: one type, and each child once", {
  nodes <- tibble::tibble(id = 1:8, event = c("T", "R", "G", "G", "A", "B", "A", "B"),
                          type = c("top", "or", "vote", "vote", rep("basic", 4)),
                          k = c(NA, NA, 2, 2, NA, NA, NA, NA))
  edges <- tibble::tibble(from = c(1, 2, 2, 3, 3, 4, 4), to = c(2, 3, 4, 5, 6, 7, 8))
  gates <- curate(nodes, edges)
  expect_identical(gates$gate, c("T", "G", "R"))
  expect_identical(gates$items, list("R", c("A", "B"), "G"))
  expect_identical(gates$n, c(1L, 2L, 1L))
  # The second node of a gate may leave out its inputs
  expect_identical(curate(nodes, edges[1:5, ]), gates)

  nodes$k[4] <- 1
  expect_error(curate(nodes, edges), "voting gate `G` has more than one `k`")
  nodes$type[4] <- "and"
  expect_error(curate(nodes, edges), "gate `G` has more than one type")
})

test_that("the top event may sit over a gate of any type, and only over a gate", {
  expect_error(tree_f(list(nodes = tibble::tibble(id = 1:2, event = c("T", "H"), type = c("top", "true")),
                           edges = tibble::tibble(from = 1, to = 2))),
               "is of type \"true\", not a gate")
})

test_that("gate functions are vectorised, count 1 or more as failed and keep missing values", {
  x <- c(0, 1, 2, NA)
  expect_identical(tidyfault:::not(x), c(1, 0, 0, NA))
  expect_identical(tidyfault:::xor(x, 1), c(1, 0, 0, NA))
  expect_identical(tidyfault:::vote(2, x, 3, 0), c(0, 1, 1, NA))
  expect_identical(tidyfault:::vote(1, 1, NA), NA_real_)
  expect_false("xor" %in% getNamespaceExports("tidyfault"))
})

test_that("the printed function names the package as its environment", {
  f <- tree_f(tiny_tree("xor"))
  expect_identical(environment(f), asNamespace("tidyfault"))
  expect_identical(utils::tail(utils::capture.output(print(f)), 1), "<environment: namespace:tidyfault>")
})

test_that("quantify() is right for the new gates, fast and not", {
  nand <- list(nodes = tibble::tibble(id = 1:5, event = c("T", "N", "G", "A", "B"),
                                      type = c("top", "not", "and", "basic", "basic")),
               edges = tibble::tibble(from = c(1, 2, 3, 3), to = c(2, 3, 4, 5)))
  two_of_three <- tree_f(tiny_tree("vote", c("A", "B", "C"), k = 2))
  for (fast in c(TRUE, FALSE)) {
    expect_equal(quantify(two_of_three, rep(0.1, 3), prob = TRUE, fast = fast), 0.028)
    expect_equal(quantify(tree_f(tiny_tree("xor")), c(0.5, 0.5), prob = TRUE, fast = fast), 0.5)
    expect_equal(quantify(tree_f(nand), c(0.5, 0.5), prob = TRUE, fast = fast), 0.75)
    grid <- tidyr::expand_grid(A = 0:1, B = 0:1, C = 0:1)
    expect_identical(quantify(two_of_three, grid, fast = fast), rowSums(grid) >= 2)
  }
})

test_that("a deep equation gives the same function as the parser of R", {
  deep <- tidyfault:::parse_equation
  for (types in list(c("and", "or"), c("and", "not", "vote", "or", "xor"))) {
    eq <- equate(curate(chain_tree(30, types)$nodes, chain_tree(30, types)$edges))
    eq <- gsub("E7", "`Pump (7)`", eq, fixed = TRUE)
    usual <- deep(eq)
    expect_identical(usual, parse(text = eq, keep.source = FALSE)[[1]])
    for (d in c(1L, 2L, 7L, 20L)) expect_identical(deep(eq, max_depth = d), usual, info = d)
  }
})

test_that("a chain of 500 gates works in quantify()", {
  f <- tree_f(chain_tree(500))
  expect_length(formals(f), 501)
  # G500 is an OR gate; each AND multiplies by its own input, each OR adds its own
  by_hand <- function(x) {
    out <- x[["E501"]]
    for (i in 500:1) out <- if (i %% 2 == 1) x[[paste0("E", i)]] & out else x[[paste0("E", i)]] | out
    out
  }
  set.seed(1)
  x <- as.data.frame(matrix(stats::rbinom(20 * 501, 1, 0.8), 20, dimnames = list(NULL, names(formals(f)))))
  want <- by_hand(x)
  expect_length(unique(want), 2)
  # Several calls, because R compiles a function after its second call
  for (i in 1:3) expect_identical(quantify(f, x), want)
  expect_identical(quantify(f, x, fast = FALSE), want)

  p <- 0.3
  for (i in 500:1) p <- if (i %% 2 == 1) 0.3 * p else 1 - 0.7 * (1 - p)
  expect_equal(quantify(f, stats::setNames(rep(0.3, 501), names(formals(f))), prob = TRUE), p)
})

test_that("a chain of 500 gates of every type works in quantify()", {
  types <- c("and", "not", "vote", "or", "xor")
  f <- tree_f(chain_tree(500, types))
  set.seed(2)
  x <- as.data.frame(matrix(stats::rbinom(20 * length(formals(f)), 1, 0.7), 20,
                            dimnames = list(NULL, names(formals(f)))))
  want <- x[["E501"]] == 1
  for (i in 500:1) {
    own <- x[[paste0("E", i)]] == 1
    want <- switch(rep_len(types, 500)[i], and = own & want, or = , vote = own | want,
                   not = !want, xor = own != want)
  }
  for (i in 1:3) expect_identical(quantify(f, x), want)
})

test_that("eval_logical_walk() needs no C stack and agrees with eval_logical()", {
  walk <- tidyfault:::eval_logical_walk
  ev <- tidyfault:::eval_logical
  set.seed(3)
  logical_args <- function(f, n = 20) {
    nm <- names(formals(f))
    out <- lapply(stats::setNames(nm, nm), function(i) sample(c(TRUE, FALSE), n, replace = TRUE))
    out[[nm[1]]][1] <- NA
    out
  }

  f <- tree_f(chain_tree(500))
  x <- logical_args(f)
  want <- x[["E501"]]
  for (i in 500:1) want <- if (i %% 2 == 1) x[[paste0("E", i)]] & want else x[[paste0("E", i)]] | want
  expect_identical(walk(f, x), want)
  expect_identical(ev(f, x), want)

  types <- c("and", "not", "vote", "or", "xor")
  f <- tree_f(chain_tree(500, types))
  x <- logical_args(f)
  want <- x[["E501"]]
  for (i in 500:1) {
    own <- x[[paste0("E", i)]]
    want <- switch(rep_len(types, 500)[i], and = own & want, or = , vote = own | want,
                   not = !want, xor = own != want)
  }
  expect_identical(walk(f, x), want)
  expect_identical(ev(f, x), want)

  trees <- list(
    db = list(db_nodes, db_edges), ai = list(ai_nodes, ai_edges),
    breach = list(breach_nodes, breach_edges), security = list(security_nodes, security_edges),
    it_security = list(it_security_nodes, it_security_edges), fake = list(fakenodes, fakeedges)
  )
  for (nm in names(trees)) {
    f <- formulate(equate(curate(trees[[nm]][[1]], trees[[nm]][[2]])))
    x <- logical_args(f, 50)
    expect_identical(walk(f, x), ev(f, x), info = nm)
    expect_identical(walk(f, lapply(x, as.numeric)), ev(f, lapply(x, as.numeric)), info = nm)
  }
})

test_that("eval_logical_walk() keeps the meaning of a small body", {
  walk <- tidyfault:::eval_logical_walk
  f <- formulate("not(P) * xor(Q, R) + vote(2, P, Q, R) + 0")
  x <- list(P = c(TRUE, FALSE, NA), Q = c(TRUE, TRUE, FALSE), R = c(FALSE, TRUE, TRUE))
  expect_identical(walk(f, x), tidyfault:::eval_logical(f, x))
  expect_error(walk(f, x[1:2]), "not found")
  expect_identical(walk(formulate("A"), list(A = c(TRUE, NA))), c(TRUE, NA))
})

test_that("eval_logical() falls back to the walk when eval() nests too deeply", {
  skip_if_not_installed("withr")
  ev <- tidyfault:::eval_logical
  # eval() needs more than 500 nested evaluations for 500 gates; the walk and
  # testthat's own frames fit under 150, so 300 leaves room both ways
  limit <- 300L
  set.seed(4)
  for (types in list(c("and", "or"), c("and", "not", "vote", "or", "xor"))) {
    f <- tree_f(chain_tree(500, types))
    nm <- names(formals(f))
    x <- lapply(stats::setNames(nm, nm), function(i) sample(c(TRUE, FALSE), 20, replace = TRUE))
    want <- x[["E501"]]
    for (i in 500:1) {
      own <- x[[paste0("E", i)]]
      want <- switch(rep_len(types, 500)[i], and = own & want, or = , vote = own | want,
                     not = !want, xor = own != want)
    }
    withr::with_options(list(expressions = limit), {
      # eval() alone must fail here. Not expect_error(), whose own handler overflows
      # again, and not the message, which is translated in other languages
      plain <- tryCatch(
        {
          eval(body(f), list2env(x, parent = tidyfault:::logical_ops()))
          "no error"
        },
        error = function(e) "error"
      )
      expect_identical(plain, "error")
      expect_silent(got <- ev(f, x))
    })
    expect_identical(got, want)
  }
})
