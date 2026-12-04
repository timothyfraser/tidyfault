# The same tree twice: with odd event names and with plain ones. B sits between
# the odd names in the alphabet, and A is also the start of `A-1`.
odd <- c("A-1", "Pump 1", "2B", "B", "x (old) + y", "back\\slash", "1")
# Plain names in the same sorted order, so that random draws go to the same events
plain <- paste0("E", match(odd, sort(odd)))

named_tree <- function(ev) {
  event <- c("T", "Gate 1", "G2", "G3", ev, ev[4])
  list(
    nodes = tibble::tibble(id = seq_along(event), event = event,
                           type = c("top", "or", "and", "or", rep("basic", 8))),
    edges = tibble::tibble(from = c(1, 2, 2, 3, 3, 3, 4, 4, 4, 4),
                           to = c(2, 3, 5, 4, 6, 12, 7, 8, 9, 10))
  )
}
# `1` is under G2 too, so that every name is used
with_last <- function(tree) {
  tree$edges <- rbind(tree$edges, tibble::tibble(from = 3, to = 11))
  tree
}

f_odd <- tree_f(with_last(named_tree(odd)))
f_plain <- tree_f(with_last(named_tree(plain)))
p <- c(0.1, 0.2, 0.3, 0.4, 0.15, 0.25, 0.35)
as_row <- function(x, nm) tibble::as_tibble(as.list(stats::setNames(x, nm)))
P <- function(nm) dplyr::bind_rows(as_row(p, nm), as_row(rev(p), nm))

test_that("names are plain in `items` and in backticks in `set` and the equation", {
  tree <- with_last(named_tree(odd))
  gates <- curate(tree$nodes, tree$edges)
  expect_identical(gates$items[[which(gates$gate == "Gate 1")]], c("G2", "A-1"))
  expect_identical(gates$set[gates$class == "top"], " (`Gate 1`) ")
  expect_identical(gates$set[gates$gate == "Gate 1"], " (G2 + `A-1`) ")
  expect_match(equate(gates), "`2B` + B + `x (old) + y` + `back\\\\slash`", fixed = TRUE)
  expect_setequal(names(formals(f_odd)), odd)
})

test_that("an event named 1 is an event when the tree has no house event", {
  f <- tree_f(tiny_tree("and", c("1", "A")))
  expect_setequal(names(formals(f)), c("1", "A"))
  expect_equal(quantify(f, c(`1` = 0.5, A = 0.5), prob = TRUE), 0.25)
})

test_that("odd names give the same answers as plain names", {
  for (fast in c(TRUE, FALSE)) {
    expect_equal(quantify(f_odd, P(odd), prob = TRUE, fast = fast),
                 quantify(f_plain, P(plain), prob = TRUE, fast = fast))
    expect_equal(quantify(f_odd, P(odd)[1, ], prob = TRUE, fast = fast),
                 quantify(f_plain, P(plain)[1, ], prob = TRUE, fast = fast))
    B <- as.data.frame(matrix(rep(0:1, length.out = 70), 10))
    expect_identical(quantify(f_odd, stats::setNames(B, odd), fast = fast),
                     quantify(f_plain, stats::setNames(B, plain), fast = fast))
  }
  key <- function(f, nm) {
    tt <- calculate(f)
    do.call(paste0, tt[c(nm, "outcome")])
  }
  expect_setequal(key(f_odd, odd), key(f_plain, plain))
})

test_that("cut sets, intervals and what-if tables take odd names", {
  to <- with_last(named_tree(odd))
  tp <- with_last(named_tree(plain))
  cuts <- function(tree, nm) {
    out <- strsplit(concentrate(curate(tree$nodes, tree$edges)), "*", fixed = TRUE)
    sort(vapply(out, function(x) paste(sort(match(x, nm)), collapse = " "), ""))
  }
  expect_identical(cuts(to, odd), cuts(tp, plain))

  ci_odd <- quantify_ci(f_odd, as_row(p, odd), n = 50, seed = 1)
  ci_plain <- quantify_ci(f_plain, as_row(p, plain), n = 50, seed = 1)
  expect_equal(ci_odd, ci_plain)
  if_odd <- quantify_if(f_odd, as_row(p, odd))
  if_plain <- quantify_if(f_plain, as_row(p, plain))
  num <- function(d) lapply(Filter(is.numeric, as.data.frame(d)), sort)
  expect_equal(num(if_odd), num(if_plain))
})

test_that("names that R reserves are refused", {
  for (bad in c("...", "..1")) {
    expect_error(tree_f(tiny_tree("or", c("A", bad))), "is reserved by R")
  }
  expect_setequal(names(formals(tree_f(tiny_tree("or", c("TRUE", "if"))))), c("TRUE", "if"))
})

test_that("tabulate() reads cut sets of events with any name", {
  odd <- tiny_tree("and", c("A-1", "Pump 1", "2B"))
  plain <- tiny_tree("and", c("A", "B", "C"))
  tab <- function(tree) {
    gates <- curate(tree$nodes, tree$edges)
    tabulate(concentrate(gates), formulate(equate(gates)))
  }
  expect_equal(tab(odd)[c("cutsets", "failures", "coverage")],
               tab(plain)[c("cutsets", "failures", "coverage")])
})
