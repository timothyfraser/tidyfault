test_that("the counts by size match the list of cut sets on every bundled tree", {
  trees <- golden_trees()
  for (nm in names(trees)) {
    gates <- curate(trees[[nm]]$nodes, trees[[nm]]$edges)
    got <- suppressMessages(count_cutsets(gates))
    cuts <- suppressMessages(concentrate(gates))
    n <- table(lengths(strsplit(cuts, "*", fixed = TRUE)))
    expect_identical(sum(got$n), as.numeric(length(cuts)), info = nm)
    expect_identical(got$order, as.integer(names(n)), info = nm)
    expect_identical(got$n, as.numeric(n), info = nm)
  }
})

test_that("the columns are an integer order and a double count, smallest first", {
  gates <- gate_table(list(G = list("and", c("A", "H")), H = list("or", c("B", "C", "D"))))
  got <- count_cutsets(gates)
  expect_s3_class(got, "tbl_df")
  expect_identical(names(got), c("order", "n"))
  expect_type(got$order, "integer")
  expect_type(got$n, "double")
  expect_identical(got$order, 2L)
  expect_identical(got$n, 3)
})

test_that("a constant top event gives no rows and the message", {
  empty <- tibble::tibble(order = integer(), n = numeric())
  never <- gate_table(list(G = list("and", c("A", "0"))))
  expect_message(got <- count_cutsets(never), "can never happen")
  expect_identical(got, empty)
  always <- gate_table(list(G = list("or", c("A", "1"))))
  expect_message(got <- count_cutsets(always), "always happens")
  expect_identical(got, empty)
})

test_that("a tree with NOT or XOR agrees with the list", {
  for (g in list(
    gate_table(list(G = list("xor", c("A", "H")), H = list("or", c("B", "C")))),
    gate_table(list(N = list("not", "G"), G = list("vote", c("A", "B", "C"), 2)))
  )) {
    cuts <- suppressMessages(concentrate(g))
    expect_message(got <- count_cutsets(g), "NOT or XOR")
    n <- table(lengths(strsplit(cuts, "*", fixed = TRUE)))
    expect_identical(got$order, as.integer(names(n)))
    expect_identical(got$n, as.numeric(n))
  }
})
