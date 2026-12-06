test_that("auto gives the bottom-up cut sets, with no message, on every bundled tree", {
  trees <- golden_trees()
  for (nm in names(trees)) {
    gates <- curate(trees[[nm]]$nodes, trees[[nm]]$edges)
    expect_no_message(auto <- concentrate(gates))
    expect_identical(auto, concentrate(gates, "bottomup"), info = nm)
  }
})

test_that("auto switches to the decision diagram with one message", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  withr::local_options(tidyfault.switch_sets = 0)
  expect_message(
    auto <- concentrate(gates),
    paste0("This tree is too large for the default method (a gate passed 0 candidate cut sets), ",
           "so the minimal cut sets were found with a binary decision diagram. The list is the same. ",
           "Choose with `method`."),
    class = "tidyfault_switch", fixed = TRUE)
  withr::local_options(tidyfault.switch_sets = 1e5)
  expect_identical(auto, concentrate(gates, "bottomup"))
  withr::local_options(tidyfault.switch_sets = 0)
  expect_no_message(concentrate(gates, "bottomup"))
  expect_no_message(concentrate(gates, "bdd"))
})

test_that("auto prints the budget with commas and applies max_order", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  withr::local_options(tidyfault.switch_sets = 1000)
  expect_message(concentrate(gates, max_order = 5), "passed 1,000 candidate", fixed = TRUE)
  expect_identical(suppressMessages(concentrate(gates, max_order = 5)),
                   concentrate(gates, "bottomup", max_order = 5))
})

test_that("trees with NOT or XOR gates never switch", {
  data <- gate_table(list(
    G1 = list("and", c("G2", "G3")),
    G2 = list("or", c("A", "B")),
    G3 = list("xor", c("C", "D"))))
  withr::local_options(tidyfault.switch_sets = 0)
  msgs <- character(0)
  auto <- withCallingHandlers(concentrate(data), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_length(msgs, 1L)
  expect_match(msgs, "This tree has NOT or XOR gates", fixed = TRUE)
  expect_identical(suppressMessages(concentrate(data, "bottomup")), auto)
})

test_that("bottomup keeps its error text and gains a class", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  withr::local_options(tidyfault.max_sets = 0)
  expect_error(
    concentrate(gates, "bottomup"),
    paste0("Gate G1 produced more than 0 candidate cut sets. ",
           "Use `max_order` to keep only cut sets up to a given size."),
    class = "tidyfault_too_many_sets", fixed = TRUE)
})

test_that("tabulate works with the default method", {
  gates <- curate(fakenodes, fakeedges)
  f <- formulate(equate(gates))
  expect_s3_class(tabulate(concentrate(gates), formula = f), "data.frame")
})
