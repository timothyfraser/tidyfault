cutsets_for <- function(nodes, edges, method = "mocus_rcpp") {
  concentrate(curate(nodes, edges), method = method)
}

test_that("concentrate gives the recorded cutsets on bundled trees", {
  data("fakenodes", "fakeedges", package = "tidyfault")
  data("breach_nodes", "breach_edges", package = "tidyfault")
  data("ai_nodes", "ai_edges", package = "tidyfault")
  data("db_nodes", "db_edges", package = "tidyfault")
  data("security_nodes", "security_edges", package = "tidyfault")
  data("it_security_nodes", "it_security_edges", package = "tidyfault")

  expect_identical(cutsets_for(fakenodes, fakeedges), c("B*C", "A*B*D"))
  expect_identical(
    cutsets_for(breach_nodes, breach_edges),
    c("Insider", "Unauthorized", "Credential*Phishing")
  )
  expect_identical(
    cutsets_for(db_nodes, db_edges),
    c("AF", "AUF", "DC", "NF", "BF*SF", "HF*MF")
  )
  expect_identical(
    cutsets_for(security_nodes, security_edges),
    c("MW", "PH", "UA", "ES*VE", "N2F*WP")
  )
  expect_identical(cutsets_for(ai_nodes, ai_edges), c("AF", "CWE", "RL", "TO"))
  expect_identical(
    cutsets_for(it_security_nodes, it_security_edges),
    c("DA*EP*IM", "LR*MN*PM", "MN*PC*PM", "PO*VS*WB")
  )
})

test_that("all MOCUS methods give the same cutsets", {
  data("fakenodes", "fakeedges", package = "tidyfault")
  expected <- cutsets_for(fakenodes, fakeedges)
  expect_identical(cutsets_for(fakenodes, fakeedges, "mocus_r"), expected)
  expect_identical(cutsets_for(fakenodes, fakeedges, "mocus_original"), expected)
})

test_that("concentrate does not warn", {
  data("fakenodes", "fakeedges", package = "tidyfault")
  expect_no_warning(cutsets_for(fakenodes, fakeedges))
})

test_that("a variable named outcome does not change the result", {
  data("db_nodes", "db_edges", package = "tidyfault")
  expected <- cutsets_for(db_nodes, db_edges)

  outcome <- 1
  expect_identical(cutsets_for(db_nodes, db_edges), expected)

  had_global <- exists("outcome", envir = globalenv(), inherits = FALSE)
  old_global <- if (had_global) get("outcome", envir = globalenv())
  assign("outcome", 1, envir = globalenv())
  on.exit(
    if (had_global) {
      assign("outcome", old_global, envir = globalenv())
    } else {
      rm("outcome", envir = globalenv())
    },
    add = TRUE
  )
  expect_identical(cutsets_for(db_nodes, db_edges), expected)
})

test_that("absorption drops duplicates and supersets and orders cutsets", {
  products <- list(c("C", "B"), c("A", "B", "D"), c("B", "C"), c("B", "C", "E"), "Z")
  expect_identical(
    tidyfault:::absorb_cutsets(products),
    c("Z", "B*C", "A*B*D")
  )
  expect_identical(tidyfault:::absorb_cutsets(list()), character(0))
})

test_that("compiled absorption matches the reference on bundled trees", {
  sets <- list(
    c("fakenodes", "fakeedges"), c("breach_nodes", "breach_edges"),
    c("ai_nodes", "ai_edges"), c("db_nodes", "db_edges"),
    c("security_nodes", "security_edges"),
    c("it_security_nodes", "it_security_edges")
  )
  for (s in sets) {
    e <- new.env()
    data(list = s, package = "tidyfault", envir = e)
    products <- mocus_rcpp(curate(e[[s[1]]], e[[s[2]]]))
    expect_identical(tidyfault:::absorb_cutsets(products), absorb_reference(products))
  }
})

test_that("compiled absorption matches the reference on random trees", {
  for (seed in 1:30) {
    sim <- simulate(n_gates = 2L + seed %% 5L, n_basic = 6L + seed %% 9L, seed = seed)
    gates <- curate(sim$nodes, sim$edges)
    products <- mocus_rcpp(gates)
    expected <- absorb_reference(products)
    expect_identical(concentrate(gates), expected)
    expect_identical(concentrate(gates, "mocus_r"), expected)
    expect_identical(concentrate(gates, "mocus_original"), expected)
  }
})

test_that("absorption handles a repeated event", {
  products <- list(c("A", "B", "A"), c("B", "A"), c("A", "C", "B"), c("C", "C"))
  expect_identical(tidyfault:::absorb_cutsets(products), c("C", "A*B"))
  expect_identical(tidyfault:::absorb_cutsets(products), absorb_reference(products))
})

test_that("an AND of five 4-event OR gates has 1,024 cut sets", {
  tree <- and_of_ors_tree(5L, 4L)
  gates <- curate(tree$nodes, tree$edges)
  cuts <- concentrate(gates)
  expect_length(cuts, 1024L)
  expect_identical(concentrate(gates, "mocus_r"), cuts)
})
