# Pins what tidyfault 0.1.0 returns. Never regenerate golden.rds to make this pass.
test_that("results match the frozen golden file", {
  skip_on_cran()  # about 20 seconds
  expected = readRDS(testthat::test_path("_golden", "golden.rds"))
  actual = suppressMessages(make_golden())
  expect_identical(names(actual), names(expected))

  extra = "it_security_extra"
  trees = setdiff(names(expected), extra)
  for (nm in trees) {
    a = actual[[nm]]
    e = expected[[nm]]
    expect_identical(a$curate[c("gate", "type")], e$curate[c("gate", "type")], info = nm)
    expect_identical(a$curate$items, e$curate$items, info = nm)
    expect_identical(a$curate$set, e$curate$set, info = nm)
    expect_identical(as.character(a$curate$class), as.character(e$curate$class), info = nm)
    expect_equal(a$curate$n, e$curate$n, info = nm)
    expect_identical(a$equate, e$equate, info = nm)
    expect_identical(a$formals, e$formals, info = nm)
    expect_identical(a$body, e$body, info = nm)
    expect_identical(a$concentrate, e$concentrate, info = nm)
    expect_equal(a$quantify_prob, e$quantify_prob, tolerance = 1e-12, info = nm)
    expect_equal(a$quantify_binary, e$quantify_binary, tolerance = 1e-12, info = nm)
  }
  # Bit for bit where the file was written; other platforms' math libraries may
  # differ in the last digit.
  if (.Platform$OS.type == "windows")
    expect_identical(actual[[extra]], expected[[extra]])
  else
    expect_equal(actual[[extra]], expected[[extra]], tolerance = 1e-12)
})
