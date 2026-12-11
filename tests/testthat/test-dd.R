dd_random_gates = function(n_events) {
  n_gates = sample(1:8, 1)
  type = integer(0)
  k = integer(0)
  kind = integer(0)
  val = integer(0)
  start = integer(0)
  end = integer(0)
  for (g in seq_len(n_gates)) {
    t = sample(1:5, 1)
    n_in = if (t == 3) 1L else sample(2:4, 1)
    kd = sample(c(0L, 1L, 1L, 1L, 2L), n_in, replace = TRUE)
    if (g == 1) kd[kd == 0L] = 1L
    v = ifelse(
      kd == 0L,
      sample.int(max(g - 1, 1), n_in, replace = TRUE) - 1L,
      ifelse(kd == 1L, sample.int(n_events, n_in, replace = TRUE) - 1L,
             sample(0:1, n_in, replace = TRUE))
    )
    start = c(start, length(kind))
    kind = c(kind, kd)
    val = c(val, as.integer(v))
    end = c(end, length(kind))
    type = c(type, t)
    k = c(k, sample.int(n_in + 1L, 1) - 1L)
  }
  list(type = as.integer(type), k = as.integer(k), start = as.integer(start),
       end = as.integer(end), kind = kind, val = val)
}

dd_truth = function(f, n_events) {
  rows = 0:(2^n_events - 1)
  x = lapply(0:(n_events - 1), function(v) bitwAnd(rows, 2^v) > 0)
  out = list()
  for (g in seq_along(f$type)) {
    idx = if (f$end[g] > f$start[g]) (f$start[g] + 1):f$end[g] else integer(0)
    ins = lapply(idx, function(c) {
      switch(f$kind[c] + 1,
             out[[f$val[c] + 1]],
             x[[f$val[c] + 1]],
             rep(f$val[c] == 1, length(rows)))
    })
    out[[g]] = as.logical(switch(f$type[g],
                      Reduce(`&`, ins),
                      Reduce(`|`, ins),
                      !ins[[1]],
                      Reduce(xor, ins),
                      Reduce(`+`, ins) >= f$k[g]))
  }
  matrix(unlist(out), ncol = length(out))
}

test_that("the table of random formulas equals their truth table", {
  set.seed(54)
  for (i in 1:200) {
    n_events = sample(1:12, 1)
    f = dd_random_gates(n_events)
    collect = i %% 2 == 0
    res = dd_test_formula_cpp(f$type, f$k, f$start, f$end, f$kind, f$val,
                              n_events, 1e6, collect)
    expect_equal(res$status, "ok")
    expect_true(res$inputs_first)
    expect_identical(unname(res$truth), unname(dd_truth(f, n_events)))
  }
})

test_that("freeing rows keeps every root's truth table", {
  set.seed(5454)
  freed = 0
  for (i in 1:50) {
    f = dd_random_gates(12)
    a = dd_test_formula_cpp(f$type, f$k, f$start, f$end, f$kind, f$val,
                            12L, 1e6, FALSE)
    b = dd_test_formula_cpp(f$type, f$k, f$start, f$end, f$kind, f$val,
                            12L, 1e6, TRUE)
    expect_identical(a$truth, b$truth)
    expect_true(b$inputs_first)
    freed = freed + b$freed
  }
  expect_gt(freed, 0)
})

test_that("pairs ordered pairwise give 40 rows", {
  res = dd_test_pairs_cpp(20L, TRUE, 1e6)
  expect_equal(res$status, "ok")
  expect_equal(res$rows, 40)
})

test_that("a row limit stops with too many nodes", {
  res = dd_test_pairs_cpp(20L, FALSE, 1000)
  expect_equal(res$status, "too many nodes")
})

test_that("an empty call is cheap", {
  skip_on_cran()
  dd_test_pairs_cpp(0L, TRUE, 1e6)
  t = vapply(1:20, function(i) {
    system.time(for (j in 1:100) dd_test_pairs_cpp(0L, TRUE, 1e6))[["elapsed"]] / 100
  }, numeric(1))
  expect_lt(stats::median(t), 0.002)
})
