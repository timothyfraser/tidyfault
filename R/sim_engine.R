# Evaluate the top event for every cell of `spec` (a scenario and a time) and
# every draw, in blocks of rows, so that a large run never holds all of its
# probabilities at once.
#   spec: from event_spec().
#   K: n x k matrix of uncertainty draws (rate factors), one row per draw. Every
#     cell reuses it: common random numbers.
#   u: NULL, or an n x k matrix of uniform numbers, one per simulated system and
#     event, also reused in every cell: then each event has failed or has not.
#   summarise: TRUE keeps each cell's median and central `level` interval and
#     drops the draws. Not with `u`.
# Returns a tibble, ordered by cell and then by draw: the keys of `spec`, then
# p_top, lower and upper (summarise = TRUE); or sim and p_top; or, with `u`,
# sim, top and (keep_events = TRUE) one 0/1 column per basic event.
sim_engine = function(f, spec, K, u = NULL, keep_events = FALSE,
                      summarise = FALSE, level = 0.90) {
  n = nrow(K)
  cells = length(spec$row)
  binomial = !is.null(u)
  # Blocks hold whole cells, so a cell can be summarized inside its block. A cell
  # with more draws than a block is worked through in slices of its draws.
  chunk = max(1, floor(getOption("tidyfault.chunk_rows", 1e5)))
  per = max(1, min(cells, floor(chunk / n)))
  slice = min(chunk, n)
  probs = round(c((1 - level) / 2, (1 + level) / 2), 12)

  if (summarise) {
    p_top = lower = upper = numeric(cells)
  } else {
    top = if (binomial) logical(cells * n) else numeric(cells * n)
    if (keep_events)
      failed = matrix(0L, nrow = cells * n, ncol = length(spec$events),
                      dimnames = list(NULL, spec$events))
  }

  method = "auto"
  for (first in seq(1, cells, by = per)) {
    idx = first:min(first + per - 1, cells)
    at = ((first - 1) * n + 1):(idx[length(idx)] * n)
    p = if (binomial) logical(length(at)) else numeric(length(at))
    for (from in seq(1, n, by = slice)) {
      draws = from:min(from + slice - 1, n)
      all_draws = length(draws) == n
      rows = if (all_draws) seq_along(at) else draws   # a slice is of one cell
      P = cell_probs(spec, idx, if (all_draws) K else K[draws, , drop = FALSE])
      if (binomial) {
        drawn = draw_binary(f, P, if (all_draws) u else u[draws, , drop = FALSE],
                            keep_events = keep_events)
        p[rows] = drawn$top
        if (keep_events) failed[at[rows], ] = drawn$events
      } else {
        r = noting_switch(quantify(f = f, newdata = P, prob = TRUE, method = method))
        p[rows] = r$value
        if (r$switched) method = "bdd"
      }
    }
    if (!summarise) {
      top[at] = p
      next
    }
    pm = matrix(p, nrow = n)   # one column per cell
    p_top[idx] = apply(pm, 2, stats::median)
    lower[idx] = apply(pm, 2, stats::quantile, probs = probs[1], names = FALSE)
    upper[idx] = apply(pm, 2, stats::quantile, probs = probs[2], names = FALSE)
  }

  if (summarise)
    return(tibble::tibble(spec$keys, p_top = p_top, lower = lower, upper = upper))
  out = tibble::tibble(spec$keys[rep(seq_len(cells), each = n), , drop = FALSE],
                       sim = rep(seq_len(n), times = cells))
  out[[if (binomial) "top" else "p_top"]] = top
  if (keep_events) out = tibble::tibble(out, tibble::as_tibble(failed))
  out
}

# The probability of each basic event (column) for every draw of the cells `idx`
# (rows: cell by cell, draws 1 to n within a cell).
cell_probs = function(spec, idx, K) {
  n = nrow(K)
  row = rep(spec$row[idx], each = n)
  time = if (spec$kind == "rate") rep(spec$time[idx], each = n)
  P = matrix(0, nrow = length(row), ncol = length(spec$events),
             dimnames = list(NULL, spec$events))
  # K[, j] has n values and is recycled over the cells.
  for (j in seq_along(spec$events)) {
    P[, j] = if (spec$kind == "rate") {
      life_prob(spec$dist[j], time, p1 = spec$p1[row, j], p2 = spec$p2[j],
                mult = spec$mult[row, j], K = K[, j])
    } else {
      pmin(K[, j] * (spec$p1[row, j] * spec$mult[row, j]), 1)
    }
  }
  P
}

# The exact top-event probability of every cell, with no uncertainty.
spec_point = function(f, spec) {
  sim_engine(f, spec, K = matrix(1, nrow = 1, ncol = length(spec$events)))$p_top
}

# Draw the random numbers and run the engine: the one place where the
# uncertainty functions draw. The order is a contract, because it keeps seeded
# results the same: the seed, then z (event by event), then, only with
# `binomial`, u (event by event).
run_draws = function(f, spec, n, cv, seed, binomial = FALSE, keep_events = FALSE,
                     summarise = FALSE, level = 0.90) {
  if (spec$kind == "probability") warn_no_time()
  n = as.integer(n)
  k = length(spec$events)
  if (!is.null(seed)) set.seed(seed)
  # dim<- and the loop by column work in place: these are the two largest
  # objects of a run, and matrix() or pmax() on the whole would copy them.
  K = stats::rnorm(n * k)
  dim(K) = c(n, k)
  if (binomial) {
    u = stats::runif(n * k)
    dim(u) = c(n, k)
  }
  # Without uncertainty every draw is the same, so a summary needs only one.
  if (summarise && cv == 0) {
    K = matrix(1, nrow = 1, ncol = k)
  } else {
    for (j in seq_len(k)) K[, j] = pmax(1 + cv * K[, j], 0)
  }
  sim_engine(f, spec, K = K, u = if (binomial) u, keep_events = keep_events,
             summarise = summarise, level = level)
}

# What has already been said in this R session.
session_flags = new.env(parent = emptyenv())

# One warning per session: uncertainty on probabilities is going away.
warn_no_time = function() {
  if (isTRUE(session_flags$no_time)) return(invisible(NULL))
  assign("no_time", TRUE, envir = session_flags)
  warning("Uncertainty on probabilities with no `time` will be removed in a later release. ",
          "Give failure rates, or an event table, and a `time` instead. ",
          "This warning is shown once per session.", call. = FALSE)
}

# The uncertainty arguments shared by quantify_ci(), quantify_sim(),
# quantify_if() and quantify_when(); seeds nothing, only checks.
check_ci_args = function(n, cv, level = 0.90, seed = NULL) {
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 1 || n != round(n))
    stop("`n` must be a single whole number >= 1, the number of draws.", call. = FALSE)
  if (!is.numeric(cv) || length(cv) != 1 || !is.finite(cv) || cv < 0)
    stop("`cv` must be a single non-negative number (0.2 means +/- 20%).", call. = FALSE)
  if (!is.numeric(level) || length(level) != 1 || !is.finite(level) || level <= 0 || level >= 1)
    stop("`level` must be a single number in (0, 1), the coverage of the interval ",
         "(0.90 gives the 5th to 95th percentiles).", call. = FALSE)
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1 || !is.finite(seed)))
    stop("`seed` must be a single number, or NULL.", call. = FALSE)
  if (cv > 1 / 3)
    warning("`cv` above about 1/3 makes the Normal draw negative rates, which are set to ",
            "zero; the interval will be biased.", call. = FALSE)
  invisible(TRUE)
}
