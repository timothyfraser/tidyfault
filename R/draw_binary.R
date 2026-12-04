# Each basic event has failed by the row's time, or has not; then the tree says
# whether the top event has happened.
#   f: the function from formulate().
#   P: B x k double matrix, the probability that each event has failed by the
#     row's time. Its column names are the basic events, in any order. B is a
#     multiple of n: the rows run over draws 1 to n within each (scenario, time).
#   u: n x k double matrix of uniform numbers, one per simulated system and
#     event, columns in the order of P. Row i belongs to system i in every
#     (scenario, time), so `u[, j] < P[, j]` recycles correctly, column by column.
#   keep_events: TRUE to return the events as well.
# An event has failed when its u is below its probability (strictly).
# Returns list(top, events): `top`, a logical vector of length B (TRUE when the
# top event has happened), and `events`, a B x k integer matrix of 0 and 1 with
# the column names of P, or NULL when `keep_events` is FALSE.
draw_binary = function(f, P, u, keep_events = FALSE) {
  B = nrow(P)
  X = matrix(0L, nrow = B, ncol = ncol(P), dimnames = list(NULL, colnames(P)))
  for (j in seq_len(ncol(P))) X[, j] = as.integer(u[, j] < P[, j])
  list(top = quantify_binary_fast(f, X), events = if (keep_events) X)
}
