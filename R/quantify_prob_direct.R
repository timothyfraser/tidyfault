# Exact top-event probability from the tree's own formula, without a truth
# table (internal).
#
# The body of a function from formulate() is a Boolean formula written with
# `(`, `+` (OR), `*` (AND), not(x), xor(a, b), vote(k, ...), the constants 0
# and 1 (house events) and basic-event names. When every basic event appears
# once, the probability follows from the formula directly: an AND multiplies
# its inputs' probabilities, an OR is one minus the product of their
# complements, a NOT is one minus its input's, an XOR is the probability that
# exactly one input fails, and a voting gate adds up its inputs one at a time,
# keeping the probability of each number of failures so far. When a basic
# event appears more than once, the formula is split on it (pivotal
# decomposition):
#   P = p * P(formula with the event failed) + (1 - p) * P(formula without it)
# and each half is simplified before it is evaluated. Inputs of a gate that
# share no event are solved apart, a gate whose inputs are used nowhere else is
# solved once and then treated as one event, and a sub-formula met before is
# not solved again. src/prob_direct_impl.cpp does the work: it turns the
# formula into a list of arithmetic steps and runs them on whole columns, so
# one pass handles every scenario row.
#
# With engine = "table" the formula is instead built into a binary decision
# diagram (src/dd.h), a table of rows (event, lo, hi) in which each sub-formula
# is stored once; each row is one split, so the work grows with the rows, not
# with the splits.
#
# Returns NULL when the body of `f` is not such a formula; the caller then
# uses the truth table. Signals a condition of class
# "tidyfault_too_many_splits" when more than `max_splits` splits are needed,
# and one of class "tidyfault_too_many_nodes" when the diagram passes
# `max_nodes` rows.
quantify_prob_direct = function(f, P,
                                max_splits = getOption("tidyfault.max_splits", 2000000L),
                                engine = c("split", "table"),
                                max_nodes = getOption("tidyfault.max_nodes", 2e7)) {
  engine = if (missing(engine)) "split" else match.arg(engine)
  if (!(is.matrix(P) && is.double(P))) {
    P = as.matrix(P)
    P = matrix(as.numeric(P), nrow = nrow(P), ncol = ncol(P))
  }
  # A tree with house events only has no arguments: formalArgs() is then NULL
  res = prob_direct_cpp_impl(body(f), as.character(formalArgs(f)), P, max_splits,
                             engine, max_nodes)
  if (res$status == "not a formula") return(NULL)
  if (res$status == "too many splits")
    stop(structure(
      class = c("tidyfault_too_many_splits", "error", "condition"),
      list(message = "too many splits", call = NULL)
    ))
  if (res$status == "too many nodes")
    stop(structure(
      class = c("tidyfault_too_many_nodes", "error", "condition"),
      list(message = paste0(
        "The decision diagram of this tree passed ",
        format(max_nodes, big.mark = ",", scientific = FALSE),
        " rows. Raise the limit with options(tidyfault.max_nodes = ...)."
      ), call = NULL)
    ))
  out = res$prob
  # A missing probability makes the whole row missing, as with the truth
  # table, even when simplification dropped that event from the formula.
  out[rowSums(is.na(P)) > 0L] = NA_real_
  out
}
