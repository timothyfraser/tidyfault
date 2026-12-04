# Exact top-event probability from the tree's own formula, without a truth
# table (internal).
#
# The body of a function from formulate() is a Boolean formula written with
# `(`, `+` (OR), `*` (AND) and basic-event names. When every basic event
# appears once, the probability follows from the formula directly: an AND
# multiplies its inputs' probabilities and an OR is one minus the product of
# their complements. When a basic event appears more than once, the formula is
# split on it (pivotal decomposition):
#   P = p * P(formula with the event failed) + (1 - p) * P(formula without it)
# and each half is simplified before it is evaluated. All arithmetic works on
# whole columns, so one pass handles every scenario row.
#
# Returns NULL when the body of `f` is not such a formula; the caller then
# uses the truth table. Signals a condition of class
# "tidyfault_too_many_splits" when more than `max_splits` splits are needed.

# Formula nodes: list(op = "v", i = column), list(op = "c", v = 0 or 1), or
# list(op = "*" or "+", k = list of child nodes), with chains of the same
# operator flattened into one node.
prob_direct_parse = function(e, fargs) {
  if (is.name(e)) {
    i = match(as.character(e), fargs)
    if (is.na(i)) return(NULL)
    return(list(op = "v", i = i))
  }
  if (!is.call(e) || !is.name(e[[1L]])) return(NULL)
  op = as.character(e[[1L]])
  if (op == "(") {
    if (length(e) != 2L) return(NULL)
    return(prob_direct_parse(e[[2L]], fargs))
  }
  if (!(op %in% c("+", "*")) || length(e) != 3L) return(NULL)
  # Walk down the left spine of a chain such as ((a + b) + c) + d without
  # recursing once per link; parentheses around the same operator are dropped.
  rights = list()
  cur = e
  repeat {
    while (is.call(cur) && identical(cur[[1L]], as.name("(")) && length(cur) == 2L)
      cur = cur[[2L]]
    if (is.call(cur) && identical(cur[[1L]], as.name(op)) && length(cur) == 3L) {
      rights[[length(rights) + 1L]] = cur[[3L]]
      cur = cur[[2L]]
    } else {
      break
    }
  }
  parts = c(list(cur), rev(rights))
  kids = vector("list", length(parts))
  for (j in seq_along(parts)) {
    kid = prob_direct_parse(parts[[j]], fargs)
    if (is.null(kid)) return(NULL)
    kids[[j]] = kid
  }
  prob_direct_node(op, kids)
}

# Build an n-ary node with constant folding: for AND, a 0 input makes the
# node 0 and 1 inputs drop out; for OR, the reverse. Same-operator children
# are merged in.
prob_direct_node = function(op, kids) {
  absorbing = if (op == "*") 0 else 1
  out = list()
  for (kid in kids) {
    if (kid$op == "c") {
      if (kid$v == absorbing) return(list(op = "c", v = absorbing))
      next
    }
    if (kid$op == op) out = c(out, kid$k) else out[[length(out) + 1L]] = kid
  }
  if (length(out) == 0L) return(list(op = "c", v = 1 - absorbing))
  if (length(out) == 1L) return(out[[1L]])
  list(op = op, k = out)
}

# Column indices of the basic events in a node, with repeats.
prob_direct_vars = function(node) {
  if (node$op == "v") return(node$i)
  if (node$op == "c") return(integer(0))
  unlist(lapply(node$k, prob_direct_vars), use.names = FALSE)
}

# Set basic event `i` to the constant `val` and simplify.
prob_direct_assign = function(node, i, val) {
  if (node$op == "v") {
    if (node$i == i) return(list(op = "c", v = val))
    return(node)
  }
  if (node$op == "c") return(node)
  prob_direct_node(node$op, lapply(node$k, prob_direct_assign, i = i, val = val))
}

prob_direct_key = function(node) {
  if (node$op == "v") return(as.character(node$i))
  if (node$op == "c") return(paste0("c", node$v))
  paste0(node$op, "(", paste(vapply(node$k, prob_direct_key, ""), collapse = ","), ")")
}

# Probability of a node in which no basic event repeats.
prob_direct_eval = function(node, P) {
  if (node$op == "v") return(P[, node$i])
  if (node$op == "c") return(rep(node$v, nrow(P)))
  vals = lapply(node$k, prob_direct_eval, P = P)
  if (node$op == "*") return(Reduce(`*`, vals))
  1 - Reduce(`*`, lapply(vals, function(v) 1 - v))
}

prob_direct_prob = function(node, P, state) {
  if (node$op == "c") return(rep(node$v, nrow(P)))
  vars = prob_direct_vars(node)
  if (!anyDuplicated(vars)) return(prob_direct_eval(node, P))

  key = rlang::hash(prob_direct_key(node))
  hit = state$cache[[key]]
  if (!is.null(hit)) return(hit)

  # Events shared between different inputs of this gate tie them together.
  kid_vars = lapply(node$k, function(k) unique(prob_direct_vars(k)))
  shared = table(unlist(kid_vars, use.names = FALSE))
  shared = shared[shared > 1L]

  if (length(shared) == 0L) {
    # The inputs are independent: combine their probabilities.
    vals = lapply(node$k, prob_direct_prob, P = P, state = state)
    if (node$op == "*") {
      out = Reduce(`*`, vals)
    } else {
      out = 1 - Reduce(`*`, lapply(vals, function(v) 1 - v))
    }
  } else {
    # Split on the event shared by the most inputs (ties: most repeated).
    total = table(vars)[names(shared)]
    best = names(shared)[order(-shared, -total)][1L]
    i = as.integer(best)
    state$splits = state$splits + 1L
    if (state$splits > state$max_splits) {
      stop(structure(
        class = c("tidyfault_too_many_splits", "error", "condition"),
        list(message = "too many splits", call = NULL)
      ))
    }
    p = P[, i]
    hi = prob_direct_prob(prob_direct_assign(node, i, 1), P, state)
    lo = prob_direct_prob(prob_direct_assign(node, i, 0), P, state)
    out = p * hi + (1 - p) * lo
  }
  assign(key, out, envir = state$cache)
  out
}

quantify_prob_direct = function(f, P,
                                max_splits = getOption("tidyfault.max_splits", 200000L)) {
  fargs = formalArgs(f)
  tree = prob_direct_parse(body(f), fargs)
  if (is.null(tree)) return(NULL)
  if (!(is.matrix(P) && is.double(P))) {
    P = as.matrix(P)
    P = matrix(as.numeric(P), nrow = nrow(P), ncol = ncol(P))
  }
  state = new.env(parent = emptyenv())
  state$splits = 0L
  state$max_splits = max_splits
  state$cache = new.env(hash = TRUE, parent = emptyenv())
  out = as.numeric(prob_direct_prob(tree, P, state))
  # A missing probability makes the whole row missing, as with the truth
  # table, even when simplification dropped that event from the formula.
  out[rowSums(is.na(P)) > 0L] = NA_real_
  out
}
