# Rewrite a gate table from curate() so that only AND and OR gates are left, over
# events and negated events (`!A`). House events are folded away, negation is
# pushed down to the events, and voting gates become small AND and OR gates.
# A table that is already AND/OR comes back as it was. A rewritten one carries
# two attributes: `coherent` is FALSE when the tree uses a NOT or XOR gate, and
# `constant` is TRUE or FALSE when the top event always or never happens.
as_and_or = function(data) {
  type = as.character(data$type)
  items = lapply(data$items, function(x) as.character(unlist(x)))
  # An event that is itself named 0 or 1 stands in backticks in `set`
  house = any(unlist(items) %in% c("0", "1")) && !any(grepl("`[01]`", data[["set"]]))
  if (!house && !any(type %in% c("not", "xor", "vote"))) {
    return(data)
  }

  # No event name holds `*`, so these two cannot be mistaken for one
  on = "*1"
  off = "*0"
  if (house) {
    items = lapply(items, function(x) ifelse(x == "1", on, ifelse(x == "0", off, x)))
  }
  gates = as.character(data$gate)
  n = length(gates)
  pos = lapply(items, match, table = gates)
  sep = "#"
  while (any(grepl(sep, c(gates, unlist(items)), fixed = TRUE))) sep = paste0(sep, "#")

  # Write a gate over `x` and return its name, or the one thing it comes down to
  rows = new.env()
  rows$gate = character(0)
  rows$type = character(0)
  rows$items = list()
  add = function(name, type, x) {
    decides = if (type == "and") off else on
    if (decides %in% x) return(decides)
    x = setdiff(x, c(on, off))
    if (length(x) == 0L) return(if (type == "and") on else off)
    if (length(x) == 1L) return(x)
    i = length(rows$gate) + 1L
    rows$gate[i] = name
    rows$type[i] = type
    rows$items[[i]] = x
    name
  }

  # At least k of x = (the first, and at least k - 1 of the rest) or (at least k
  # of the rest). Filled from the last input back, so each part is written once:
  # about 2 * k * n gates, where listing the combinations takes choose(n, k).
  at_least = function(name, k, x) {
    if (k == 1L) return(add(name, "or", x))
    if (k == length(x)) return(add(name, "and", x))
    part = c(on, rep(off, k)) # part[r + 1]: at least r of the inputs so far
    for (i in rev(seq_along(x))) {
      for (r in k:max(1L, k - i + 1L)) {
        here = paste0(name, sep, i, ".", r)
        with_i = add(paste0(here, "a"), "and", c(x[i], part[r]))
        part[r + 1L] = add(here, "or", c(with_i, part[r + 1L]))
      }
    }
    part[k + 1L]
  }

  # What gate i became is solved[i]; what its complement became is solved[n + i]
  solved = rep(NA_character_, 2L * n)
  inputs = function(i, negated) {
    event = items[[i]]
    if (negated) {
      event = ifelse(event == on, off, ifelse(event == off, on, paste0("!", event)))
    }
    ifelse(is.na(pos[[i]]), event, solved[pos[[i]] + n * negated])
  }
  build = function(i, negated) {
    name = paste0(if (negated) "!", gates[i])
    switch(
      type[i],
      and = add(name, if (negated) "or" else "and", inputs(i, negated)),
      or = add(name, if (negated) "and" else "or", inputs(i, negated)),
      not = inputs(i, !negated),
      xor = {
        yes = inputs(i, FALSE)
        no = inputs(i, TRUE)
        add(name, "or", c(
          add(paste0(name, sep, 1L), "and", c(yes[1], if (negated) yes[2] else no[2])),
          add(paste0(name, sep, 2L), "and", c(no[1], if (negated) no[2] else yes[2]))))
      },
      vote = {
        k = data[["k"]][i]
        at_least(name, if (negated) length(items[[i]]) - k + 1L else k, inputs(i, negated))
      })
  }

  # Depth first with an explicit stack, because trees can be too deep for
  # recursion. Each gate, and each complement that is needed, is built once.
  start = match(mocus_start(data), gates)
  open = logical(2L * n)
  stack = start
  while (length(stack) > 0L) {
    key = stack[length(stack)]
    i = (key - 1L) %% n + 1L
    negated = key > n
    if (!is.na(solved[key])) {
      stack = stack[-length(stack)]
      next
    }
    check_gate_row(gates[i], type[i], length(items[[i]]), data[["k"]][i])
    below = pos[[i]][!is.na(pos[[i]])]
    todo = switch(
      type[i],
      not = below + n * !negated,
      xor = c(below, below + n),
      below + n * negated)
    todo = todo[is.na(solved[todo])]
    if (length(todo) == 0L) {
      solved[key] = build(i, negated)
    } else if (any(open[todo])) {
      loop = unique((which(open & is.na(solved)) - 1L) %% n + 1L)
      stop("These gates contain each other in a loop: ",
           paste0("`", gates[loop], "`", collapse = ", "), ".", call. = FALSE)
    } else {
      open[key] = TRUE
      stack = c(stack, todo)
    }
  }

  top = solved[start]
  constant = if (top %in% c(on, off)) top == on
  if (is.null(constant) && !top %in% rows$gate) {
    # The whole tree is one event: the top event still needs a gate below it
    rows$gate = c(rows$gate, gates[start])
    rows$type = c(rows$type, "or")
    rows$items = c(rows$items, list(top))
    top = gates[start]
  }
  out = tibble(
    gate = c(gates[as.character(data$class) == "top"], rows$gate),
    type = c("top", rows$type),
    class = factor(c("top", rep("gate", length(rows$gate))), levels = c("top", "gate")),
    items = c(list(top), rows$items))
  used = !is.na(solved[seq_len(n)]) | !is.na(solved[n + seq_len(n)])
  attr(out, "coherent") = !any(type[used] %in% c("not", "xor"))
  attr(out, "constant") = constant
  out
}

# curate() only writes rows that pass; this guards hand-built gate tables.
check_gate_row = function(gate, type, n, k) {
  problem = switch(
    type,
    and = ,
    or = if (n < 1L) "has no children",
    not = if (n != 1L) "is a NOT gate and needs exactly 1 input",
    xor = if (n != 2L) "is an XOR gate and needs exactly 2 inputs",
    vote = if (length(k) != 1L || !k %in% seq_len(n)) {
      "is a voting gate and needs a whole number `k`, from 1 to its number of inputs"
    },
    paste0("has the unknown type \"", type, "\""))
  if (!is.null(problem)) {
    stop("The gate `", gate, "` ", problem, ". Build the gate table with curate().",
         call. = FALSE)
  }
}

# The products of a tree with NOT or XOR gates, found with `A` and `!A` as two
# unrelated events. Drop those that need both. No other product can have been
# absorbed by one of these, since it would need both too, and the rest are still
# minimal among themselves. Order by event name, `A` before `!A`, so the order
# does not depend on where the locale sorts `!`.
drop_contradictions = function(cuts) {
  products = strsplit(cuts, "*", fixed = TRUE)
  row = rep(seq_along(products), lengths(products))
  event = sub("^!", "", unlist(products))
  products = products[!seq_along(products) %in% row[duplicated(data.frame(row, event))]]
  if (length(products) == 0L) {
    return(character(0))
  }
  flat = unlist(products)
  labels = unique(flat)
  labels = labels[order(sub("^!", "", labels), startsWith(labels, "!"))]
  absorb_strings_cpp(match(flat, labels), lengths(products), length(labels),
                     seq_along(labels), labels)
}
