# Minimal cut sets from a binary decision diagram of the tree, for AND/OR gate
# tables without NOT or XOR gates. Same arrays and the same order of the
# result as cutsets_bottomup(). With `count_only`, a data.frame of the sizes
# present (`order`) and how many sets there are of each (`n`).
cutsets_dd = function(data, max_order = NULL, count_only = FALSE) {
  a = cutset_arrays(data, method = "bdd")
  max_sets = getOption("tidyfault.max_sets", 2e7)
  max_nodes = getOption("tidyfault.max_nodes", 2e7)
  out = cutsets_dd_cpp(
    gate_type = a$gate_type,
    child_flat = a$child_flat,
    child_start = a$child_start,
    child_end = a$child_end,
    child_is_gate = a$child_is_gate,
    order = a$order,
    names = a$names,
    max_order = if (is.null(max_order)) 0L else as.integer(max_order),
    max_sets = max_sets,
    max_nodes = max_nodes,
    count_only = count_only
  )
  if (is.character(out)) {
    return(out)
  }
  if (identical(out$status, "too many sets")) {
    rlang::abort(paste0(
      "This tree has ", format(out$total, big.mark = ",", scientific = FALSE),
      " minimal cut sets, more than can be listed (limit ",
      format(max_sets, big.mark = ",", scientific = FALSE), "). Use `max_order` ",
      "to list the small ones, or `count_cutsets()` to count them by size."),
      class = "tidyfault_too_many_sets")
  }
  if (identical(out$status, "too many nodes")) {
    rlang::abort(paste0(
      "The decision diagram of this tree passed ",
      format(max_nodes, big.mark = ",", scientific = FALSE),
      " rows. Raise the limit with options(tidyfault.max_nodes = ...)."),
      class = "tidyfault_too_many_nodes")
  }
  tibble::tibble(order = out$order, n = out$n)
}
