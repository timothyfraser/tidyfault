# Minimal cut sets from the basic events up, for AND/OR gate tables from
# curate(). The R side numbers gates and events and orders the gates children
# first; the compiled side does the rest and returns the pasted cut sets.
cutsets_bottomup = function(data, max_order = NULL) {
  start = match(mocus_start(data), data$gate)

  # One row per parent-child link. `gate` is NA where the child is an event.
  items = lapply(data$items, function(x) unique(unlist(x)))
  parent = rep(seq_along(items), lengths(items))
  child = as.character(unlist(items, use.names = FALSE))
  gate = match(child, data$gate)

  # Gates reachable from the top event's one gate
  reach = start
  new = start
  while (length(new) > 0L) {
    new = setdiff(gate[parent %in% new & !is.na(gate)], reach)
    reach = c(reach, new)
  }

  type = as.character(data$type)
  odd = setdiff(type[reach], c("and", "or"))
  if (length(odd) > 0L) {
    stop("concentrate(method = \"bottomup\") reads AND and OR gates only; found type ",
         paste0("`", odd, "`", collapse = ", "), ".", call. = FALSE)
  }
  if (any(lengths(items)[reach] == 0L)) {
    stop("These gates have no children: ",
         paste0("`", data$gate[reach[lengths(items)[reach] == 0L]], "`", collapse = ", "),
         ". Build the gate table with curate().", call. = FALSE)
  }

  # Children first: repeatedly take the gates with no gate child left
  order = integer(0)
  left = reach
  while (length(left) > 0L) {
    waiting = intersect(left, parent[parent %in% left & gate %in% left])
    ready = setdiff(left, waiting)
    if (length(ready) == 0L) {
      stop("These gates contain each other in a loop: ",
           paste0("`", data$gate[left], "`", collapse = ", "), ".", call. = FALSE)
    }
    order = c(order, ready)
    left = waiting
  }

  events = sort(unique(child[parent %in% reach & is.na(gate)]))
  end = cumsum(lengths(items))
  cutsets_bottomup_cpp(
    gate_type = as.integer(type %in% "or"),
    child_flat = ifelse(is.na(gate), match(child, events), gate) - 1L,
    child_start = c(0L, end[-length(end)]),
    child_end = end,
    child_is_gate = !is.na(gate),
    order = order - 1L,
    names = events,
    gate_names = as.character(data$gate),
    max_order = if (is.null(max_order)) 0L else as.integer(max_order),
    max_sets = getOption("tidyfault.max_sets", 2e7)
  )
}
