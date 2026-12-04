# The types a node can have in a fault tree: the top event, gates and leaves.
tree_types = function() {
  c("top", gate_types(), leaf_types())
}
gate_types = function() c("and", "or", "not", "xor", "vote")
leaf_types = function() c("basic", "true", "false")

# Check and normalise the two tables of a tree. Returns `nodes` in the same row
# order with the same columns, `type` in lower case (a factor stays a factor), and
# old basic events (type "not" with no children) read as "basic". When the tree has
# a voting gate, `k` is an integer column, missing on every other row.
as_tree = function(nodes, edges) {
  fn = "tidyfault"
  need = setdiff(c("id", "event", "type"), names(nodes))
  if (length(need) > 0L) {
    stop(fn, ": `nodes` needs columns `id`, `event` and `type`; missing ",
         paste0("`", need, "`", collapse = ", "), ".", call. = FALSE)
  }
  need = setdiff(c("from", "to"), names(edges))
  if (length(need) > 0L) {
    stop(fn, ": `edges` needs columns `from` and `to`; missing ",
         paste0("`", need, "`", collapse = ", "), ".", call. = FALSE)
  }

  type = tolower(as.character(nodes$type))
  allowed = tree_types()
  bad = unique(type[is.na(type) | !type %in% allowed])
  if (length(bad) > 0L) {
    stop(fn, ": unknown node type ", paste0("\"", bad, "\"", collapse = ", "),
         ". `type` must be one of ", paste0("\"", allowed, "\"", collapse = ", "),
         ".", call. = FALSE)
  }

  n_child = base::tabulate(match(edges$from, nodes$id), nbins = nrow(nodes))

  legacy = type == "not" & n_child == 0L
  if (any(legacy)) {
    rlang::inform(
      paste0("A node of type \"not\" with no children is read as a basic event ",
             "(type \"basic\"). \"not\" now names the NOT gate; use \"basic\" for ",
             "basic events."),
      .frequency = "once", .frequency_id = "tidyfault_not_is_basic")
    type[legacy] = "basic"
  }

  event = as.character(nodes$event)
  leaf = type %in% leaf_types()
  if (any(leaf & n_child > 0L)) {
    i = which(leaf & n_child > 0L)[1L]
    stop(fn, ": the ", type[i], " event `", event[i], "` has ", n_child[i],
         " child", if (n_child[i] > 1L) "ren", " but a ", type[i],
         " event cannot have any. Give it type \"and\" or \"or\" if it is a gate.",
         call. = FALSE)
  }

  check_event_names(event, type)

  # A basic event that carries a gate's name stands for that gate: a transfer
  # symbol, which lets a large tree be drawn in parts.
  transfer = type == "basic" & event %in% event[type %in% gate_types()]
  seen = unique(data.frame(event, type)[!transfer, ])
  if (anyDuplicated(seen$event) > 0L) {
    nm = seen$event[anyDuplicated(seen$event)]
    types = seen$type[seen$event == nm]
    stop(fn, ": the ", if (all(types %in% leaf_types())) "event" else "gate",
         " `", nm, "` has more than one type (",
         paste0("\"", types, "\"", collapse = ", "),
         "). Events and gates are identified by name, so one name needs one type.",
         call. = FALSE)
  }

  k = vote_k(nodes[["k"]], event, type)
  if ("vote" %in% type) nodes$k = k
  check_children(event, type, k, nodes$id, edges)

  if (is.factor(nodes$type)) {
    old = tolower(levels(nodes$type))
    if (any(legacy) && !"not" %in% type) old[old == "not"] = "basic"
    type = factor(type, levels = unique(c(old, type)))
  }
  nodes$type = type
  nodes
}

# The threshold of each voting gate as an integer; missing on every other row.
vote_k = function(k, event, type) {
  vote = type == "vote"
  value = rep(NA_real_, length(type))
  if (!is.null(k)) value[vote] = suppressWarnings(as.numeric(as.character(k[vote])))
  bad = which(vote & (is.na(value) | value != round(value) | value < 1))
  if (length(bad) > 0L) {
    stop("tidyfault: the voting gate `", event[bad[1L]], "` needs a whole number ",
         "`k` of 1 or more in the column `k` of `nodes`: the gate fails when at ",
         "least `k` of its inputs fail.", call. = FALSE)
  }
  seen = unique(data.frame(event, value)[vote, ])
  if (anyDuplicated(seen$event) > 0L) {
    stop("tidyfault: the voting gate `", seen$event[anyDuplicated(seen$event)],
         "` has more than one `k`. Gates are identified by name, so one name ",
         "needs one `k`.", call. = FALSE)
  }
  as.integer(value)
}

# The number of different inputs each kind of gate allows. Inputs are counted by
# name over all nodes of the gate, because gates are identified by name. The top
# event has its own check, check_top().
check_children = function(event, type, k, id, edges) {
  from = event[match(edges$from, id)]
  to = event[match(edges$to, id)]
  to = ifelse(is.na(to), paste("id", edges$to), to)
  pairs = unique(data.frame(from, to))
  gate = which(type %in% gate_types() & !duplicated(event))
  n = base::tabulate(match(pairs$from, event[gate]), nbins = length(gate))
  bad = (type[gate] %in% c("and", "or") & n < 1L) | (type[gate] == "not" & n != 1L) |
    (type[gate] == "xor" & n != 2L) | (type[gate] == "vote" & n < k[gate])
  if (!any(bad)) return(invisible(TRUE))
  i = gate[which(bad)[1L]]
  inputs = pairs$to[which(pairs$from == event[i])]
  need = switch(type[i],
    not = "exactly 1 input", xor = "exactly 2 different inputs",
    vote = paste0("at least `k` = ", k[i], " different inputs"), "at least 1 input")
  stop("tidyfault: the ", type[i], " gate `", event[i], "` needs ", need,
       " but has ", length(inputs),
       if (length(inputs) > 0L) paste0(": ", paste0("`", inputs, "`", collapse = ", ")),
       ".", call. = FALSE)
}

check_event_names = function(event, type) {
  reason = rep(NA_character_, length(event))
  reserved = c("not", "xor", "vote")
  reason[event %in% reserved] = "is reserved for a gate function"
  reason[!is.na(event) & startsWith(event, "!")] = "starts with `!`, which marks a negated event in a cut set"
  reason[!is.na(event) & grepl("*", event, fixed = TRUE)] = "contains `*`, the separator of cut sets"
  reason[!is.na(event) & grepl("`", event, fixed = TRUE)] = "contains a backtick"
  reason[grepl("^[.][.]([.]|[0-9]+)$", event)] = "is reserved by R"
  reason[is.na(event) | !nzchar(trimws(event))] = "is empty or missing"
  if (any(type %in% c("true", "false"))) {
    reason[!type %in% c("true", "false") & event %in% c("0", "1")] = "stands for a house event (type \"true\" or \"false\") in this tree"
  }
  if (all(is.na(reason))) return(invisible(TRUE))
  i = which(!is.na(reason))[1L]
  stop("tidyfault: the event name \"", event[i], "\" ", reason[i],
       ". Rename the event.", call. = FALSE)
}
