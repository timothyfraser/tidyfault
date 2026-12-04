# The types a node can have in a fault tree.
tree_types = function() {
  c("top", "and", "or", "not", "xor", "vote", "basic", "true", "false")
}

# Check and normalise the two tables of a tree. Returns `nodes` in the same row
# order with the same columns, `type` in lower case (a factor stays a factor), and
# old basic events (type "not" with no children) read as "basic".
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
  leaf = type %in% c("basic", "true", "false")
  if (any(leaf & n_child > 0L)) {
    i = which(leaf & n_child > 0L)[1L]
    stop(fn, ": the ", type[i], " event `", event[i], "` has ", n_child[i],
         " child", if (n_child[i] > 1L) "ren", " but a ", type[i],
         " event cannot have any. Give it type \"and\" or \"or\" if it is a gate.",
         call. = FALSE)
  }

  gate = !leaf
  clash = tapply(type[gate], event[gate], function(x) length(unique(x)) > 1L)
  if (any(clash, na.rm = TRUE)) {
    nm = names(clash)[which(clash)[1L]]
    stop(fn, ": the gate `", nm, "` has more than one type (",
         paste0("\"", unique(type[gate & event == nm]), "\"", collapse = ", "),
         "). Gates are identified by name, so one name needs one type.",
         call. = FALSE)
  }

  check_event_names(event, type)

  if (is.factor(nodes$type)) {
    old = tolower(levels(nodes$type))
    if (any(legacy) && !"not" %in% type) old[old == "not"] = "basic"
    type = factor(type, levels = unique(c(old, type)))
  }
  nodes$type = type
  nodes
}

check_event_names = function(event, type) {
  reason = rep(NA_character_, length(event))
  reserved = c("not", "xor", "vote")
  reason[event %in% reserved] = "is reserved for a gate function"
  reason[!is.na(event) & startsWith(event, "!")] = "starts with `!`, which marks a negated event in a cut set"
  reason[!is.na(event) & grepl("*", event, fixed = TRUE)] = "contains `*`, the separator of cut sets"
  reason[!is.na(event) & grepl("`", event, fixed = TRUE)] = "contains a backtick"
  reason[is.na(event) | !nzchar(trimws(event))] = "is empty or missing"
  if (any(type %in% c("true", "false"))) {
    reason[type == "basic" & event %in% c("0", "1")] = "is a basic event named 0 or 1 in a tree that also has a house event"
  }
  if (all(is.na(reason))) return(invisible(TRUE))
  i = which(!is.na(reason))[1L]
  stop("tidyfault: the event name \"", event[i], "\" ", reason[i],
       ". Rename the event.", call. = FALSE)
}
