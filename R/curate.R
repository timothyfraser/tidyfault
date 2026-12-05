#' Build the gates table from nodes and edges
#'
#' This function *curates* a `data.frame` of N `gates` and the `sets` of events immediately linked to those gates.
#' 
#' @param nodes (Required) data.frame of N `nodes` (1 to N rows), with a unique `id` for each node, an `event` name describing the node (some events occur multiple times), and a `type` vector categorizing nodes. Gates are `"and"`, `"or"`, `"not"` (fails when its one input does not), `"xor"` (fails when exactly one of its two inputs fails) and `"vote"` (fails when at least `k` of its inputs fail). Leaves are `"basic"` events and the house events `"true"` and `"false"` (a condition fixed on or off). `"top"` is the top event. A tree with a voting gate also needs a column `k`, a whole number on each `"vote"` row. A node typed `"not"` that has no children is read as a basic event, as in tidyfault 0.1.0, with a message once per session
#' @param edges (Required) data.frame of N `edges` (1 to N rows), showing ties between the `from` node's `id` to the `to` node's `id`.
#' 
#' @return A `data.frame` (tibble) with one row per gate, containing:
#'   \itemize{
#'     \item `gate`: Character vector of gate/event names
#'     \item `type`: Character vector indicating gate type (`"top"`, `"and"`, `"or"`, `"not"`, `"xor"` or `"vote"`)
#'     \item `class`: Factor with levels `"top"` and `"gate"`, classifying nodes as top events or intermediate gates
#'     \item `n`: Integer count of events immediately connected to this gate
#'     \item `set`: Character string containing the boolean expression for this gate's inputs, using `*` for AND operations and `+` for OR operations, wrapped in parentheses, and `not(A)`, `xor(A, B)` or `vote(2, A, B, C)` for the other gates. Names that are not valid R names are in backticks
#'     \item `items`: List column containing character vectors of event names that are inputs to this gate, each once; a house event is `"1"` (on) or `"0"` (off)
#'     \item `k`: Integer threshold of each voting gate; only when the tree has one
#'   }
#'   Rows are sorted with top events first, followed by gates in alphabetical order.
#' 
#' @details This function performs the initial curation step in the fault tree analysis workflow:
#'   \itemize{
#'     \item Checks the top event first: `nodes` must hold exactly one node of type `"top"`, it must have exactly one child, and that child must be a gate. The top event carries no logic of its own, so a top event with several children (or with a basic event as its child) is an error that names the children and asks you to insert an `and` or `or` gate; no default logic is applied
#'     \item Filters nodes to only gates and top events (excludes basic events with `type == "basic"`)
#'     \item Joins edge information to identify which events connect to each gate
#'     \item Converts gate relationships into boolean expressions: AND gates use `*` (multiplication), OR gates use `+` (addition)
#'     \item Wraps each gate's set expression in parentheses to preserve order of operations
#'     \item Creates both string (`set`) and list (`items`) representations of gate inputs for different downstream uses
#'   }
#'   The output serves as the foundation for subsequent steps: `equate()` uses the `set` column to build the complete boolean equation, while `mocus()` uses the `items` list column for cutset generation.
#' 
#' @seealso \code{\link{equate}} for building the complete boolean equation from curated gates, \code{\link{illustrate}} for visualizing the fault tree structure
#' 
#' @keywords fault tree
#' @importFrom dplyr %>% filter left_join inner_join select group_by summarize mutate arrange distinct case_when if_else across any_of
#' @export
#' @examples
#' 
#' # Load dependencies
#' library(dplyr)
#' library(tidyfault)
#' 
#' # Load example data into our environment
#' data("fakenodes")
#' data("fakeedges")
#' 
#' # Build the gate-level representation used by downstream functions
#' gates <- curate(nodes = fakenodes, edges = fakeedges)
#' gates
#'
#' # Example downstream workflow from curate() output
#' formula <- gates %>%
#'    equate() %>%
#'    formulate()
#' gates %>%
#'    concentrate(method = "mocus_rcpp") %>%
#'    tabulate(formula = formula, method = "mocus_rcpp")

curate = function(nodes, edges){

  nodes = as_tree(nodes, edges)

  # The top event is not a gate: refuse any tree whose top event does not hand
  # off to exactly one gate. No default logic is applied.
  check_top(nodes, edges)
  check_edges(nodes, edges)

  # The top event and the gates with their inputs, in node order and then edge
  # order. A house event is a constant: 1 (on) or 0 (off).
  event = as.character(nodes$event)
  type = as.character(nodes$type)
  house = type %in% c("true", "false")
  item = ifelse(type == "true", "1", ifelse(type == "false", "0", event))
  text = ifelse(house, item, quote_event(event))

  from = match(edges$from, nodes$id)
  keep = which(!is.na(from) & !type[from] %in% leaf_types())
  keep = keep[order(from[keep])]
  to = match(edges$to[keep], nodes$id)
  from = from[keep]
  # Gates are identified by name, so each input counts once per gate name
  name = event[from]
  first = !duplicated(paste(name, event[to], sep = ""))
  from = from[first]
  to = to[first]

  # One row per gate, with its inputs as text in the grammar of the equation
  # and as a list
  name = name[first]
  gate = unique(name)
  rows = from[match(gate, name)]
  group = match(name, gate)
  gates = tibble::tibble(
    gate = nodes$event[rows],
    type = nodes$type[rows],
    class = factor(ifelse(as.character(nodes$type[rows]) == "top", "top", "gate"), levels = c("top", "gate")),
    n = base::tabulate(group, nbins = length(rows)))
  group = factor(group, levels = seq_along(rows))
  text = unname(split(text[to], group))
  items = unname(split(item[to], group))
  # Top event first, followed by the gates
  o = order(as.integer(gates$class), gates$gate, method = "radix")
  gates = gates[o, ]
  text = text[o]
  items = items[o]
  k = if ("vote" %in% gates$type) nodes[["k"]][rows][o]
  gates$set = vapply(seq_len(nrow(gates)), function(i) {
    equate_gate_text(gates$type[i], text[[i]], k[i])
  }, "")
  gates$items = items
  gates = gates[c("gate", "type", "class", "n", "set", "items")]
  if (!is.null(k)) gates$k = k
  gates
}

# Every edge must end at a node; a gate would silently lose that input otherwise.
check_edges = function(nodes, edges) {
  lost = which(edges$from %in% nodes$id & !edges$to %in% nodes$id)
  if (length(lost) == 0L) return(invisible(TRUE))
  from = nodes$event[match(edges$from[lost[1L]], nodes$id)]
  stop("curate(): `", from, "` has an edge to id ", edges$to[lost[1L]],
       ", which is not in `nodes`. Add that node or remove the edge.", call. = FALSE)
}

# Validate the top event: exactly one node of type "top", with exactly one
# child, and that child a gate of any type. Stops with a message
# naming the top event, its children and the fix.
check_top = function(nodes, edges) {
  type = as.character(nodes$type)
  tops = which(type == "top")
  if (length(tops) != 1L) {
    stop(
      "curate(): a fault tree needs exactly one top event (type \"top\"), ",
      "but found ", length(tops),
      if (length(tops) > 0L) paste0(": ", paste0("`", nodes$event[tops], "`", collapse = ", ")),
      ". Give one node type \"top\" and connect it to the tree through one ",
      "`and` or `or` gate.",
      call. = FALSE)
  }
  top_id = nodes$id[tops]
  top = as.character(nodes$event[tops])
  child_ids = edges$to[edges$from == top_id]
  pos = match(child_ids, nodes$id)
  children = ifelse(is.na(pos), paste0("id ", child_ids), as.character(nodes$event[pos]))
  child_types = ifelse(is.na(pos), NA_character_, type[pos])
  n = length(child_ids)
  listing = paste0("`", children, "`", collapse = ", ")
  if (n == 0L) {
    stop(
      "curate(): the top event `", top, "` must connect to the tree through ",
      "exactly one gate, but it has 0 children. ",
      "Add an edge from `", top, "` to one `and` or `or` gate.",
      call. = FALSE)
  }
  if (n > 1L) {
    stop(
      "curate(): the top event `", top, "` must connect to the tree through ",
      "exactly one gate, but it has ", n, " children: ", listing, ". ",
      "The top event carries no logic of its own. Insert an `or` gate (any ",
      "child fails the system) or an `and` gate (all children must fail) ",
      "between `", top, "` and its ", n, " children.",
      call. = FALSE)
  }
  if (is.na(child_types) || !child_types %in% gate_types()) {
    what = if (is.na(child_types)) {
      "is not in `nodes`"
    } else if (child_types == "basic") {
      "is a basic event (type \"basic\"), not a gate"
    } else {
      paste0("is of type \"", child_types, "\", not a gate")
    }
    stop(
      "curate(): the top event `", top, "` must connect to the tree through ",
      "exactly one gate, but its only child, ", listing, ", ", what, ". ",
      "Insert an `or` or `and` gate between `", top, "` and ", listing, ".",
      call. = FALSE)
  }
  invisible(TRUE)
}
