#' Build the gates table from nodes and edges
#'
#' This function *curates* a `data.frame` of N `gates` and the `sets` of events immediately linked to those gates.
#' 
#' @param nodes (Required) data.frame of N `nodes` (1 to N rows), with a unique `id` for each node, an `event` name describing the node (some events occur multiple times), and a `type` vector categorizing nodes as `"and"` | `"or"` gates, `"top"` nodes, or `"basic"` events (the leaves of the tree). The type `"not"` is the NOT gate from tidyfault 0.2.0; a node typed `"not"` that has no children is still read as a basic event, with a message once per session
#' @param edges (Required) data.frame of N `edges` (1 to N rows), showing ties between the `from` node's `id` to the `to` node's `id`.
#' 
#' @return A `data.frame` (tibble) with one row per gate, containing:
#'   \itemize{
#'     \item `gate`: Character vector of gate/event names
#'     \item `type`: Character vector indicating gate type (`"top"`, `"and"`, or `"or"`)
#'     \item `class`: Factor with levels `"top"` and `"gate"`, classifying nodes as top events or intermediate gates
#'     \item `n`: Integer count of events immediately connected to this gate
#'     \item `set`: Character string containing the boolean expression for this gate's inputs, using `*` for AND operations and `+` for OR operations, wrapped in parentheses
#'     \item `items`: List column containing character vectors of event names that are inputs to this gate
#'   }
#'   Rows are sorted with top events first, followed by gates in alphabetical order.
#' 
#' @details This function performs the initial curation step in the fault tree analysis workflow:
#'   \itemize{
#'     \item Checks the top event first: `nodes` must hold exactly one node of type `"top"`, it must have exactly one child, and that child must be an `"and"` or `"or"` gate. The top event carries no logic of its own, so a top event with several children (or with a basic event as its child) is an error that names the children and asks you to insert an `and` or `or` gate; no default logic is applied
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
#' @importFrom dplyr %>% filter left_join select group_by summarize mutate arrange ungroup case_when
#' @importFrom tibble tibble
#' @importFrom stringr str_replace_all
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
  check_supported(nodes)

  # The top event is not a gate (SPEC TF4.2): refuse any tree whose top event
  # does not hand off to exactly one AND/OR gate. No default logic is applied.
  check_top(nodes, edges)

  # Let's write a function to identify the paths for each gate
  
  # Take our list of nodes
  nodes %>%
    # Filter to just gates (meaning AND or OR operators)
    filter(type %in% c("top", "and", "or")) %>%
    # And join in the names of the nodes that connect 'to' each gate
    # (where gates are represented by 'id' in nodes dataset, 
    # and 'from' in edges dataset)
    left_join(by = c("id" = "from"), y = edges)   %>%
    # Now that we have the unique ID 'id' for each 'to' node,
    # Let's join in the non-unique 'event' identifier for that 'to' node,
    left_join(by = c("to" = "id"), 
              # We'll name the 'event' identifier 'to_event', 
              # since it's the 'event' name for the 'to' nodes for that gate
              y = nodes %>% select(id, to_event = event)) %>%
    # Now, we only need 3 columns
    # we'll keep the original from event, and name it 'gate' 
    # (they are all gates)
    # as well as the type of that 'from' gate
    # and the event name for the 'to_event' it connected to
    select(gate = event, type, to_event) %>%
    # Finally, let's summarize our data by gate,
    # giving us 1 row per gate,
    group_by(gate) %>%
    # where for each gate, we know...
    summarize(
      # the type of gate
      type = unique(type),
      # Classify our gates into top event versus gate
      class = case_when(
        type == "top" ~ "top",
        type %in% c("and", "or") ~ "gate"),
      # Order as factor
      class = factor(class, levels = c("top", "gate")),
      # Count the number of events immediately following that gate
      n = length(to_event),
      # concatenate together all the to_events, separated by a "|" symbol
      set = paste(to_event, collapse = "|"),
      # Also contain the events in a list item
      items = list(to_event)) %>%
    # Let's adjust our nomenclature a bit,
    # clarifying based on the gate 'type' whether that "|" signifies 
    # an AND relationship or an OR relationship 
    # between any multiple events shown per gate.
    mutate(set = case_when(
      # If the gate is "AND",
      type == "and" ~ set %>%
        # Replace the "|" divider with a multiplication sign
        str_replace_all(pattern = "[|]", replacement = " * "),
      # If the gate is "OR"
      type == "or" ~ set %>% 
        # Replace the "|" divider with an addition sign
        str_replace_all(pattern = "[|]", replacement = " + "),
      # The top event has exactly one child (checked by check_top()), so its
      # set is that one gate's name: nothing to join, no logic of its own
      TRUE ~ set),
      # Finally, let's bind them together between parentheses,
      # So as to respect order of operations
      set = paste(" (", set, ") ", sep = "")) %>%
    # Sort so that the top event comes first, followed by the gates
    arrange(class, gate) %>%
    ungroup() %>%
    # Return the result
    return()
  
}

# Validate the top event (SPEC TF4.2): exactly one node of type "top", with
# exactly one child, and that child an "and" or "or" gate. Stops with a message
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
  if (is.na(child_types) || !child_types %in% c("and", "or")) {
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

# Gates the tree format knows but curate() cannot build yet.
check_supported = function(nodes) {
  new = intersect(c("not", "xor", "vote", "true", "false"), nodes$type)
  if (length(new) > 0L) {
    stop(
      "curate(): node type ", paste0("\"", new, "\"", collapse = ", "),
      " is not supported yet. Use only \"top\", \"and\", \"or\" and \"basic\".",
      call. = FALSE)
  }
  invisible(TRUE)
}
