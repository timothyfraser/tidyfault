#' Write the Boolean equation of the top event
#'
#' This function extracts the equation for a fault tree from a `data.frame` of `gate`s and `set`s, outputted by `curate()`.
#' 
#' @param data (Required) data.frame of N gates, containing columns for `gate`, `type`, and `set`. Outputted by `curate()`. Must have at least one row with `class == "top"` representing the top event.
#' @param form (Optional) How to write the equation: `"auto"` (the default), `"full"` or `"compact"`. `"full"` writes every gate out in terms of basic events, and stops when the equation would mention more than `getOption("tidyfault.max_terms", 1e6)` basic events. `"compact"` writes each repeated part once, under its gate's name. `"auto"` is `"full"` up to that limit; above it, it is `"compact"` and tells you so.
#' 
#' @return A character string containing the complete boolean equation for the entire fault tree. The equation:
#'   \itemize{
#'     \item Uses `*` (multiplication) to represent AND operations
#'     \item Uses `+` (addition) to represent OR operations
#'     \item Uses `not(A)`, `xor(A, B)` and `vote(2, A, B, C)` for NOT, XOR and voting gates, and `1` or `0` for house events
#'     \item Writes event names that are not valid R names in backticks
#'     \item Contains only basic event names (no gate references)
#'     \item Is wrapped in parentheses to preserve order of operations
#'     \item Represents the top event's boolean logic in terms of all basic events
#'   }
#'   This equation can be passed directly to `formulate()` to create an executable function.
#'
#'   The compact form is a character vector. Element 1 is the equation of the top event; each further element is the equation of one repeated part, meaning a gate that is reachable from the top event and used by two or more gates. The names of the vector are the names of the top event and of the parts. Inside an equation, a part appears as its name. Each part follows every equation that uses it. `cat(eq, sep = "\n")` prints it and `tibble::enframe(eq)` makes it long data. A tree with no shared gate gives the full equation, as one unnamed string, in every form.
#' 
#' @details This function builds the complete boolean equation in one pass:
#'   \itemize{
#'     \item Orders the gates once, children first
#'     \item Counts how many times the written-out equation would mention a basic event; a gate shared by several parents is written out once per parent, so this count can grow very fast
#'     \item Above `getOption("tidyfault.max_terms", 1e6)`, stops if `form = "full"`, or writes the compact form if `form = "auto"`
#'     \item Writes each gate from the finished text of its inputs, and returns the text of the top event (first row of the data.frame)
#'   }
#'   The boolean operators (`*` for AND, `+` for OR) and parentheses match the `set` strings created by `curate()`. Gates that refer to each other in a cycle are reported by name.
#' 
#' @seealso \code{\link{curate}} for creating the gates data.frame, \code{\link{formulate}} for converting the equation string into an executable function
#' 
#' @keywords fault tree equation
#' @importFrom dplyr %>%
#' @importFrom stringr str_detect str_replace str_replace_all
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
#' # Build gate-level representation and expand to a full boolean equation
#' gates <- curate(nodes = fakenodes, edges = fakeedges)
#' equation <- equate(gates)
#' equation
#'
#' # A gate used twice can be written once, under its name
#' shared = data.frame(
#'   gate = c("T", "G1", "G2", "G3"),
#'   type = c("and", "or", "or", "and"),
#'   set = c("(G1 * G2)", "(G3 + A)", "(G3 + B)", "(C * D)"),
#'   items = I(list(c("G1", "G2"), c("G3", "A"), c("G3", "B"), c("C", "D"))))
#' equate(shared, form = "compact")
#'
#' # Example downstream use of equate() output
#' formula <- formulate(equation)
#' calculate(formula)


equate = function(data, form = c("auto", "full", "compact")){
  form = match.arg(form)
  auto = form == "auto"

  gates = as.character(data$gate)
  items = gate_items(data)
  written = operand_text(items, data[["set"]])
  # Position of each operand in `gates`; NA means a basic event
  pos = lapply(items, function(x) match(x, gates))

  # Order the gates once, children first. A gate that expands into itself,
  # directly or through others, stops here with the gates named.
  order = gate_order(pos, gates)

  # How many times would the written-out equation mention a basic event?
  # A shared gate is counted once per parent, so this can explode.
  mentions = numeric(length(gates))
  for (i in order) {
    mentions[i] = sum(ifelse(is.na(pos[[i]]), 1, mentions[pos[[i]]]))
  }
  limit = getOption("tidyfault.max_terms", 1e6)
  big = mentions[1] > limit
  if (form == "full" && big) {
    stop(
      "The written-out equation of this tree would mention basic events ",
      format(mentions[1], big.mark = ",", scientific = FALSE), " times (limit ",
      format(limit, big.mark = ",", scientific = FALSE),
      ") because gates are shared. Simplify the sharing, or raise the limit with ",
      "options(tidyfault.max_terms = ...) or use `form = \"compact\"`.",
      call. = FALSE)
  }
  if (form == "compact" || (auto && big)) {
    reach = reachable_gates(pos, order)
    named = shared_gates(pos, reach)
    # Nothing is used twice, so there is nothing to write once: the limit guards
    # against repetition
    if (any(named)) {
      if (auto) {
        inform_switch(paste0(
          "This tree is very large: written out in full, its equation would mention basic events ",
          format(mentions[1], big.mark = ",", scientific = FALSE), " times (limit ",
          format(limit, big.mark = ",", scientific = FALSE),
          "). equate() wrote the compact form: each repeated part once, under its gate's name. ",
          "Use `form = \"full\"` to force the full equation."))
      }
      return(equate_compact(data, gates, written, pos, order, reach, named))
    }
  }

  # Write each gate's text from its operands. A gate's text is reused by
  # reference, so pasting is the only cost.
  text = character(length(gates))
  for (i in order) {
    operands = ifelse(is.na(pos[[i]]), written[[i]], text[pos[[i]]])
    text[i] = equate_gate_text(data$type[i], operands, data[["k"]][i])
  }

  # The first row is the top event: the Boolean expression of the whole tree
  text[1]
}

# The gates the top event reaches
reachable_gates = function(pos, order) {
  reach = logical(length(pos))
  reach[1] = TRUE
  for (i in rev(order)) if (reach[i]) reach[pos[[i]][!is.na(pos[[i]])]] = TRUE
  reach
}

# The reachable gates that are referenced two or more times, by one gate or by several
shared_gates = function(pos, reach) {
  p = unlist(pos[reach])
  base::tabulate(p[!is.na(p)], nbins = length(pos)) >= 2L & reach
}

# Each shared gate is written once, under its name; the other gates are
# written into the gates that use them.
equate_compact = function(data, gates, written, pos, order, reach, named) {
  text = character(length(gates))
  for (i in order) if (reach[i]) {
    p = pos[[i]]
    operands = ifelse(is.na(p), written[[i]], ifelse(named[p], quote_event(gates[p]), text[p]))
    text[i] = equate_gate_text(data$type[i], operands, data[["k"]][i])
  }
  # Reverse of children-first: each part comes after the equations that use it
  parts = rev(order)[named[rev(order)]]
  out = c(text[1], text[parts])
  names(out) = c(gates[1], gates[parts])
  out
}

# The text of one gate from the finished text of its operands.
# `k` is the threshold of a voting gate.
equate_gate_text = function(type, operands, k = NULL) {
  type = as.character(type)
  name = if (type %in% c("not", "xor", "vote")) type else ""
  if (type == "vote") operands = c(k, operands)
  sep = switch(type, and = " * ", or = " + ", xor = , vote = ", ", "")
  paste0(" ", name, "(", paste(operands, collapse = sep), ") ")
}

# Event names as the equation writes them: in backticks unless they are R names.
quote_event = function(x) {
  x = as.character(x)
  quoted = paste0("`", gsub("\\", "\\\\", x, fixed = TRUE), "`")
  ifelse(x == make.names(x), x, quoted)
}

# The operands of each gate as text. An operand `0` or `1` is a house event,
# written as it is, unless `set` quotes it: then it is the name of an event.
operand_text = function(items, set) {
  x = unlist(items)
  text = quote_event(x)
  house = x %in% c("0", "1") & !any(grepl("`[01]`", set))
  text[house] = x[house]
  unname(split(text, factor(rep(seq_along(items), lengths(items)), seq_along(items))))
}

# The operands of each gate, as a list of character vectors. Uses the `items`
# column from curate(); otherwise splits the `set` strings.
gate_items = function(data) {
  if ("items" %in% names(data)) return(lapply(data$items, as.character))
  lapply(strsplit(gsub("^\\s*\\(|\\)\\s*$|`", "", data$set), "[*+|]"), trimws)
}

# Gate positions with every gate after the gates it uses.
# `pos[[i]]` holds the positions of the gates that gate i uses (NA = basic event).
# Depth-first with an explicit stack, because trees can be too deep for recursion;
# the stack is always the path from the root to the gate being looked at.
gate_order = function(pos, gates) {
  done = logical(length(pos))
  order = integer()
  for (root in seq_along(pos)) {
    stack = if (done[root]) integer() else root
    while (length(stack) > 0L) {
      i = stack[length(stack)]
      todo = pos[[i]][!is.na(pos[[i]])]
      todo = todo[!done[todo]]
      if (length(todo) == 0L) {
        done[i] = TRUE
        order = c(order, i)
        stack = stack[-length(stack)]
      } else if (todo[1] %in% stack) {
        cycle = c(stack[match(todo[1], stack):length(stack)], todo[1])
        stop(
          "equate(): gates reference each other in a cycle: ",
          paste(gates[cycle], collapse = " -> "),
          ". Remove the loop so every gate bottoms out in basic events.",
          call. = FALSE)
      } else {
        stack = c(stack, todo[1])
      }
    }
  }
  order
}
