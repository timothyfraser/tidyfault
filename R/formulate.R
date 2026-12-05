#' Turn the Boolean equation into an R function
#'
#' This function *formulates* a character string (the boolean equation of a fault tree) into an R \code{function} that evaluates system failure. Handles AND, OR, NOT, XOR and voting gates, and trees of any depth.
#' 
#' @param formula (Required) A character string containing the boolean logic equation of a fault tree. Should use `*` for AND operations, `+` for OR operations, `not(A)`, `xor(A, B)` and `vote(2, A, B, C)` for the other gates, and parentheses for grouping. The equation should contain only basic event names (no gate references); a name that is not a valid R name, such as `A-1`, is written in backticks. Typically output from `equate()`. A named character vector in the compact form of `equate()` (the top event, then each repeated part) is also accepted: the function sets each part once, from the basic events up, and then gives the top equation.
#' 
#' @return A function object that:
#'   \itemize{
#'     \item Accepts named arguments for each basic event in the formula
#'     \item Each argument accepts numeric values (typically 0 or 1 for binary events)
#'     \item Returns a numeric value representing the system state (typically 0 for no failure, >= 1 for failure)
#'     \item Evaluates the boolean equation using R's arithmetic operators (`*` for AND, `+` for OR)
#'   }
#'   The function can be called directly with event values or passed to `calculate()` to generate a complete truth table.
#' 
#' @details This function converts a boolean equation string into an executable R function through the following process:
#'   \itemize{
#'     \item Parses the equation, from the inside out when its brackets are nested too deeply for the parser of R
#'     \item Creates formal arguments for the function, one for each unique event name, sorted
#'     \item Uses the parsed equation as the body of the function
#'     \item Returns a function that can be called with named arguments for each event
#'   }
#'   The function uses R's arithmetic operators where multiplication (`*`) represents AND logic and addition (`+`) represents OR logic. When called with binary inputs (0/1), the function returns 0 for no failure and a positive value for failure. The function preserves the order of operations through parentheses in the original formula. `not()`, `xor()` and `vote()` return 1 or 0, and count an input of 1 or more as failed; they live inside the package, which is the environment of the returned function.
#' 
#' @seealso \code{\link{equate}} for generating the boolean equation string, \code{\link{calculate}} for generating truth tables from the function
#' 
#' @keywords fault tree formula boolean equation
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
#' # Build a boolean equation and convert it to an executable function
#' equation <- curate(nodes = fakenodes, edges = fakeedges) %>%
#'    equate()
#' formula <- formulate(equation)
#' formula
#'
#' # A gate used twice, written once under its name
#' shared = data.frame(
#'   gate = c("T", "G1", "G2", "G3"),
#'   type = c("and", "or", "or", "and"),
#'   set = c("(G1 * G2)", "(G3 + A)", "(G3 + B)", "(C * D)"),
#'   items = I(list(c("G1", "G2"), c("G3", "A"), c("G3", "B"), c("C", "D"))))
#' eq = equate(shared, form = "compact")
#' tibble::enframe(eq)
#' formulate(eq)
#'
#' # Evaluate across all combinations of basic events
#' calculate(formula)

formulate = function(formula){
  if (length(formula) > 1L) return(formulate_compact(formula))

  # Parse the equation, and take one argument per basic event, sorted by name
  body = parse_equation(formula)
  events = sort(all.vars(body))
  args = rlang::rep_named(events, list(rlang::missing_arg()))

  # The package namespace holds not(), xor() and vote(), so the function works,
  # and prints, the same in every session
  rlang::new_function(args, body, env = asNamespace("tidyfault"))
}

# The function of a compact equation: the parts are set once, children first.
formulate_compact = function(eq) {
  parts = names(eq)[-1]
  if (is.null(names(eq)) || any(is.na(names(eq)) | names(eq) == "")) {
    stop("formulate(): every element of a compact equation needs a name: the top event, then each part.",
      call. = FALSE)
  }
  dup = unique(parts[duplicated(parts)])
  if (length(dup) > 0L) {
    stop("formulate(): the part ", dup[1], " is defined twice.", call. = FALSE)
  }
  exprs = lapply(unname(eq), parse_equation)
  used = unique(unlist(lapply(exprs, all.vars)))
  unused = setdiff(parts, used)
  if (length(unused) > 0L) {
    stop("formulate(): the part ", unused[1], " is never used.", call. = FALSE)
  }
  # A part may only be used by equations before it; otherwise its name is also
  # a basic event, or the order is wrong
  for (i in seq_along(parts) + 1L) {
    later = unlist(lapply(exprs[seq(i, length(eq))], all.vars))
    if (parts[i - 1L] %in% later) {
      stop("formulate(): the part ", parts[i - 1L], " is used by itself or by a part written before it. ",
        "Give it a name that no basic event has, and list each part after the equations that use it.",
        call. = FALSE)
    }
  }
  if (any(parts %in% c("not", "xor", "vote"))) {
    stop("formulate(): a part has the name of a function of the package (not, xor or vote).", call. = FALSE)
  }
  events = sort(setdiff(used, parts))
  steps = lapply(rev(seq_along(eq)[-1]), function(i) call("<-", as.name(names(eq)[i]), exprs[[i]]))
  body = as.call(c(list(as.name("{")), steps, list(exprs[[1]])))
  args = rlang::rep_named(events, list(rlang::missing_arg()))
  rlang::new_function(args, body, env = asNamespace("tidyfault"))
}

# Parse an equation of any depth. The parser of R stops at 50 nested brackets.
parse_equation = function(formula, max_depth = 40L) {
  b = charToRaw(enc2utf8(formula))
  # Brackets inside a quoted event name are part of the name
  quoted = cumsum(b == charToRaw("`")) %% 2L == 1L
  open = b == charToRaw("(") & !quoted
  close = b == charToRaw(")") & !quoted
  depth = cumsum(open - close)
  if (max(depth, 0) <= max_depth) return(parse(text = formula, keep.source = FALSE)[[1]])
  parse_nested(b, depth + close, which(open), quoted, step = max_depth)
}

# Build the expression from the inside out: cut the text into chunks of at most
# `step` nested brackets, parse each chunk, and put the finished inner chunks in
# the place of their placeholders. `depth` counts both brackets of a group inside it.
parse_nested = function(b, depth, open, quoted, step) {
  # A function name, such as `vote`, belongs to the group it opens
  letter = b %in% charToRaw("abcdefghijklmnopqrstuvwxyz") & !quoted
  p = open
  for (s in seq_len(nchar("vote"))) {
    p = p[p > s]
    p = p[letter[p - s]]
    depth[p - s] = depth[p]
  }
  runs = rle(pmax((depth - 1L) %/% step, 0))
  end = cumsum(runs$lengths)
  start = end - runs$lengths + 1L
  level = runs$values + 1L

  text = replicate(max(level), character())
  inner = replicate(max(level), list())
  build = function(i) {
    expr = parse(text = paste(text[[i]], collapse = ""), keep.source = FALSE)[[1]]
    do.call(substitute, list(expr, inner[[i]]))
  }
  for (r in seq_along(level)) {
    i = level[r]
    if (r > 1L && level[r - 1L] > i) {
      # Event names cannot start with `!`, so the placeholder is never an event
      hole = paste0("!", length(inner[[i]]) + 1L)
      inner[[i]][[hole]] = build(i + 1L)
      text[[i]] = c(text[[i]], "`", hole, "`")
      text[[i + 1L]] = character()
      inner[[i + 1L]] = list()
    }
    piece = rawToChar(b[start[r]:end[r]])
    Encoding(piece) = "UTF-8"
    text[[i]] = c(text[[i]], piece)
  }
  build(1L)
}
