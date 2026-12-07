#' Enumerate the truth table of a fault tree
#'
#' This function takes a supplied function `f` and computes the system failure outcomes (1 = failure vs. 0 = not) given every possible combination of input events failing (1) or not failing (0). Outputs a `data.frame`.
#' 
#' @param f (Required) Function outputted by `formulate()`, including arguments for all input events in the fault tree (excluding gates or top events). The function should accept binary (0/1) arguments for each basic event and return a numeric value.
#' 
#' @return A `data.frame` containing a truth table with:
#'   \itemize{
#'     \item One column for each input event (named according to the function's formal arguments)
#'     \item An `outcome` column indicating system failure (1) or no failure (0)
#'   }
#'   Rows are arranged in descending order by `outcome`, with failure cases listed first. The truth table contains 2^n rows where n is the number of input events, representing all possible combinations of event states.
#' 
#' @details This function generates a complete truth table by:
#'   \itemize{
#'     \item Extracting the formal arguments from the supplied function to identify all input events
#'     \item Creating a grid of all possible binary combinations (0/1) for each event using `tidyr::expand_grid()`
#'     \item Evaluating the function for each combination to determine system failure
#'     \item Converting outcomes to binary: any value >= 1 indicates failure (1), otherwise no failure (0)
#'   }
#'   The function is designed to work with boolean functions created by `formulate()` that represent fault tree logic. The outcome threshold (>= 1) allows for functions that may return counts or probabilities rather than strict boolean values.
#' 
#' @seealso \code{\link{formulate}} for creating the function from a boolean equation
#' 
#' @keywords boolean logic fault tree equation
#' @importFrom dplyr %>% mutate arrange desc
#' @importFrom methods formalArgs
#' @importFrom tidyr expand_grid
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
#' # Build fault tree function and generate full truth table
#' formula <- curate(nodes = fakenodes, edges = fakeedges) %>%
#'    equate() %>%
#'    formulate()
#' truth_table <- calculate(formula)
#' truth_table
#'
#' # Optional downstream use with MOCUS minimization
#' curate(nodes = fakenodes, edges = fakeedges) %>%
#'    concentrate(method = "mocus_rcpp")


calculate = function(f){

  # The table has 2^n rows; R cannot index more than .Machine$integer.max
  n_events = length(formalArgs(f))
  if (n_events * log(2) >= log(.Machine$integer.max)) {
    rlang::abort(paste0(
      "This tree has ", n_events, " basic events, so its truth table would ",
      "have 2^", n_events, " rows, more than R can hold (",
      format(.Machine$integer.max, big.mark = ",", scientific = FALSE),
      "). Use `fast = TRUE` in `quantify()`, which does not build a truth ",
      "table."),
      class = "tidyfault_too_many_rows")
  }

  # Every combination of 0 and 1, with one column per basic event
  fgrid = rlang::inject(expand_grid(!!!rlang::rep_named(formalArgs(f), list(c(0, 1)))))

  fgrid %>%
    # Evaluate the function on whole columns; 1 or more is a failure
    mutate(outcome = as.numeric(do.call(f, as.list(fgrid)) >= 1)) %>%
    # Arrange from top to bottom
    arrange(desc(outcome))
}
