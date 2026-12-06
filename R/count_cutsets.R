#' Count the minimal cut sets of a fault tree by size
#'
#' Counts the minimal cut sets of a tree, by how many basic events each one
#' holds, without listing them. This works on trees whose cut sets are too many
#' to list with `concentrate()`.
#'
#' @param data (Required) A tree table from `curate()`.
#'
#' @return A tibble with one row for each size that occurs, smallest first:
#'   `order` (the number of events in a cut set, an integer) and `n` (how many
#'   minimal cut sets have that size, a double, so that very large counts
#'   stay exact up to 2^53). A tree whose top event always or never happens gives
#'   no rows, with a message.
#'
#' @details A tree without NOT or XOR gates is counted from its decision diagram,
#'   without listing any cut set. A tree with NOT or XOR gates is counted from the
#'   list of `concentrate()`, which gives its message; a negated event counts as
#'   one event. The decision diagram stops with an error when it passes
#'   `getOption("tidyfault.max_nodes", 2e7)` rows. Counts are exact up to 2^53,
#'   about 9e15.
#'
#' @seealso \code{\link{concentrate}} to list the cut sets.
#' @keywords minimum cutset
#' @export
#' @examples
#' data("fakenodes")
#' data("fakeedges")
#' gates <- curate(nodes = fakenodes, edges = fakeedges)
#' count_cutsets(gates)
count_cutsets = function(data) {
  tree = as_and_or(data)
  constant = attr(tree, "constant")
  if (!is.null(constant)) {
    inform_constant(constant)
    return(tibble::tibble(order = integer(), n = numeric()))
  }
  if (isFALSE(attr(tree, "coherent"))) {
    cuts = concentrate(data)
    n = table(lengths(strsplit(cuts, "*", fixed = TRUE)))
    return(tibble::tibble(order = as.integer(names(n)), n = as.numeric(n)))
  }
  cutsets_dd(tree, count_only = TRUE)
}
