#' `fakenodes` fault tree nodes dataset
#'
#' An example dataset of nodes in a demonstration fault tree.
#'
#' @format ## `fakenodes`
#' A data frame with 12 rows and 3 columns:
#' \describe{
#'   \item{id}{Unique identifier (1 to N) for each node. Some events occur multiple times, but each time they have a unique `id`}
#'   \item{event}{name of event. `"T"` mean top event. `"G1"`, `"G2"`, etc. mean gates.}
#'   \item{type}{`factor` classification as "top", "and", "or", or "basic" (a basic event, the leaf of the tree). Before tidyfault 0.2.0 basic events were typed "not"; that type is now the NOT gate.}
#'   ...
#' }
#'
#' @examples
#' data("fakenodes")
#' head(fakenodes)
#' dim(fakenodes)
"fakenodes"
