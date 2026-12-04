#' Find the minimal cut sets
#'
#' This function *concentrates* a fault tree into its minimal cut sets. A *cut set* is a set of basic events that, if they all occur, cause the top event (system failure). It is *minimal* when no event can be removed from it and the rest still cause the top event. It takes the data.frame outputted by the `curate()` function.
#'
#' @param data (Required) data.frame containing output from `curate()`. Expects the gates data.frame with columns `gate`, `type`, `class`, and `items`.
#' @param method (Optional) Character string specifying the algorithm. Default is `"bottomup"`. Supported values are `"bottomup"`, `"mocus_rcpp"`, `"mocus_r"`, and `"mocus_original"`. All four return the same cut sets in the same order.
#' @param max_order (Optional) Whole number. Keep only the cut sets with at most this many events. Default is `NULL`, which keeps them all.
#'
#' @return A character vector where each element is a minimal cut set, its events joined by `*` (e.g., `"A*B"` for events A AND B). Each is a minimal set of events whose simultaneous occurrence causes system failure. If `max_order` leaves none, the result is `character(0)`.
#'
#' @details The methods differ in speed, not in their result:
#'   \itemize{
#'     \item \strong{Bottom-up} (`method = "bottomup"`, the default): starts at the gates that hold only basic events and works up. Each gate's minimal cut sets are found once, from its children's, and reused wherever that gate appears. Use it for trees with shared gates and repeated events, which the top-down search may never finish.
#'     \item \strong{MOCUS in C++} (`method = "mocus_rcpp"`): MOCUS, the Method of Obtaining Cut Sets, works from the top event down. It replaces each gate by its children until only basic events are left. This is the compiled version, `mocus_rcpp()`.
#'     \item \strong{MOCUS in R} (`method = "mocus_r"`): the same search in R, `mocus_r()`, for when compiled code is unavailable.
#'     \item \strong{Original MOCUS} (`method = "mocus_original"`): the first version of the package's search, kept for comparison.
#'   }
#'   Every method drops duplicate cut sets and any cut set that contains another (absorption). Cut sets are ordered fewest events first, then by the sorted position of their events.
#'
#'   \strong{Large trees.} A big tree can have millions of minimal cut sets, and nearly all of them need many failures at once, so they add little to the risk. `max_order = 4` lists only those with at most four events. The bottom-up method drops larger sets at every gate, so this is also much faster, and the sets it returns are exactly the ones of that size in the full result. The MOCUS methods find every cut set first and then filter.
#'
#'   The bottom-up method stops with an error when one gate would produce more than `getOption("tidyfault.max_sets", 2e7)` candidate cut sets. Set `max_order`, or raise that option if the computer has the memory.
#'
#' @seealso \code{\link{curate}} for preparing gate data, \code{\link{mocus_rcpp}}, \code{\link{mocus_r}}, and \code{\link{mocus}} for MOCUS implementations, \code{\link{tabulate}} for analyzing and summarizing minimal cut sets
#'
#' @keywords minimization minimum cutset fault tree
#' @importFrom dplyr %>%
#' @export
#' @examples
#' # Load dependencies
#' library(dplyr)
#' library(tidyfault)
#'
#' # Load example data into our environment
#' data("fakenodes")
#' data("fakeedges")
#'
#' # Find the minimal cut sets of a fault tree
#' gates <- curate(nodes = fakenodes, edges = fakeedges)
#' concentrate(gates)
#'
#' # Only the cut sets with at most two events
#' concentrate(gates, max_order = 2)
#'
#' # Summarize them
#' formula <- gates %>%
#'    equate() %>%
#'    formulate()
#' gates %>%
#'    concentrate() %>%
#'    tabulate(formula = formula)
concentrate = function(data, method = c("bottomup", "mocus_rcpp", "mocus_r", "mocus_original"),
                       max_order = NULL){
  method = match.arg(method)
  if (!is.null(max_order) &&
      !(is.numeric(max_order) && length(max_order) == 1L && is.finite(max_order) &&
        max_order >= 1 && max_order == round(max_order))) {
    stop("`max_order` must be one whole number, 1 or more, or NULL for no limit.", call. = FALSE)
  }

  if (method == "bottomup") {
    return(cutsets_bottomup(data, max_order = max_order))
  }

  if (method == "mocus_rcpp") {
    out = mocus_rcpp_ids(data)
    cuts = absorb_ids(unlist(out$raw, use.names = FALSE), lengths(out$raw), out$tokens)
  } else {
    cuts = absorb_cutsets(mocus(data, method = method))
  }

  if (is.null(max_order)) {
    return(cuts)
  }
  cuts[lengths(strsplit(cuts, "*", fixed = TRUE)) <= max_order]
}

# Minimal cut sets by absorption. MOCUS products contain only plain basic
# events, so dropping duplicates and supersets gives the minimal sum of
# products. Order: fewest events first, then by sorted event position.
absorb_cutsets = function(products) {
  labels = unique(unlist(products, use.names = FALSE))
  absorb_ids(match(unlist(products, use.names = FALSE), labels), lengths(products), labels)
}

# Absorption on integer-coded products: `flat` holds every product's indices
# into `labels`, one after another, and `lens` each product's length. The
# compiled routine returns the ordered, pasted minimal sets; the event order
# comes from R's sort(), so locale collation is unchanged.
absorb_ids = function(flat, lens, labels) {
  if (length(lens) == 0L) {
    return(character(0))
  }
  flat = as.integer(flat)
  events = sort(labels[unique(flat)])
  rank = match(labels, events)
  absorb_strings_cpp(flat, as.integer(lens), length(labels), rank, as.character(labels))
}
