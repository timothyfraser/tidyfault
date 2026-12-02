#' Find the minimal cut sets
#'
#' This function *concentrates* the boolean equation of a fault tree to find the minimum cutsets in the fault tree. It takes a data.frame outputted by the `curate()` function and applies one of the available MOCUS implementations to perform boolean minimization.
#' 
#' @param data (Required) data.frame containing output from `curate()`. Expects the gates data.frame with columns `gate`, `type`, `set`, and `items`.
#' @param method (Optional) Character string specifying the minimization algorithm. Default is `"mocus_rcpp"`. Supported values are `"mocus_rcpp"`, `"mocus_r"`, and `"mocus_original"`.
#' 
#' @return A character vector where each element is a minimum cutset represented as a boolean expression (e.g., `"A * B"` for events A AND B). Each cutset represents a minimal set of events whose simultaneous occurrence causes system failure.
#' 
#' @details This function performs boolean minimization to identify the minimum cutsets (minimal failure paths) in a fault tree using the MOCUS algorithm:
#'   \itemize{
#'     \item \strong{Rcpp MOCUS} (`method = "mocus_rcpp"`):
#'       \itemize{
#'         \item Uses the Rcpp-backed MOCUS implementation (`mocus_rcpp()`)
#'         \item Recommended default for speed on larger trees
#'       }
#'     \item \strong{Pure-R fast MOCUS} (`method = "mocus_r"`):
#'       \itemize{
#'         \item Uses the optimized pure-R implementation (`mocus_r()`)
#'         \item Useful when compiled code is unavailable
#'       }
#'     \item \strong{Original MOCUS} (`method = "mocus_original"`):
#'       \itemize{
#'         \item Uses the original MOCUS implementation (`mocus()` with `method = "mocus_original"`) to generate all cutsets
#'         \item Returns the cutsets as character strings
#'       }
#'   }
#'   Every method then minimizes the MOCUS products by absorption: duplicate cutsets and any cutset containing another cutset are dropped. Cutsets are ordered fewest events first, then by the sorted position of their events.
#'   Minimum cutsets represent the smallest combinations of basic events that can cause the top event (system failure) to occur.
#' 
#' @seealso \code{\link{curate}} for preparing gate data for MOCUS method, \code{\link{mocus_rcpp}}, \code{\link{mocus_r}}, and \code{\link{mocus}} for MOCUS implementations, \code{\link{tabulate}} for analyzing and summarizing minimum cutsets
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
#' # Extract minimum cutset from fault tree data
#' formula <- curate(nodes = fakenodes, edges = fakeedges) %>%
#'    equate() %>%
#'    formulate()
#' curate(nodes = fakenodes, edges = fakeedges) %>%
#'    concentrate(method = "mocus_rcpp") %>%
#'    tabulate(formula = formula, method = "mocus_rcpp")
concentrate = function(data, method = c("mocus_rcpp", "mocus_r", "mocus_original")){
  method = match.arg(method)

  if (method == "mocus_rcpp") {
    out = mocus_rcpp_ids(data)
    return(absorb_ids(unlist(out$raw, use.names = FALSE), lengths(out$raw), out$tokens))
  }

  output = switch(
    method,
    mocus_r = data %>% mocus_r(),
    mocus_original = mocus(data, method = "mocus_original")
  )

  absorb_cutsets(output)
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
# compiled routine returns the minimal sets; this orders and pastes them.
absorb_ids = function(flat, lens, labels) {
  if (length(lens) == 0L) {
    return(character(0))
  }
  mins = absorb_cpp_impl(as.integer(flat), as.integer(lens), length(labels))
  events = sort(labels[unique(flat)])
  pos = match(labels, events)
  idx = lapply(mins, function(x) sort(pos[x]))
  n = lengths(idx)
  if (max(n) == 0L) {
    return(rep("", length(idx)))
  }
  cols = lapply(seq_len(max(n)), function(k) vapply(idx, function(x) x[k], numeric(1)))
  idx = idx[do.call(order, c(list(n), cols))]
  vapply(idx, function(x) paste(events[x], collapse = "*"), character(1))
}
