#' Find the minimal cut sets
#'
#' This function *concentrates* a fault tree into its minimal cut sets. A *cut set* is a set of basic events that, if they all occur, cause the top event (system failure). It is *minimal* when no event can be removed from it and the rest still cause the top event. It takes the data.frame outputted by the `curate()` function.
#'
#' @param data (Required) data.frame containing output from `curate()`. Expects the gates data.frame with columns `gate`, `type`, `class`, and `items`, plus `k` if the tree has a voting gate.
#' @param method (Optional) Character string specifying the algorithm. Default is `"auto"`, which uses the bottom-up search and, if a gate passes `getOption("tidyfault.switch_sets", 1e5)` candidate cut sets, says so in a message and finds them with a binary decision diagram instead. Supported values are `"auto"`, `"bottomup"`, `"bdd"`, `"mocus_rcpp"`, `"mocus_r"`, and `"mocus_original"`. All of them return the same cut sets in the same order. A method you name is never replaced.
#' @param max_order (Optional) Whole number. Keep only the cut sets with at most this many events, negated events included. Default is `NULL`, which keeps them all.
#'
#' @return A character vector where each element is a minimal cut set, its events joined by `*` (e.g., `"A*B"` for events A AND B). Each is a minimal set of events whose simultaneous occurrence causes system failure. If `max_order` leaves none, the result is `character(0)`. In trees with NOT or XOR gates a cut set can also hold negated events (see Details).
#'
#' @details The methods differ in speed, not in their result:
#'   \itemize{
#'     \item \strong{Automatic} (`method = "auto"`, the default): runs the bottom-up search. It stops counting at `getOption("tidyfault.switch_sets", 1e5)` candidate cut sets in one gate; past that it prints one message and finds the cut sets with a binary decision diagram. Trees with NOT or XOR gates always use the bottom-up search.
#'     \item \strong{Bottom-up} (`method = "bottomup"`): starts at the gates that hold only basic events and works up. Each gate's minimal cut sets are found once, from its children's, and reused wherever that gate appears. Use it for trees with shared gates and repeated events, which the top-down search may never finish.
#'     \item \strong{Decision diagram} (`method = "bdd"`): builds a binary decision diagram of the tree, a table that holds the top event as a chain of yes-or-no choices about each basic event, and reads the minimal cut sets from it (Rauzy, 1993). It counts them before listing them, so it can say how many there are when they are too many to list. It reads trees without NOT and XOR gates.
#'     \item \strong{MOCUS in C++} (`method = "mocus_rcpp"`): MOCUS, the Method of Obtaining Cut Sets, works from the top event down. It replaces each gate by its children until only basic events are left. This is the compiled version, `mocus_rcpp()`.
#'     \item \strong{MOCUS in R} (`method = "mocus_r"`): the same search in R, `mocus_r()`, for when compiled code is unavailable.
#'     \item \strong{Original MOCUS} (`method = "mocus_original"`): the first version of the package's search, kept for comparison.
#'   }
#'   Every method drops duplicate cut sets and any cut set that contains another (absorption). Cut sets are ordered fewest events first, then by the sorted position of their events.
#'
#'   \strong{Voting gates and house events.} For every method these are first rewritten as AND and OR gates. A voting gate needs at least `k` of its inputs; a house event is a condition fixed on or off. The result is the list of minimal cut sets, as for any other tree.
#'
#'   \strong{NOT and XOR gates.} With these, the top event can depend on something \emph{not} happening. A cut set can then hold a negated event, written `!A`: `"A*!B"` means that A happens and B does not. The list is correct, since the top event happens exactly when at least one of its cut sets does, but a shorter list may exist. `concentrate()` says so in a message. A negated event counts as an event in `max_order`.
#'
#'   If the top event always happens or can never happen, the result is `character(0)` and a message says which.
#'
#'   \strong{Large trees.} A big tree can have millions of minimal cut sets, and nearly all of them need many failures at once, so they add little to the risk. `max_order = 4` lists only those with at most four events. The bottom-up method drops larger sets at every gate, so this is also much faster, and the sets it returns are exactly the ones of that size in the full result. The MOCUS methods find every cut set first and then filter.
#'
#'   The bottom-up method stops with an error when one gate would produce more than `getOption("tidyfault.max_sets", 2e7)` candidate cut sets. Set `max_order`, or raise that option if the computer has the memory.
#'
#'   The decision diagram stops with an error when it passes `getOption("tidyfault.max_nodes", 2e7)` rows (about 0.5 GB), and when the tree has more than `getOption("tidyfault.max_sets", 2e7)` minimal cut sets to list; its message gives their number. `count_cutsets()` counts them without listing them.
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
#' # Name a method; "auto" would choose by itself
#' concentrate(gates, method = "bdd")
#'
#' # A voting gate: the system fails when at least 2 of its 3 pumps fail
#' tibble(
#'   gate = c("System fails", "Pumps"),
#'   type = c("top", "vote"),
#'   class = c("top", "gate"),
#'   k = c(NA, 2),
#'   items = list("Pumps", c("P1", "P2", "P3"))) %>%
#'   concentrate()
#'
#' # Summarize them
#' formula <- gates %>%
#'    equate() %>%
#'    formulate()
#' gates %>%
#'    concentrate() %>%
#'    tabulate(formula = formula)
concentrate = function(data, method = c("auto", "bottomup", "bdd", "mocus_rcpp", "mocus_r", "mocus_original"),
                       max_order = NULL){
  method = match.arg(method)
  if (!is.null(max_order) &&
      !(is.numeric(max_order) && length(max_order) == 1L && is.finite(max_order) &&
        max_order >= 1 && max_order == round(max_order))) {
    stop("`max_order` must be one whole number, 1 or more, or NULL for no limit.", call. = FALSE)
  }

  # Every method reads AND and OR gates only
  data = as_and_or(data)
  constant = attr(data, "constant")
  if (!is.null(constant)) {
    inform_constant(constant)
    return(character(0))
  }

  if (method == "auto") {
    cuts = cutsets_auto(data, max_order)
  } else if (method == "bottomup") {
    cuts = cutsets_bottomup(data, max_order = max_order)
  } else if (method == "bdd") {
    if (isFALSE(attr(data, "coherent"))) {
      stop("concentrate(method = \"bdd\") reads trees without NOT or XOR gates. ",
           "Use method = \"auto\" or \"bottomup\".", call. = FALSE)
    }
    cuts = cutsets_dd(data, max_order = max_order)
  } else if (method == "mocus_rcpp") {
    out = mocus_rcpp_ids(data)
    cuts = absorb_ids(unlist(out$raw, use.names = FALSE), lengths(out$raw), out$tokens)
  } else {
    cuts = absorb_cutsets(mocus(data, method = method))
  }
  if (!is.null(max_order) && !method %in% c("auto", "bottomup", "bdd")) {
    cuts = cuts[lengths(strsplit(cuts, "*", fixed = TRUE)) <= max_order]
  }

  if (!isFALSE(attr(data, "coherent"))) {
    return(cuts)
  }
  cuts = drop_contradictions(cuts)
  if (length(cuts) == 0L && is.null(max_order)) {
    inform_constant(FALSE)
  } else {
    rlang::inform(paste0(
      "This tree has NOT or XOR gates, so its cut sets may hold negated events: ",
      "`!A` means that A does not happen. The top event happens exactly when one ",
      "of the tree's cut sets does, but a shorter list may exist."))
  }
  cuts
}

# The bottom-up search, with the decision diagram when one gate passes the
# budget. NOT and XOR trees stay on the bottom-up search.
cutsets_auto = function(data, max_order) {
  if (isFALSE(attr(data, "coherent"))) {
    return(cutsets_bottomup(data, max_order = max_order))
  }
  budget = min(getOption("tidyfault.switch_sets", 1e5), getOption("tidyfault.max_sets", 2e7))
  tryCatch(
    cutsets_bottomup(data, max_order = max_order, max_sets = budget),
    tidyfault_too_many_sets = function(e) {
      inform_switch(paste0(
        "This tree is too large for the default method (a gate passed ",
        format(budget, big.mark = ",", scientific = FALSE),
        " candidate cut sets), so the minimal cut sets were found with a binary ",
        "decision diagram. The list is the same. Choose with `method`."))
      cutsets_dd(data, max_order = max_order)
    })
}

inform_constant = function(constant) {
  rlang::inform(paste0(
    "The top event ", if (constant) "always happens" else "can never happen",
    ", whatever the basic events do, so there are no cut sets to list."))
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
