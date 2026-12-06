#' Top-event probability in one vectorized pass
#'
#' Computes the exact top-event failure probability, the same value as
#' \code{quantify_prob()}, for one or many scenarios at once.
#'
#' @details When \code{truth_table} is \code{NULL} and \code{f} comes from
#'   \code{formulate()}, the probability is computed from the tree's formula
#'   itself, on whole columns of probabilities: an AND gate multiplies its
#'   inputs' probabilities, an OR gate is one minus the product of their
#'   complements, and NOT, XOR and voting gates have their own rules. That is
#'   exact when no basic event appears twice. When a basic
#'   event appears more than once, the formula is split on it: the probability
#'   is \code{p} times the probability with that event failed plus \code{1 - p}
#'   times the probability with it working, and each half is simplified and
#'   computed the same way. No truth table is built, so trees with hundreds of
#'   basic events take a fraction of a second. If the formula is not one that
#'   \code{formulate()} writes, or a \code{truth_table} is supplied, the
#'   failing rows of the truth table are summed in compiled code instead. A tree
#'   with so many repeated events that more than 2,000,000 splits are needed falls
#'   back to the truth table when it has 20 basic events or fewer, and stops with
#'   an error otherwise.
#'
#' @param f (Required) Function outputted by \code{formulate()}, with one argument
#'   per basic event.
#' @param newdata (Required) Failure probabilities in \code{[0, 1]}. Can be a
#'   single vector/list, or a data frame/matrix with one row per scenario.
#' @param truth_table (Optional) Data frame with one column per basic event and
#'   an \code{outcome} column. If \code{NULL}, computed via \code{calculate(f)}.
#' @param method (Optional) How the exact probability is found. \code{"auto"}
#'   (default) uses pivotal decomposition, and switches to a binary decision
#'   diagram, with one message, when the tree needs more than
#'   \code{getOption("tidyfault.switch_splits", 5000)} splits or its equation
#'   is in compact form. \code{"pivotal"} always uses pivotal decomposition and
#'   stops at \code{tidyfault.max_splits} splits. \code{"bdd"} always uses a
#'   binary decision diagram, limited by \code{tidyfault.max_nodes} rows. The
#'   answer is the same by every method.
#'
#' @return Numeric vector of top-event failure probabilities (length 1 for a
#'   single scenario).
#'
#' @examples
#' data(db_nodes, db_edges, db_outcomes_prob, package = "tidyfault")
#' f <- formulate(equate(curate(db_nodes, db_edges)))
#'
#' # One named probability per basic event, in the order f expects
#' probs <- stats::setNames(db_outcomes_prob$probability, db_outcomes_prob$event)
#' quantify_prob_fast(f, probs[methods::formalArgs(f)])
#' quantify_prob_fast(f, probs[methods::formalArgs(f)], method = "bdd")
#'
#' @keywords fault tree probability quantification
#' @importFrom methods formalArgs
#' @export
quantify_prob_fast = function(f, newdata, truth_table = NULL,
                              method = c("auto", "pivotal", "bdd")) {

  method = match.arg(method)

  if (!exists("quantify_prob_cpp_impl", mode = "function")) {
    stop(
      "quantify_prob_cpp_impl() is not available. ",
      "Reinstall tidyfault so compiled Rcpp routines are registered."
    )
  }

  fargs = formalArgs(f)
  multi = (is.matrix(newdata) || is.data.frame(newdata)) && nrow(newdata) > 1L

  if (!multi) {
    if (is.list(newdata) && !is.data.frame(newdata))
      newdata = unlist(newdata)
    if (is.matrix(newdata) || is.data.frame(newdata)) {
      nms = colnames(newdata)
      if (!is.null(nms) && all(fargs %in% nms))
        newdata = setNames(as.numeric(newdata[1L, fargs, drop = FALSE]), fargs)
      else
        newdata = setNames(as.numeric(newdata[1L, ]), fargs)
    }
    nms = names(newdata)
    if (is.null(nms) || all(nms == "", na.rm = TRUE)) {
      newdata = as.numeric(newdata)
      if (length(newdata) != length(fargs))
        stop("newdata length must match number of basic events (", length(fargs), ").")
      names(newdata) = fargs
    } else {
      newdata = setNames(as.numeric(newdata), nms)
      missing_events = setdiff(fargs, names(newdata))
      if (length(missing_events) > 0L)
        stop("newdata must contain values for all basic events. Missing: ",
             paste(missing_events, collapse = ", "))
    }
    if (any(newdata < 0 | newdata > 1, na.rm = TRUE))
      warning("Some newdata values are outside [0, 1]; result may not be a valid probability.")

    P = matrix(as.numeric(newdata[fargs]), nrow = 1L, ncol = length(fargs))
  } else {
    if (is.data.frame(newdata)) {
      missing_events = setdiff(fargs, colnames(newdata))
      if (length(missing_events) > 0L)
        stop("newdata must contain columns for all basic events. Missing: ",
             paste(missing_events, collapse = ", "))
      P = as.matrix(newdata[, fargs, drop = FALSE])
    } else {
      if (is.null(colnames(newdata)) || !all(fargs %in% colnames(newdata)))
        stop("newdata matrix must have column names matching basic events: ",
             paste(fargs, collapse = ", "))
      P = if (identical(colnames(newdata), fargs)) newdata else newdata[, fargs, drop = FALSE]
    }
    if (!(is.matrix(P) && is.double(P)))
      P = matrix(as.numeric(P), nrow = nrow(P), ncol = ncol(P))
    if (any(P < 0 | P > 1, na.rm = TRUE))
      warning("Some newdata values are outside [0, 1]; results may not be valid probabilities.")
  }

  if (is.null(truth_table)) {
    direct = prob_by_method(f, P, method, length(fargs))
    if (!is.null(direct))
      return(if (multi) direct else direct[[1L]])
    truth_table = calculate(f)
  }

  event_cols_tt = setdiff(colnames(truth_table), "outcome")
  if (!all(fargs %in% event_cols_tt))
    stop("truth_table must contain columns for each basic event and 'outcome'.")

  TT = truth_table[, fargs, drop = FALSE]
  TT = matrix(as.integer(as.matrix(TT)), nrow = nrow(TT), ncol = ncol(TT))
  failure_rows = truth_table$outcome >= 1L

  probs = quantify_prob_cpp_impl(
    probs = P,
    truth_events = TT,
    failure_rows = failure_rows
  )

  if (multi) probs else as.numeric(probs[[1L]])
}
