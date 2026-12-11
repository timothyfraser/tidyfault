#' Rank basic events by how much they matter to the top event
#'
#' An importance measure answers "which component matters most?" Each measure
#' answers it in a different sense: which event the top event is most sensitive
#' to, which carries most of the risk, which would do the most harm if it
#' failed for certain, or which would help most if it never failed. For each
#' basic event, `quantify_importance()` computes five measures from three
#' top-event probabilities: `P`, the probability as things stand; `P1`, the
#' probability if that event were certain to fail; and `P0`, the probability if
#' it could never fail. `p` is the event's own probability.
#'
#' | Column | In one sentence | Formula |
#' |---|---|---|
#' | `birnbaum` | How far the top event's probability swings between this event failing for certain and never failing. | `P1 - P0` |
#' | `criticality` | Birnbaum importance weighted by how likely this event is to fail, as a share of the risk. | `(P1 - P0) * p / P` |
#' | `fussell_vesely` | The share of the risk that disappears if this event could never fail. | `(P - P0) / P` |
#' | `raw` | Risk achievement worth: how many times larger the risk becomes if this event is certain to fail. | `P1 / P` |
#' | `rrw` | Risk reduction worth: how many times smaller the risk becomes if this event can never fail. | `P / P0` |
#'
#' Use `birnbaum` to find where the system is most sensitive, whatever the
#' event's own reliability. Use `criticality` or `fussell_vesely` to decide where
#' to spend effort on the risk as it is: they favor events that both matter to
#' the tree and fail often. Use `raw` to find the events whose failure would be
#' worst (what must be protected), and `rrw` to find those whose removal would
#' help most (what is worth fixing). A ratio whose denominator is zero is `NA`,
#' with no warning.
#'
#' This differs from [quantify_if()]. `quantify_if()` asks what happens if you
#' improve an event by a given share, and reports the new top-event probability.
#' `quantify_importance()` asks how much each event matters at the extremes
#' (certain and impossible), with no change to propose, so its measures do not
#' depend on any particular fix.
#'
#' @param f A function from [formulate()].
#' @param data One row of failure rates (one column per basic event) with
#'   `time`, or one row of probabilities (and no `time`); or an event table
#'   with columns `event`, `dist`, `p1` and `p2`, which needs `time`.
#' @param time A single positive number, the time at which to evaluate the
#'   events, in the units of the rates (hours, by default). `NULL` when `data`
#'   holds probabilities, or has its own `time` column.
#' @param events Character vector of the basic events to rank. The default,
#'   `NULL`, ranks all of them.
#' @param ci If `TRUE`, add `<measure>_lower` and `<measure>_upper` columns:
#'   an interval from uncertain rates. Needs `time`, because the uncertainty is
#'   on rates and lives.
#' @param n Number of draws when `ci = TRUE`.
#' @param cv Coefficient of variation of the rate multiplier when `ci = TRUE`
#'   (0.2 means +/- 20%).
#' @param level Coverage of the interval when `ci = TRUE` (0.90 gives the 5th to
#'   95th percentiles).
#' @param seed Optional random seed for `ci = TRUE`.
#'
#' @return A tibble with one row per event, sorted by `birnbaum`, largest first
#'   (ties by event name): `event`, `p`, `birnbaum`, `criticality`,
#'   `fussell_vesely`, `raw`, `rrw`, and with `ci = TRUE` a `_lower` and an
#'   `_upper` column for each measure. The measures are at the point estimate;
#'   the interval comes from the draws.
#'
#' @seealso [quantify_if()] to test a proposed improvement.
#' @export
#' @examples
#' library(dplyr)
#' library(tidyr)
#'
#' f = curate(nodes = it_security_nodes, edges = it_security_edges) %>%
#'   equate() %>%
#'   formulate()
#' rates = it_security_outcomes_rates %>%
#'   select(event, lambda) %>%
#'   pivot_wider(names_from = event, values_from = lambda)
#'
#' # Which basic events matter most to a data leak within one year (8,760 hours)?
#' quantify_importance(f, rates, time = 8760)
#'
#' # The same, with 90% uncertainty intervals (each rate +/- 20%)
#' quantify_importance(f, rates, time = 8760, ci = TRUE, n = 200, seed = 1)
#'
#' # Only two events, from probabilities
#' quantify_importance(f, it_security_probs, events = c("MN", "PO"))
quantify_importance = function(f, data, time = NULL, events = NULL, ci = FALSE,
                               n = 1000, cv = 0.2, level = 0.90, seed = NULL) {
  if (!is.null(time) &&
      (!is.numeric(time) || length(time) != 1 || !is.finite(time) || time <= 0))
    stop("`time` must be a single positive number, or NULL when `data` holds probabilities.",
         call. = FALSE)
  if (!is.logical(ci) || length(ci) != 1 || is.na(ci))
    stop("`ci` must be TRUE or FALSE.", call. = FALSE)

  spec = event_spec(f, data, time)
  if (length(spec$row) != 1)
    stop("`data` must have exactly one row, evaluated at one `time`; it gives ",
         length(spec$row), ". Give quantify_importance() one row of values.", call. = FALSE)
  if (ci && spec$kind != "rate")
    stop("`ci = TRUE` needs `time`: the uncertainty is on failure rates and lives, ",
         "not on probabilities. Give rates and a `time`, or an event table.", call. = FALSE)

  if (is.null(events)) {
    events = spec$events
  } else {
    if (!is.character(events) || length(events) == 0 || anyNA(events))
      stop("`events` must be a character vector of basic event names, or NULL for all of them.",
           call. = FALSE)
    unknown = setdiff(events, spec$events)
    if (length(unknown) > 0)
      stop("`events` names events that are not basic events of `f`: ",
           paste(unknown, collapse = ", "), ". Choose from: ",
           paste(spec$events, collapse = ", "), ".", call. = FALSE)
    if (anyDuplicated(events))
      stop("`events` must not repeat an event: ",
           paste(unique(events[duplicated(events)]), collapse = ", "), ".", call. = FALSE)
  }
  cols = match(events, spec$events)

  point_P = cell_probs(spec, 1L, matrix(1, nrow = 1, ncol = length(spec$events)))
  point = importance_measures(f, point_P, cols)
  out = tibble::tibble(event = events, p = unname(point_P[1, cols]))
  for (m in measure_names) out[[m]] = point[[m]][1, ]

  if (ci) {
    check_ci_args(n = n, cv = cv, level = level, seed = seed)
    n = as.integer(n)
    k = length(spec$events)
    if (!is.null(seed)) set.seed(seed)
    z = matrix(stats::rnorm(n * k), nrow = n, ncol = k)
    K = pmax(1 + cv * z, 0)
    drawn = importance_measures(f, cell_probs(spec, 1L, K), cols)
    probs = round(c((1 - level) / 2, (1 + level) / 2), 12)
    for (m in measure_names) {
      q = apply(drawn[[m]], 2, function(x) {
        if (all(is.na(x))) return(c(NA_real_, NA_real_))
        stats::quantile(x, probs = probs, na.rm = TRUE, names = FALSE)
      })
      out[[paste0(m, "_lower")]] = q[1, ]
      out[[paste0(m, "_upper")]] = q[2, ]
    }
  }
  # Ten digits, so that exact ties are not ordered by rounding in the last one
  out[order(-signif(out$birnbaum, 10), out$event, method = "radix"), , drop = FALSE]
}

measure_names = c("birnbaum", "criticality", "fussell_vesely", "raw", "rrw")

# The five measures for each row of P (one row of basic-event probabilities per
# draw), for the events in columns `cols` of P: one rows x length(cols) matrix
# per measure. Each row becomes 2 * length(cols) + 1 conditions (as is, each
# event certain, each event impossible), evaluated in blocks of rows so the
# stack stays near tidyfault.chunk_rows.
importance_measures = function(f, P, cols) {
  n = nrow(P)
  m = length(cols)
  conditions = 2 * m + 1
  per = max(1, floor(getOption("tidyfault.chunk_rows", 1e5) / conditions))
  out = rep(list(matrix(NA_real_, nrow = n, ncol = m)), length(measure_names))
  names(out) = measure_names

  method = "auto"
  for (first in seq(1, n, by = per)) {
    idx = first:min(first + per - 1, n)
    b = length(idx)
    stack = P[rep(idx, times = conditions), , drop = FALSE]
    for (i in seq_len(m)) {
      stack[b * i + seq_len(b), cols[i]] = 1
      stack[b * (m + i) + seq_len(b), cols[i]] = 0
    }
    r = noting_switch(quantify(f = f, newdata = stack, prob = TRUE, method = method))
    if (r$switched) method = "bdd"
    pm = matrix(r$value, nrow = b)
    base = pm[, 1]
    p1 = pm[, 1 + seq_len(m), drop = FALSE]
    p0 = pm[, 1 + m + seq_len(m), drop = FALSE]
    out$birnbaum[idx, ] = p1 - p0
    out$criticality[idx, ] = safe_ratio((p1 - p0) * P[idx, cols, drop = FALSE], base)
    out$fussell_vesely[idx, ] = safe_ratio(base - p0, base)
    out$raw[idx, ] = safe_ratio(p1, base)
    out$rrw[idx, ] = safe_ratio(matrix(base, nrow = b, ncol = m), p0)
  }
  out
}

# num / den, NA where den is zero; den is one value per row, or a matrix.
safe_ratio = function(num, den) {
  den = matrix(den, nrow = nrow(num), ncol = ncol(num))
  ifelse(den == 0, NA_real_, num / den)
}
