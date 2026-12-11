#' Simulate the top event, draw by draw
#'
#' Returns the simulated draws behind \code{\link{quantify_ci}}, one row per
#' draw, scenario and time. Each draw is one plausible set of failure rates or
#' lives. By default you get the exact probability of the top event for that
#' draw; with \code{binomial = TRUE}, each draw is one simulated system that has
#' failed by each time or has not.
#'
#' @inheritParams quantify_ci
#' @param time (Required) One or more non-negative times, in the units of
#'   \code{data}. Every simulated probability comes from an event's parameters
#'   and a time, so there is no default. (Wide \code{data} with its own
#'   \code{time} column needs no \code{time}.)
#' @param n (Optional) The number of draws per scenario and time. Default
#'   \code{1000}.
#' @param binomial (Optional) \code{FALSE} (default) returns the exact top-event
#'   probability of each draw. \code{TRUE} simulates one system per draw: every
#'   basic event has failed by each time or has not (one random number per
#'   event, used at every time, so a failed event stays failed), and the tree
#'   says whether the top event has happened. Count the systems; do not take
#'   percentiles of \code{top}.
#' @param keep_events (Optional) With \code{binomial = TRUE}, also return one
#'   0/1 column per basic event. Default \code{FALSE}, to save memory.
#'
#' @return A tibble with \code{n} rows per scenario and time, in that order:
#'   \code{scenario}, if \code{data} has it; \code{time}; \code{sim}, the draw,
#'   \code{1} to \code{n}; then \code{p_top}, the probability of the top event
#'   for that draw, or, with \code{binomial = TRUE}, \code{top}, \code{TRUE} when
#'   the top event has happened by \code{time}, followed by the basic events if
#'   \code{keep_events = TRUE}.
#'
#' @details The same \code{sim} uses the same random numbers in every scenario
#'   and at every time, so draws can be compared across rows. The three layers of
#'   uncertainty are described in \code{\link{quantify_ci}}.
#'
#'   With \code{binomial = TRUE}, each \code{sim} is one simulated system.
#'   Each basic event has failed by the time or has not. One random number per
#'   event is used at every time, so an event that has failed stays failed; this
#'   is the same as giving each event a failure time and asking whether it is
#'   below \code{time}. The same system is also used in every scenario. To
#'   estimate a probability, count the systems (take the mean of \code{top});
#'   never take percentiles of \code{top}, which is only TRUE or FALSE.
#'
#'   Counting cannot see rare events: for a top-event probability of one in a
#'   million, two good digits need about 100 million systems. The exact
#'   probability, \code{binomial = FALSE}, has no such limit.
#'
#'   Draws are evaluated in blocks of \code{getOption("tidyfault.chunk_rows",
#'   1e5)} rows, so memory does not grow with \code{n}. With
#'   \code{binomial = TRUE}, when \code{n} times the number of basic events
#'   would take more than \code{getOption("tidyfault.draw_bytes", 256e6)} bytes
#'   as whole matrices, the draws are made one event at a time, keeping one byte
#'   per system and event. The results and the random state are the same either
#'   way. This needs R's default normal generator
#'   (\code{RNGkind(normal.kind = "Inversion")}).
#'
#' @seealso \code{\link{quantify_ci}} for the median and interval of the draws.
#'
#' @keywords fault tree uncertainty simulation
#' @importFrom stats rnorm runif
#' @export
#' @examples
#' library(dplyr)
#' library(tidyr)
#' library(tidyfault)
#'
#' f <- curate(nodes = it_security_nodes, edges = it_security_edges) %>%
#'   equate() %>%
#'   formulate()
#'
#' # One row of failure rates (events per hour), one column per basic event
#' rates <- it_security_outcomes_rates %>%
#'   select(event, lambda) %>%
#'   pivot_wider(names_from = event, values_from = lambda)
#'
#' # 200 plausible values of the chance that data leaks within one year
#' quantify_sim(f, rates, time = 8760, n = 200, seed = 1)
#'
#' # One simulated system per sim: has the top event happened by each year?
#' sims <- quantify_sim(f, rates, time = 8760 * 0:10, n = 2000, seed = 1,
#'                      binomial = TRUE)
#'
#' # 1. The share of systems failed by each year, with its standard error,
#' #    next to the exact probability (no uncertainty, cv = 0)
#' exact <- quantify_ci(f, rates, time = 8760 * 0:10, n = 1, cv = 0) %>%
#'   select(time, p_top)
#' sims %>%
#'   group_by(time) %>%
#'   summarise(n = n(), p = mean(top), se = sqrt(p * (1 - p) / n)) %>%
#'   left_join(exact, by = "time")
#'
#' # 2. The first time the top event has happened in each system
#' sims %>%
#'   filter(top) %>%
#'   group_by(sim) %>%
#'   summarise(first = min(time))
#'
#' # 3. Failures per group of 100 systems, at five years
#' sims %>%
#'   filter(time == 8760 * 5) %>%
#'   group_by(group = (sim - 1) %/% 100 + 1) %>%
#'   summarise(failures = sum(top))
quantify_sim = function(f, data, time, n = 1000, cv = 0.2, seed = NULL,
                        binomial = FALSE, keep_events = FALSE) {
  if (missing(time)) time = NULL
  if (is.null(time) && (is_event_table(data) || !("time" %in% names(data))))
    stop("quantify_sim() needs `time`: one or more times, in the units of `data`.",
         call. = FALSE)
  spec = event_spec(f, data, time)
  check_ci_args(n = n, cv = cv, seed = seed)
  if (!is.logical(binomial) || length(binomial) != 1 || is.na(binomial))
    stop("`binomial` must be TRUE or FALSE.", call. = FALSE)
  if (!is.logical(keep_events) || length(keep_events) != 1 || is.na(keep_events))
    stop("`keep_events` must be TRUE or FALSE.", call. = FALSE)
  if (keep_events && !binomial)
    stop("`keep_events = TRUE` needs `binomial = TRUE`.", call. = FALSE)
  run_draws(f, spec, n = n, cv = cv, seed = seed, binomial = binomial,
            keep_events = keep_events)
}
