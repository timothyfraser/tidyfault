#' Uncertainty interval for the top-event probability
#'
#' Puts an uncertainty interval around the probability of the top event. We
#' rarely know a failure rate exactly, so \code{quantify_ci()} draws \code{n}
#' plausible versions of each basic event's failure rate (or life), evaluates
#' the top event for every draw, and reports the median and the central
#' \code{level} interval. It is the uncertainty engine behind
#' \code{quantify_if(ci = TRUE)} and \code{quantify_when(ci = TRUE)}.
#'
#' @param f (Required) Function from \code{formulate()}, with one argument per
#'   basic event.
#' @param data (Required) One or more rows of values, one column per basic
#'   event of \code{f}: a data frame or tibble, or a named numeric vector for a
#'   single row. With \code{time} (or a \code{time} column), the values are
#'   failure rates (events per hour, by default); without it, they are failure
#'   probabilities. An optional \code{scenario} column and an optional
#'   \code{time} column pass through to the result; other extra columns are
#'   ignored. Or an event table, one row per basic event, with columns
#'   \code{event}, \code{dist}, \code{p1} and \code{p2}. \code{dist} is the
#'   event's life distribution and \code{p1}, \code{p2} are its parameters
#'   (table below). Give the numbers in the units of \code{time}; the package
#'   converts nothing. An event table needs \code{time}.
#' @param n (Optional) The number of draws (simulated worlds) per row. Default
#'   \code{1000}.
#' @param cv (Optional) How uncertain the numbers are, as a coefficient of
#'   variation. Each draw multiplies every event's failure rate (or divides its
#'   life) by a factor from a Normal with mean 1 and standard deviation
#'   \code{cv}. The default, \code{0.2}, is a cautious band of plus or minus 20\%
#'   for when you do not know how good your numbers are; it is an assumption,
#'   not an interval taken from data. Use \code{0} for no uncertainty. Above
#'   about 1/3 the Normal starts to draw negative rates, which are set to zero.
#' @param time (Optional) One or more non-negative times, in the same unit as
#'   the rates or lives (hours, the reliability-engineering convention; 8,760
#'   hours is one year). Every basic event shares the same \code{time}. If
#'   given, \code{data} holds failure rates (or is an event table), every row is
#'   evaluated at every time, and each event's parameters give its probability
#'   of failing by that time. Leave it \code{NULL} when \code{data} already has
#'   a \code{time} column (per-row times), or when \code{data} holds
#'   probabilities (deprecated). An event table always needs \code{time}.
#' @param level (Optional) The coverage of the interval, in \code{(0, 1)}.
#'   Default \code{0.90}: \code{lower} and \code{upper} are the 5th and 95th
#'   percentiles of the draws.
#' @param seed (Optional) A single number passed to \code{set.seed()} before
#'   drawing, as in \code{\link{simulate}}, so the draws are reproducible.
#'   Default \code{NULL} uses the current random stream.
#' @param draws (Optional) \code{FALSE} (default) returns one summary row per
#'   input row (and time). \code{TRUE} returns every draw instead.
#'
#' @return A tibble. With \code{draws = FALSE}, one row per row of \code{data}
#'   (times each value of \code{time}, if given), in that order, with columns:
#'   \itemize{
#'     \item \code{scenario}: if \code{data} has it (a factor stays a factor).
#'     \item \code{time}: when the values are rates.
#'     \item \code{p_top}: the median probability of the top event across the
#'       draws.
#'     \item \code{lower}, \code{upper}: the central \code{level} interval of
#'       the draws (\code{quantile()}, type 7).
#'   }
#'   With \code{draws = TRUE}, \code{n} rows per input row: \code{scenario}
#'   and \code{time} as above, \code{sim} (the draw, \code{1} to \code{n}) and
#'   \code{p_top} for that draw.
#'
#' @details \strong{Three layers.} Layer 1, optional: the numbers are
#'   uncertain (\code{cv}). Layer 2, always: each event's parameters give its
#'   probability of having failed by \code{time}. Layer 3, optional, in
#'   \code{\link{quantify_sim}}: each event has failed by that time or has not.
#'
#'   \strong{Distributions.} In an event table, \code{dist} is one of:
#'   \tabular{llll}{
#'     \code{dist} \tab \code{p1} \tab \code{p2} \tab Probability of failing by \code{t} \cr
#'     \code{"exponential"} \tab lambda, the failure rate \tab not used \tab \code{pexp(t, rate = p1)} \cr
#'     \code{"weibull"} \tab c, the characteristic life \tab m, the shape \tab \code{pweibull(t, shape = p2, scale = p1)} \cr
#'     \code{"gamma"} \tab lambda, the rate \tab k, the shape \tab \code{pgamma(t, shape = p2, rate = p1)} \cr
#'     \code{"lognormal"} \tab t50, the median life \tab sigma \tab \code{plnorm(t, meanlog = log(p1), sdlog = p2)} \cr
#'     \code{"normal"} \tab mu, the mean life \tab sigma, the standard deviation \tab \code{pnorm(t, mean = p1, sd = p2)}
#'   }
#'   These are R's own distribution functions with the parameters as the
#'   reliability literature writes them. If you have a mean life (MTTF)
#'   instead: exponential lambda = 1 / MTTF; Weibull c = MTTF / gamma(1 + 1/m);
#'   gamma lambda = k / MTTF; lognormal t50 = MTTF * exp(-sigma^2 / 2); normal
#'   mu = MTTF.
#'
#'   \strong{The rate factor.} A what-if multiplier, a cut and an uncertainty
#'   draw are all one number, a factor that makes the event fail that many times
#'   as fast: it multiplies a rate and divides a life. Time is never changed. For
#'   an exponential event this is exactly the rate times the factor; for a
#'   Weibull, lognormal or normal event the life is divided by it. A factor of 0
#'   means the event never fails.
#'
#'   For each basic event and each draw, \code{quantify_ci()} draws one
#'   standard Normal value \code{z} and forms the noise factor
#'   \code{max(1 + cv * z, 0)}, the rate factor of layer 1. Drawn probabilities
#'   (data with no \code{time}) are capped at 1.
#'
#'   \strong{Common random numbers.} The noise factors are drawn \emph{once},
#'   an \code{n} by events matrix, and every row of \code{data} (every
#'   scenario, every time) reuses them: draw 5 of "Fix A" and draw 5 of
#'   "Neither" share one noise factor per event. Each row still gets the right
#'   spread, but the differences between rows come only from the rows
#'   themselves, not from different random draws, which makes comparisons much
#'   sharper for the same \code{n}.
#'
#'   The noise is drawn event by event (all \code{n} draws for the first event,
#'   then the next), in the order of the rows of an event table or the columns
#'   of \code{data}, so the same seed and the same \code{data} give the same
#'   draws. Large runs are evaluated in blocks of rows, which changes memory use
#'   but never the numbers.
#'
#'   \strong{Limits.} The default \code{cv} is an assumption, not something
#'   estimated from data. Each event's uncertainty is drawn separately, so
#'   errors in two events are never correlated. Events fail independently of
#'   each other. Only the first parameter of an event (\code{p1}) is uncertain;
#'   \code{p2}, such as a Weibull shape, is taken as known.
#'
#' @seealso \code{\link{quantify_sim}} for the draws themselves,
#'   \code{\link{quantify_when}} for scenarios over time,
#'   \code{\link{quantify_if}} for one-at-a-time cuts,
#'   \code{\link{quantify}} for the top event probability.
#'
#' @keywords fault tree uncertainty simulation
#' @importFrom methods formalArgs
#' @importFrom stats median pexp quantile rnorm
#' @importFrom tibble as_tibble tibble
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
#' # The chance that data leaks within one year (8,760 hours), with a 90%
#' # interval from 1,000 plausible sets of failure rates, each +/- 20%
#' quantify_ci(f, rates, time = 8760, seed = 1)
#'
#' # The same draws at three horizons: one, two and five years
#' quantify_ci(f, rates, time = c(1, 2, 5) * 8760, seed = 1)
#'
#' # Every draw, for a histogram of the risk
#' quantify_ci(f, rates, time = 8760, n = 200, seed = 1, draws = TRUE)
quantify_ci = function(f, data, n = 1000, cv = 0.2, time = NULL, level = 0.90,
                       seed = NULL, draws = FALSE) {
  spec = event_spec(f, data, time)
  check_ci_args(n = n, cv = cv, level = level, seed = seed)
  if (!is.logical(draws) || length(draws) != 1 || is.na(draws))
    stop("`draws` must be TRUE or FALSE.", call. = FALSE)
  run_draws(f, spec, n = n, cv = cv, seed = seed, summarise = !draws, level = level)
}
