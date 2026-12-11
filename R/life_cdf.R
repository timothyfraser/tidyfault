# Probability of failing by `time` for one basic event that is not exponential.
#   dist: one of "weibull", "gamma", "lognormal", "normal".
#   time: finite times >= 0.
#   a: rate factors, finite and above 0 (life_prob() handles a factor of 0). A
#     factor multiplies a rate and divides a life; `time` is never changed.
#   p1, p2: the event's parameters, as in an event table.
# `time`, `a` and `p1` have one common length or length 1; `p2` is one number.
# Returns a plain double vector of that common length, in [0, 1]. It is called
# once per event and block of rows, so it must not warn.
life_cdf = function(dist, time, a, p1, p2) {
  p = switch(
    dist,
    weibull = stats::pweibull(time, shape = p2, scale = p1 / a),
    gamma = stats::pgamma(time, shape = p2, rate = a * p1),
    lognormal = stats::plnorm(time, meanlog = log(p1) - log(a), sdlog = p2),
    normal = stats::pnorm(time, mean = p1 / a, sd = p2 / a),
    stop("The \"", dist, "\" distribution is not available.", call. = FALSE)
  )
  # Keep the common length even when only `time`, `a` or `p1` is longer.
  n = max(length(time), length(a), length(p1))
  if (length(p) < n) p = rep_len(p, n)
  as.numeric(p)
}

# Warnings about the parameters of an event table, given once per call: it runs
# once, when event_spec() has read the table.
#   events, dist, p1, p2: the four vectors from read_event_table().
# Returns NULL, invisibly.
check_life = function(events, dist, p1, p2) {
  low = !is.na(dist) & dist == "normal" & !is.na(p1) & !is.na(p2) & p1 / p2 < 3
  if (any(low)) {
    warning(
      "Normal life distribution with mean / sd below 3 for ",
      paste(events[low], collapse = ", "),
      ": more than 0.13% of the distribution lies before time zero.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
