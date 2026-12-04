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
  stop("The \"", dist, "\" distribution is not available yet.", call. = FALSE)
}

# Warnings about the parameters of an event table, given once per call: it runs
# once, when event_spec() has read the table.
#   events, dist, p1, p2: the four vectors from read_event_table().
# Returns NULL, invisibly.
check_life = function(events, dist, p1, p2) {
  invisible(NULL)
}
