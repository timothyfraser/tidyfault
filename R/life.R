# Probability that one basic event has failed by `time`.
#   dist: the event's life distribution, one name.
#   time, p1, mult, K: one common length, or recycled to it. `mult` is a what-if
#     multiplier (or 1 - cut) and `K` an uncertainty draw. Their product is the
#     rate factor: it multiplies a rate and divides a life.
#   p2: the second parameter, one number (not used for the exponential).
# Returns a plain double vector.
life_prob = function(dist, time, p1, p2 = NA_real_, mult = 1, K = 1) {
  # This order of multiplication keeps seeded results the same to the last bit.
  if (dist == "exponential") return(stats::pexp(q = time, rate = K * (p1 * mult)))
  a = K * mult
  never = a == 0   # a factor of 0: the event never fails
  a[never] = 1
  p = life_cdf(dist, time, a, p1, p2)
  if (any(never)) p[rep_len(never, length(p))] = 0
  p
}
