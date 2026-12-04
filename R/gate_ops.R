# What the NOT, XOR and voting gates mean inside a function from formulate(),
# whose environment is this namespace. An input of 1 or more is a failure, as for
# `*` and `+`. Vectorised; a missing input gives a missing result.
not = function(x) as.numeric(x < 1)

xor = function(a, b) as.numeric((a >= 1) != (b >= 1))

vote = function(k, ...) {
  failed = Reduce(`+`, lapply(list(...), function(x) x >= 1))
  as.numeric(failed >= k)
}
