# What the NOT, XOR and voting gates mean inside a function from formulate(),
# whose environment is this namespace. An input of 1 or more is a failure, as for
# `*` and `+`. Vectorised; a missing input gives a missing result.
not = function(x) as.numeric(x < 1)

xor = function(a, b) as.numeric((a >= 1) != (b >= 1))

vote = function(k, ...) {
  failed = Reduce(`+`, lapply(list(...), function(x) x >= 1))
  as.numeric(failed >= k)
}

# The same gates on TRUE/FALSE, for evaluating the body of a function from
# formulate() without counting: `+` and `*` below are the arithmetic ones,
# because this file is in the namespace.
not_lgl = function(x) !x

xor_lgl = function(a, b) a != b

vote_lgl = function(k, ...) {
  Reduce(`+`, lapply(list(...), as.integer)) >= k
}

# Evaluate the body of `f` with `+` as or, `*` as and, on a list of logical
# inputs. House events are the constants 0 and 1.
eval_logical = function(f, args) {
  ops = new.env(parent = asNamespace("tidyfault"))
  ops$`+` = function(e1, e2) e1 | e2
  ops$`*` = function(e1, e2) e1 & e2
  ops$not = not_lgl
  ops$xor = xor_lgl
  ops$vote = vote_lgl
  env = list2env(args, parent = ops)
  eval(body(f), env)
}

is_formulate_function = function(f) {
  identical(environment(f), asNamespace("tidyfault"))
}
