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

# The environment that gives `+` and `*` their logical meaning, and the gates
# theirs, for evaluating the body of a function from formulate().
logical_ops = function() {
  ops = new.env(parent = asNamespace("tidyfault"))
  ops$`+` = function(e1, e2) e1 | e2
  ops$`*` = function(e1, e2) e1 & e2
  ops$not = not_lgl
  ops$xor = xor_lgl
  ops$vote = vote_lgl
  ops
}

# Evaluate the body of `f` with `+` as or, `*` as and, on a list of logical
# inputs. House events are the constants 0 and 1. eval() is fast but recurses
# once per gate, so a chain of hundreds of gates can overrun the C stack and
# fail. Then the same body is walked by eval_logical_walk(), which is slower but
# needs no C stack. The walk gets a fresh environment, because the failed eval()
# may have assigned with `<-`. A genuine error, such as a missing input, is
# raised again by the walk.
eval_logical = function(f, args) {
  tryCatch(
    eval(body(f), list2env(args, parent = logical_ops())),
    error = function(e) eval_logical_walk(f, args)
  )
}

# The body of `f` walked with an explicit stack, not by eval(). Only the
# arguments that are calls go on the stack; symbols and constants are read when
# their call is ready, and a call over symbols and constants alone is one eval().
# Stores into `todo` use todo[n] = list(x), because todo[[n]] = x is very slow
# when x is a deeply nested call.
eval_logical_walk = function(f, args) {
  env = list2env(args, parent = logical_ops())
  # Calls that are walked, by code: + * ( { <- not xor vote
  walked = c("+", "*", "(", "{", "<-", "not", "xor", "vote")
  paren = as.name("(")
  todo = vector("list", 64)
  code = integer(64) # 0 for an expression to look at, else its call is ready
  n = 1L
  todo[1L] = list(body(f))
  vals = vector("list", 64)
  m = 0L
  while (n > 0L) {
    e = todo[[n]]
    op = code[n]
    n = n - 1L
    if (op == 0L) {
      # (x) is x
      while (is.call(e) && length(e) == 2L && identical(e[[1L]], paren)) e = e[[2L]]
      if (is.call(e)) {
        h = e[[1L]]
        op = if (is.symbol(h)) match(as.character(h), walked, 0L) else 0L
        if (op == 5L && !is.symbol(e[[2L]])) op = 0L
        if (op == 0L) {
          out = eval(e, env)
        } else {
          k = length(e) - 1L
          flat = TRUE
          for (a in seq_len(k)) if (is.call(e[[a + 1L]])) flat = FALSE
          if (flat) {
            out = eval(e, env)
          } else {
            while (n + k + 1L > length(todo)) {
              todo = c(todo, vector("list", length(todo)))
              code = c(code, integer(length(code)))
            }
            n = n + 1L
            todo[n] = list(e)
            code[n] = op
            # Calls among the arguments, left to right: the first is on top
            if (op == 5L) {
              n = n + 1L
              todo[n] = list(e[[3L]])
              code[n] = 0L
            } else {
              for (a in k:1) {
                x = e[[a + 1L]]
                if (is.call(x)) {
                  n = n + 1L
                  todo[n] = list(x)
                  code[n] = 0L
                }
              }
            }
            next
          }
        }
      } else if (is.symbol(e)) {
        out = eval(e, env)
      } else {
        out = e
      }
    } else if (op <= 2L) {
      # + and *, over two arguments
      y = e[[3L]]
      if (is.call(y)) {
        y = vals[[m]]
        m = m - 1L
      } else if (is.symbol(y)) {
        y = eval(y, env)
      }
      x = e[[2L]]
      if (is.call(x)) {
        x = vals[[m]]
        m = m - 1L
      } else if (is.symbol(x)) {
        x = eval(x, env)
      }
      out = if (op == 1L) x | y else x & y
    } else {
      # The other walked calls: gather the arguments, last first
      k = if (op == 5L) 1L else length(e) - 1L
      v = vector("list", k)
      for (a in k:1) {
        x = e[[if (op == 5L) 3L else a + 1L]]
        if (is.call(x)) {
          x = vals[[m]]
          m = m - 1L
        } else if (is.symbol(x)) {
          x = eval(x, env)
        }
        v[a] = list(x)
      }
      out = switch(op - 2L,
        v[[1L]],
        if (k > 0L) v[[k]],
        {
          assign(as.character(e[[2L]]), v[[1L]], envir = env)
          v[[1L]]
        },
        not_lgl(v[[1L]]),
        xor_lgl(v[[1L]], v[[2L]]),
        do.call(vote_lgl, v)
      )
    }
    m = m + 1L
    if (m > length(vals)) vals = c(vals, vector("list", length(vals)))
    vals[m] = list(out)
  }
  vals[[1L]]
}

is_formulate_function = function(f) {
  identical(environment(f), asNamespace("tidyfault"))
}
