# Everything 0.1.0 returns for a fixed set of trees, as plain R objects that do
# not depend on factor levels, attributes or function environments.

golden_trees <- function() {
  six <- list(
    ai = list(nodes = ai_nodes, edges = ai_edges),
    db = list(nodes = db_nodes, edges = db_edges),
    breach = list(nodes = breach_nodes, edges = breach_edges),
    security = list(nodes = security_nodes, edges = security_edges),
    fake = list(nodes = fakenodes, edges = fakeedges),
    it_security = list(nodes = it_security_nodes, edges = it_security_edges)
  )
  six$minimal = minimal_or_top_tree()
  g = rep(c(3L, 6L, 12L, 25L), length.out = 40)
  for (s in 1:40) {
    sim = simulate(n_gates = g[s], n_basic = 2L * g[s], seed = s)
    six[[paste0("sim", s)]] = list(nodes = sim$nodes, edges = sim$edges)
  }
  six
}

golden_plain <- function(x) {
  x = as.data.frame(x)
  x$type = as.character(x$type)
  x$items = lapply(x$items, as.character)
  x
}

golden_one <- function(tree, name) {
  gates = curate(tree$nodes, tree$edges)
  out = list(
    curate = golden_plain(gates),
    equate = as.character(equate(gates))
  )
  f = formulate(equate(gates))
  out$formals = names(formals(f))
  out$body = deparse(body(f))
  # concentrate() on the big simulated trees is slow with the old methods
  methods = c("mocus_rcpp", "mocus_r", "mocus_original")
  out$concentrate = lapply(stats::setNames(methods, methods), function(m) {
    as.character(concentrate(gates, method = m))
  })
  s = if (grepl("^sim", name)) as.integer(sub("sim", "", name)) else 1L
  set.seed(100 + s)
  ev = out$formals
  P = as.data.frame(matrix(stats::runif(50 * length(ev), 0.01, 0.3), 50, length(ev),
                           dimnames = list(NULL, ev)))
  B = as.data.frame(matrix(stats::rbinom(50 * length(ev), 1, 0.3), 50, length(ev),
                           dimnames = list(NULL, ev)))
  out$quantify_prob = as.numeric(quantify(f, P, prob = TRUE))
  out$quantify_binary = as.numeric(quantify(f, B))
  out
}

make_golden <- function() {
  trees = golden_trees()
  out = Map(golden_one, trees, names(trees))
  f = it_security_f()
  rates = it_security_rates()
  plain = function(d) lapply(as.data.frame(d), function(col) if (is.numeric(col)) as.numeric(col) else as.character(col))
  out$it_security_extra = list(
    ci = plain(quantify_ci(f, rates, n = 200, time = 8760, seed = 1)),
    ci_draws = plain(quantify_ci(f, rates, n = 200, time = c(8760, 17520), seed = 1, draws = TRUE)),
    ci_probs = plain(quantify_ci(f, it_security_probs, n = 200, seed = 1)),
    when = plain(quantify_when(f, rates, "Fix A only" = c(MN = 0.1), time = c(0, 8760),
                               n = 200, seed = 1)),
    if_ = plain(quantify_if(f, rates, time = 8760)),
    if_ci = plain(quantify_if(f, rates, time = 8760, ci = TRUE, n = 200, seed = 1))
  )
  out
}
