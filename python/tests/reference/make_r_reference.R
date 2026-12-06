# make_r_reference.R -- regenerate r_reference.json, the R outputs that the
# Python port of tidyfault is tested against (python/tests/test_core.py,
# python/tests/test_mocus.py).
#
# R is the reference. The script loads the package from the checkout given as
# its only argument with devtools::load_all(), never from an installed build, so
# the fixtures describe exactly that source. Seeded draws are not compared
# across languages (the random streams differ); only point values are.
#
# Usage (from the repository root):
#   Rscript python/tests/reference/make_r_reference.R . python/tests/reference/r_reference.json
# Needs: devtools, dplyr, tibble, jsonlite.

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args) >= 1) args[[1]] else "."
out <- if (length(args) >= 2) args[[2]] else "r_reference.json"

suppressPackageStartupMessages({
  library(dplyr); library(tibble); library(jsonlite)
  devtools::load_all(src, quiet = TRUE)
})
ld <- function(name) { e <- new.env(); load(file.path(src, "data", paste0(name, ".rda")), envir = e); e[[name]] }
num <- function(x) ifelse(is.na(x), NA_character_, sprintf("%.17g", x))   # full double precision, parsed back with float()

# the minimal tree from tests/testthat/helper-trees.R: T -> G1 (or) -> A, B
minimal <- list(
  nodes = tibble(id = 1:4, event = c("T", "G1", "A", "B"),
                 type = factor(c("top", "or", "basic", "basic"), levels = tree_types())),
  edges = tibble(from = c(1L, 2L, 2L), to = c(2L, 3L, 4L)))

trees <- list(
  minimal     = list(nodes = minimal$nodes, edges = minimal$edges, probs = NULL),
  fake        = list(nodes = ld("fakenodes"), edges = ld("fakeedges"), probs = NULL),
  db          = list(nodes = ld("db_nodes"), edges = ld("db_edges"), probs = ld("db_probs")),
  ai          = list(nodes = ld("ai_nodes"), edges = ld("ai_edges"), probs = ld("ai_probs")),
  security    = list(nodes = ld("security_nodes"), edges = ld("security_edges"), probs = ld("security_probs")),
  it_security = list(nodes = ld("it_security_nodes"), edges = ld("it_security_edges"), probs = ld("it_security_probs")),
  breach      = list(nodes = ld("breach_nodes"), edges = ld("breach_edges"), probs = NULL))

res <- list(r_version = R.version.string, trees = list())
for (nm in names(trees)) {
  t <- trees[[nm]]
  gates <- curate(t$nodes, t$edges)
  eq <- equate(gates)
  f <- formulate(eq)
  fa <- formalArgs(f)
  tt <- calculate(f)
  rec <- list(
    curate = list(gate = as.character(gates$gate), type = as.character(gates$type),
                  class = as.character(gates$class), n = gates$n, set = gates$set,
                  items = lapply(gates$items, as.character)),
    equation = eq,
    formals = fa,
    body = paste(deparse(body(f)), collapse = " "),
    calculate_columns = names(tt),
    calculate_rows = paste0(apply(as.matrix(tt[fa]), 1, paste, collapse = ""), ":", tt$outcome))
  if (!is.null(t$probs)) {
    p <- if (all(c("event", "probability") %in% names(t$probs))) {
      setNames(t$probs$probability, t$probs$event)
    } else {
      unlist(t$probs[1, ])
    }
    rec$quantify_prob <- num(quantify_prob(f, newdata = p))
  }
  {
    cuts <- concentrate(gates)
    tab <- tabulate(cuts, formula = f, query = TRUE)
    rec$concentrate <- cuts
    rec$tabulate <- list(mincut = tab$mincut, query = tab$query, cutsets = tab$cutsets,
                         failures = tab$failures, coverage = num(tab$coverage))
    # every (non-minimal) cut set, in R's order: the pure-R queue and the compiled
    # one, both starting from the top event's one gate (SPEC TF4.2).
    rec$mocus_r <- lapply(mocus_r(gates), as.character)
    rec$mocus_rcpp <- lapply(mocus_rcpp(gates), as.character)
    rec$concentrate_mocus_r <- concentrate(gates, method = "mocus_r")
  }
  ob <- tryCatch(ld(paste0(sub("^minimal$", "none", nm), "_outcomes_binary")), error = function(e) NULL)
  op <- tryCatch(ld(paste0(sub("^minimal$", "none", nm), "_outcomes_prob")), error = function(e) NULL)
  if (!is.null(ob)) {
    rec$quantify_binary <- quantify_binary(f, ob)
    rec$quantify_binary_fast <- quantify_binary_fast(f, ob)
    rec$quantify_binary_row1 <- quantify_binary(f, unlist(ob[1, fa]))   # one unnamed scenario
  }
  if (!is.null(op)) {
    p2 <- setNames(op$probability, op$event)[fa]
    scen <- as.data.frame(rbind(p2, p2 / 2, pmin(p2 * 2, 1)))
    rec$quantify_prob_scenarios <- lapply(as.list(scen), num)
    rec$quantify_prob_one <- num(quantify_prob(f, newdata = p2))
    rec$quantify_prob_one_fast <- num(quantify(f, p2, prob = TRUE, fast = TRUE))
    rec$quantify_prob_multi <- num(quantify_prob(f, newdata = scen))
    rec$quantify_prob_multi_fast <- num(quantify(f, scen, prob = TRUE, fast = TRUE))
  }
  res$trees[[nm]] <- rec
}

# curate()'s TF4.2 refusals, word for word: the Python twin must raise the same text.
lvl <- tree_types()
bad <- list(
  two_children = list(nodes = tibble(id = 1:3, event = c("T", "A", "B"), type = factor(c("top", "basic", "basic"), lvl)),
                      edges = tibble(from = c(1L, 1L), to = c(2L, 3L))),
  zero_children = list(nodes = tibble(id = 1:2, event = c("T", "A"), type = factor(c("top", "basic"), lvl)),
                       edges = tibble(from = integer(), to = integer())),
  basic_child = list(nodes = tibble(id = 1:2, event = c("T", "A"), type = factor(c("top", "basic"), lvl)),
                     edges = tibble(from = 1L, to = 2L)),
  unknown_child = list(nodes = tibble(id = 1:2, event = c("T", "A"), type = factor(c("top", "basic"), lvl)),
                       edges = tibble(from = 1L, to = 9L)),
  two_tops = list(nodes = tibble(id = 1:3, event = c("T", "U", "A"), type = factor(c("top", "top", "basic"), lvl)),
                  edges = tibble(from = c(1L, 2L), to = c(3L, 3L))),
  no_top = list(nodes = tibble(id = 1:2, event = c("G", "A"), type = factor(c("or", "basic"), lvl)),
                edges = tibble(from = 1L, to = 2L)),
  db_old = list(nodes = filter(ld("db_nodes"), event != "G0"),
                edges = ld("db_edges") %>% filter(from != 1) %>%
                  mutate(from = ifelse(from == 14, 1, from))))
res$curate_errors <- lapply(bad, function(t) tryCatch({ curate(t$nodes, t$edges); NA_character_ },
                                                     error = conditionMessage))

pop <- populate(ld("db_outcomes_binary"), ld("db_probs"))
res$populate_db <- lapply(as.list(pop), function(col) if (is.numeric(col)) num(col) else col)
res$populate_db_columns <- names(pop)

poly <- function(d) list(x = num(d$x), y = num(d$y))
res$gates <- list(
  gate_and_1_12 = poly(gate_and(size = 1, res = 12)),
  gate_or_1_12  = poly(gate_or(size = 1, res = 12)),
  gate_top_2_12 = poly(gate_top(size = 2, res = 12)),
  gate_and_default_50 = poly(gate_and(res = 50)),
  get_gate_and  = poly(get_gate(0.5, -1, gate = "and", size = 1, res = 10)),
  get_gate_or   = poly(get_gate(0, 0, gate = "or", size = 1, res = 10)),
  get_gate_top  = poly(get_gate(2, 3, gate = "top", size = 0.5, res = 10)))
gnodes <- tibble(id = 1:3, event = c("T", "G1", "G2"),
                 type = factor(c("top", "and", "or"), levels = tree_types()),
                 x = c(0, -1, 1), y = c(1, 0, 0))
gp <- gate(gnodes, size = 0.5, res = 16)
res$gate_frame <- list(columns = names(gp), group = gp$group, gate = as.character(gp$gate),
                       x = num(gp$x), y = num(gp$y))

# quantify_if() and quantify_when(ci = FALSE): deterministic, so Python must
# equal R to 1e-9. Rates are per hour; 8,760 hours is one year.
quantify <- quantify   # the compiled quantify() that quantify_if() calls
its <- ld("it_security_outcomes_rates")
its_rates <- as_tibble(as.list(setNames(its$lambda, its$event)))
f_its <- formulate(equate(curate(ld("it_security_nodes"), ld("it_security_edges"))))
f_min <- formulate(equate(curate(minimal$nodes, minimal$edges)))
qi <- function(x) list(event = x$event, p_top = num(x$p_top), baseline = num(x$baseline),
                       change = num(x$change), pct_change = num(x$pct_change))
res$quantify_if <- list(
  it_security_rates_cut05_t8760 = qi(quantify_if(f_its, its_rates, cut = 0.05, time = 8760)),
  it_security_rates_cut90_t43800_PO_MN = qi(quantify_if(f_its, its_rates, cut = 0.9, time = 43800,
                                                        events = c("PO", "MN"))),
  it_security_probs_cut1 = qi(quantify_if(f_its, ld("it_security_probs"), cut = 1)),
  minimal_probs_cut50 = qi(quantify_if(f_min, c(A = 0.1, B = 0.2), cut = 0.5)))
qw <- function(x) list(columns = names(x), levels = I(levels(x$scenario)),
                       scenario = I(as.character(x$scenario)), time = num(x$time),
                       p_top = num(x$p_top), reliability = num(x$reliability))
res$quantify_when <- list(
  it_security_four_default_time = qw(quantify_when(f_its, its_rates, "Fix A only" = c(MN = 0.1),
                                                   "Fix B only" = c(PO = 0.1),
                                                   "Fix A and B" = c(MN = 0.1, PO = 0.1), ci = FALSE)),
  it_security_no_baseline = qw(quantify_when(f_its, its_rates, "Half" = c(DA = 0.5, WB = 2),
                                             baseline = NULL, time = c(8760, 43800), ci = FALSE)),
  minimal_renamed = qw(quantify_when(f_min, c(A = 0.001, B = 0.002), "B off" = c(B = 0),
                                     baseline = "As is", time = c(0, 100, 1000), ci = FALSE)))

# ---- v0.2.0 sections -----------------------------------------------------------
dump <- function(d) {   # a data frame as columns: numbers at full precision, the rest as text
  out <- list(columns = names(d))
  for (nm in names(d)) {
    col <- d[[nm]]
    out$data[[nm]] <- I(if (is.numeric(col)) num(col) else as.character(col))
  }
  out
}

# one tree through every stage; `p` is a fixed probability for each event
tree_record <- function(nodes, edges) {
  g <- curate(nodes, edges)
  eq <- equate(g)
  f <- formulate(eq)
  fa <- formalArgs(f)
  tt <- calculate(f)
  p <- setNames(round(0.02 + 0.9 * ((seq_along(fa) * 37) %% 100) / 100, 3), fa)
  cuts <- suppressMessages(concentrate(g))
  list(
    nodes = list(id = nodes$id, event = as.character(nodes$event), type = as.character(nodes$type),
                 k = if ("k" %in% names(nodes)) nodes$k else rep(NA_real_, nrow(nodes))),
    edges = list(from = edges$from, to = edges$to),
    curate = list(gate = as.character(g$gate), type = as.character(g$type),
                  class = as.character(g$class), n = g$n, set = g$set,
                  items = lapply(g$items, as.character)),
    equation = eq, formals = fa,
    calculate_outcome = as.integer(tt$outcome),
    probs = lapply(as.list(p), num),
    quantify_prob = num(quantify(f, p, prob = TRUE)),
    quantify_prob_slow = num(quantify(f, p, prob = TRUE, fast = FALSE)),
    concentrate = cuts)
}

every_type <- function() {
  ty <- c("top", "or", "vote", "and", "and", "xor", "and", "not", "true", "false",
          rep("basic", 8))
  ev <- c("T", "G", "V", "A1", "A2", "X", "A3", "N", "On", "Off", "P1", "P2", "P3", "B", "C", "D", "E", "F")
  list(nodes = tibble(id = 1:18, event = ev, type = ty, k = c(NA, NA, 2, rep(NA, 15))),
       edges = tibble(from = c(1, 2, 2, 2, 2, 2, 3, 3, 3, 4, 4, 4, 5, 5, 6, 6, 7, 7, 8),
                      to = c(2, 3, 4, 5, 6, 7, 11, 12, 13, 9, 14, 8, 15, 11, 16, 17, 10, 18, 15)))
}

# A small seeded generator of valid trees: every gate type once or more, at most
# 10 basic events, some events shared by two gates, sometimes a house event.
random_tree <- function(seed) {
  set.seed(seed)
  n_basic <- sample(6:10, 1)
  pool <- paste0("E", seq_len(n_basic))
  leaves <- pool
  house <- sample(c(NA, "true", "false"), 1)
  if (!is.na(house)) { pool <- c(pool, "H1"); leaves <- c(leaves, "H1") }
  type <- c(setNames(rep("basic", n_basic), paste0("E", seq_len(n_basic))),
            if (!is.na(house)) c(H1 = house))
  kk <- c(); gtype <- c(); kids <- list()
  plan <- sample(c("and", "or", "not", "xor", "vote"))
  plan <- c(plan, sample(c("and", "or", "vote"), sample(0:2, 1), replace = TRUE))
  for (i in seq_along(plan)) {
    t <- plan[[i]]
    m <- switch(t, not = 1L, xor = 2L, vote = sample(3:4, 1), sample(2:3, 1))
    m <- min(m, length(pool) - (length(plan) - i))   # keep one item for each gate left
    if (t != "not" && m < 2L) next
    if (t == "vote" && m < 3L) next
    take <- if (length(pool) == m) pool else sample(pool, m)
    nm <- paste0("G", i)
    gtype[nm] <- t; kids[[nm]] <- take
    if (t == "vote") kk[nm] <- sample(2:(m - 1L), 1)
    pool <- c(setdiff(pool, take), nm)
  }
  if (length(pool) > 1L) {   # one last gate collects what is left
    gtype["G0"] <- "or"; kids[["G0"]] <- pool; pool <- "G0"
  }
  tops <- pool
  # share an event: add one more child to an AND, OR or vote gate
  for (nm in names(gtype)[gtype %in% c("and", "or", "vote")][1]) {
    extra <- setdiff(leaves, kids[[nm]])
    if (length(extra) > 0L && !is.na(nm)) kids[[nm]] <- c(kids[[nm]], sample(extra, 1))
  }
  gn <- names(gtype)
  ev <- c("TOP", gn, names(type))
  ty <- c("top", unname(gtype), unname(type))
  id <- seq_along(ev)
  to_id <- setNames(id, ev)
  nodes <- tibble(id = id, event = ev, type = ty, k = unname(kk[ev]))
  edges <- tibble(from = c(1L, unlist(Map(function(g, ch) rep(to_id[[g]], length(ch)), gn, kids[gn]))),
                  to = c(to_id[[tops]], unlist(lapply(kids[gn], function(ch) unname(to_id[ch])))))
  list(nodes = nodes, edges = edges)
}

gate_trees <- list(every_type = every_type())
for (s in 1:20) gate_trees[[sprintf("random_%02d", s)]] <- random_tree(s)
res$gate_trees <- lapply(gate_trees, function(t) tree_record(t$nodes, t$edges))

res$names_tree <- tree_record(
  tibble(id = 1:5, event = c("T", "G", "A-1", "Pump 1", "2B"),
         type = c("top", "or", "basic", "basic", "basic")),
  tibble(from = c(1, 2, 2, 2), to = c(2, 3, 4, 5)))

# the event table: the mixed one of tests/testthat/test-three-layers.R
tab <- it_security_outcomes_rates %>%
  transmute(event, dist = "exponential", p1 = lambda, p2 = NA_real_) %>%
  rows_update(tribble(~event, ~dist, ~p1, ~p2,
                      "MN", "weibull", 35000, 1.5, "VS", "lognormal", 20000, 0.8,
                      "WB", "normal", 40000, 8000, "IM", "gamma", 1e-4, 2), by = "event")
times3 <- c(0, 8760, 43800)
res$event_table <- list(
  table = list(event = tab$event, dist = tab$dist, p1 = num(tab$p1), p2 = num(tab$p2)),
  times = times3,
  quantify_ci = dump(quantify_ci(f_its, tab, time = times3, cv = 0)),
  quantify_when = dump(quantify_when(f_its, tab, "fix" = c(MN = 0.1, IM = 0.1),
                                     time = 8760, ci = FALSE)),
  quantify_if = dump(quantify_if(f_its, tab, time = 8760)),
  quantify_importance = dump(quantify_importance(f_its, tab, time = 8760)))

lr <- tibble(dist = c("weibull", "weibull", "weibull", "gamma", "lognormal", "lognormal", "normal", "exponential"),
             p1 = c(10000, 10000, 10000, 1e-4, 10000, 10000, 10000, 1e-4),
             p2 = c(0.7, 1.5, 3, 2, 0.5, 1.5, 2000, NA))
res$life <- list(time = 8760, dist = lr$dist, p1 = num(lr$p1), p2 = num(lr$p2),
                 p = num(mapply(function(d, a, b) life_prob(d, 8760, a, b), lr$dist, lr$p1, lr$p2)),
                 p_half = num(mapply(function(d, a, b) life_prob(d, 8760, a, b, mult = 0.5), lr$dist, lr$p1, lr$p2)))

# max_order on a random tree with cut sets of several orders
g_all <- curate(gate_trees$random_04$nodes, gate_trees$random_04$edges)
res$max_order <- lapply(setNames(1:5, paste0("max_order_", 1:5)),
                        function(m) suppressMessages(concentrate(g_all, max_order = m)))
res$max_order_tree <- "random_04"

# ---- v0.2.0: the compact form and the three probability methods ----------------
# Messages are captured as text, word for word; the Python twin must equal them.
catch_switch <- function(expr) {
  msg <- character()
  value <- withCallingHandlers(expr, tidyfault_switch = function(m) {
    msg <<- c(msg, trimws(conditionMessage(m))); rlang::cnd_muffle(m) })
  list(value = value, messages = msg)
}
with_opts <- function(opts, expr) { old <- options(opts); on.exit(options(old)); expr }

# T -> G0 (or) -> G1, G2; G1 = S and A; G2 = S and B; S = C or D: the gate S is shared
shared_tree <- list(
  nodes = tibble(id = 1:9, event = c("T", "G0", "G1", "G2", "S", "A", "B", "C", "D"),
                 type = c("top", "or", "and", "and", "or", "basic", "basic", "basic", "basic")),
  edges = tibble(from = c(1, 2, 2, 3, 3, 4, 4, 5, 5), to = c(2, 3, 4, 5, 6, 5, 7, 8, 9)))
sg <- curate(shared_tree$nodes, shared_tree$edges)
sp <- c(A = 0.1, B = 0.2, C = 0.3, D = 0.4)
sc <- equate(sg, form = "compact")
sf <- formulate(sc)
big <- catch_switch(with_opts(list(tidyfault.max_terms = 3), equate(sg)))
auto_c <- catch_switch(quantify(sf, sp[formalArgs(sf)], prob = TRUE))
res$compact <- list(
  nodes = list(id = shared_tree$nodes$id, event = shared_tree$nodes$event, type = shared_tree$nodes$type),
  edges = list(from = shared_tree$edges$from, to = shared_tree$edges$to),
  compact_names = I(names(sc)), compact = I(unname(sc)),
  full = equate(sg, form = "full"), auto_below_limit = equate(sg),
  auto_over_limit_names = I(names(big$value)), auto_over_limit = I(unname(big$value)),
  m1 = I(big$messages),
  formals = I(formalArgs(sf)),
  probs = lapply(as.list(sp), num),
  probability = num(quantify(sf, sp[formalArgs(sf)], prob = TRUE, method = "bdd")),
  probability_full = num(quantify(formulate(equate(sg, form = "full")), sp, prob = TRUE)),
  probability_auto = num(auto_c$value), m3 = I(auto_c$messages))
# the same tree in full repeats C and D, so a budget of 0 splits is passed
ff <- formulate(equate(sg, form = "full"))
s2 <- catch_switch(with_opts(list(tidyfault.switch_splits = 0), quantify(ff, sp, prob = TRUE)))
res$compact$probability_budget0 <- num(s2$value)
res$compact$m2 <- I(s2$messages)

methods_rec <- list()
for (nm in c("db", "ai", "security", "it_security")) {
  g <- curate(ld(paste0(nm, "_nodes")), ld(paste0(nm, "_edges")))
  f <- formulate(equate(g)); fa <- formalArgs(f)
  pr <- ld(paste0(nm, "_probs"))
  p <- (if (all(c("event", "probability") %in% names(pr))) setNames(pr$probability, pr$event) else unlist(pr[1, ]))[fa]
  scen <- as.data.frame(rbind(p, p / 2, pmin(p * 2, 1)))
  s2 <- catch_switch(with_opts(list(tidyfault.switch_splits = 0),
                               quantify(f, scen, prob = TRUE)))
  methods_rec[[nm]] <- list(
    scenarios = lapply(as.list(scen), num),
    auto = num(quantify(f, scen, prob = TRUE)),
    pivotal = num(quantify(f, scen, prob = TRUE, method = "pivotal")),
    bdd = num(quantify(f, scen, prob = TRUE, method = "bdd")),
    auto_budget0 = num(s2$value), m2 = I(s2$messages))
}
res$methods <- methods_rec

# ---- v0.2.0: cut sets on the decision diagram, and count_cutsets() -------------
# Every message and error is kept as text, word for word.
catch_all <- function(expr) {
  msg <- character()
  value <- tryCatch(withCallingHandlers(expr, message = function(m) {
    msg <<- c(msg, trimws(conditionMessage(m))); rlang::cnd_muffle(m) }),
    error = function(e) structure(list(error = conditionMessage(e)), class = "caught_error"))
  if (inherits(value, "caught_error")) list(error = value$error, messages = I(msg))
  else list(value = I(value), messages = I(msg))
}
frame_rec <- function(d) list(order = I(as.integer(d$order)), n = I(num(d$n)))
catch_frame <- function(expr) {
  msg <- character()
  d <- withCallingHandlers(expr, message = function(m) {
    msg <<- c(msg, trimws(conditionMessage(m))); rlang::cnd_muffle(m) })
  c(frame_rec(as.data.frame(d)), list(messages = I(msg)))
}
cut_trees <- c(
  lapply(trees[c("minimal", "fake", "db", "ai", "security", "it_security", "breach")],
         function(t) list(nodes = t$nodes, edges = t$edges)),
  list(shared = shared_tree),
  lapply(gate_trees, function(t) list(nodes = t$nodes, edges = t$edges)))
cutsets_rec <- list()
for (nm in names(cut_trees)) {
  t <- cut_trees[[nm]]
  g <- curate(t$nodes, t$edges)
  rec <- list(
    nodes = list(id = t$nodes$id, event = as.character(t$nodes$event), type = as.character(t$nodes$type),
                 k = if ("k" %in% names(t$nodes)) t$nodes$k else rep(NA_real_, nrow(t$nodes))),
    edges = list(from = t$edges$from, to = t$edges$to),
    bdd = catch_all(concentrate(g, method = "bdd")),
    auto = catch_all(concentrate(g)),
    auto_switch0 = catch_all(with_opts(list(tidyfault.switch_sets = 0), concentrate(g))),
    count = catch_frame(count_cutsets(g)))
  for (m in 1:3) rec[[paste0("bdd_max_order_", m)]] <- catch_all(concentrate(g, method = "bdd", max_order = m))
  cutsets_rec[[nm]] <- rec
}
sgc <- curate(shared_tree$nodes, shared_tree$edges)
res$cutsets <- list(
  trees = cutsets_rec,
  shared_too_many = catch_all(with_opts(list(tidyfault.max_sets = 3), concentrate(sgc, method = "bdd"))),
  shared_too_many_count = catch_frame(with_opts(list(tidyfault.max_sets = 3), count_cutsets(sgc))),
  shared_max_nodes = catch_all(with_opts(list(tidyfault.max_nodes = 2), concentrate(sgc, method = "bdd"))))

writeLines(toJSON(res, auto_unbox = TRUE, pretty = TRUE, digits = NA, na = "null"), out, useBytes = TRUE)
cat("wrote", out, "\n")
