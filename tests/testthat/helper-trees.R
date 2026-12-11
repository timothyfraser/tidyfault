# The smallest valid tree: the top event T hands off to one OR gate G1 over
# basic events A and B (the top event is not a gate, SPEC TF4.2).
minimal_or_top_tree <- function() {
  nodes <- tibble::tibble(
    id = 1:4,
    event = c("T", "G1", "A", "B"),
    type = factor(c("top", "or", "basic", "basic"), levels = c("top", "and", "or", "basic"))
  )
  edges <- tibble::tibble(
    from = c(1L, 2L, 2L),
    to = c(2L, 3L, 4L)
  )
  list(nodes = nodes, edges = edges)
}

strip_outer_parens <- function(s) {
  s <- trimws(s)
  while (
    nzchar(s) &&
      substr(s, 1L, 1L) == "(" &&
      substr(s, nchar(s), nchar(s)) == ")"
  ) {
    s <- trimws(substr(s, 2L, nchar(s) - 1L))
  }
  trimws(s)
}

normalize_cutset_token <- function(s) {
  strip_outer_parens(trimws(s))
}

cutset_signature <- function(cuts) {
  sig <- vapply(cuts, function(one) {
    inner <- normalize_cutset_token(one)
    parts <- strsplit(inner, "\\s*\\*\\s*", perl = TRUE)[[1]]
    paste(sort(trimws(parts)), collapse = "*")
  }, character(1))
  sort(unique(sig))
}

# The IT security tree as a formula, and its failure rates (per hour) as one
# row, one column per basic event: shared by the quantify_if/_when/_ci tests.
it_security_f <- function() {
  curate(it_security_nodes, it_security_edges) %>% equate() %>% formulate()
}

it_security_rates <- function() {
  r <- it_security_outcomes_rates
  tibble::as_tibble(as.list(stats::setNames(r$lambda, r$event)))
}

# The original pure-R absorption, kept as the reference that the compiled
# absorb_cutsets() must match: drop duplicates and supersets, fewest events
# first, then by sorted event position.
absorb_reference <- function(products) {
  events <- sort(unique(unlist(products)))
  idx <- lapply(products, function(p) sort(unique(match(p, events))))
  idx <- idx[!duplicated(vapply(idx, paste, character(1), collapse = ","))]
  if (length(idx) == 0L) {
    return(character(0))
  }
  keep <- vapply(
    seq_along(idx),
    function(i) !any(vapply(idx[-i], function(o) all(o %in% idx[[i]]), logical(1))),
    logical(1)
  )
  idx <- idx[keep]
  n <- lengths(idx)
  cols <- lapply(seq_len(max(n)), function(k) vapply(idx, function(x) x[k], numeric(1)))
  idx <- idx[do.call(order, c(list(n), cols))]
  vapply(idx, function(x) paste(events[x], collapse = "*"), character(1))
}

# An AND gate over `n_or` OR gates, each over its own `per_or` basic events:
# per_or^n_or minimal cut sets of n_or events each.
and_of_ors_tree <- function(n_or = 5L, per_or = 4L) {
  n_basic <- n_or * per_or
  event <- c("T", "G0", paste0("G", seq_len(n_or)), paste0("E", seq_len(n_basic)))
  type <- c("top", "and", rep("or", n_or), rep("basic", n_basic))
  nodes <- tibble::tibble(
    id = seq_along(event),
    event = event,
    type = factor(type, levels = c("top", "and", "or", "basic"))
  )
  or_ids <- 2L + seq_len(n_or)
  basic_ids <- 2L + n_or + seq_len(n_basic)
  edges <- tibble::tibble(
    from = c(1L, rep(2L, n_or), rep(or_ids, each = per_or)),
    to = c(2L, or_ids, basic_ids)
  )
  list(nodes = nodes, edges = edges)
}

# A random formula over `n_events` basic events (A, B, ...), written the way
# formulate() writes one: parentheses, `+` for OR, `*` for AND. Events may
# repeat; every event appears at least once.
random_formula <- function(n_events) {
  events <- LETTERS[seq_len(n_events)]
  leaves <- c(events, sample(events, sample(1:n_events, 1L), replace = TRUE))
  leaves <- sample(leaves)
  build <- function(x) {
    if (length(x) == 1L) {
      return(x)
    }
    cut <- sample(seq_len(length(x) - 1L), 1L)
    op <- sample(c(" + ", " * "), 1L)
    paste0("(", build(x[seq_len(cut)]), op, build(x[-seq_len(cut)]), ")")
  }
  args <- stats::setNames(rep(list(quote(expr = )), n_events), events)
  as.function(c(args, str2lang(build(leaves))))
}
