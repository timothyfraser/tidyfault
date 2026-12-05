# TRUE when `data` is an event table: one row per basic event, not one column.
is_event_table = function(data) {
  is.data.frame(data) && all(c("event", "dist", "p1") %in% names(data))
}

# One internal form for both kinds of `data`. Checks `data` and `time`.
# Returns a list:
#   events: the k basic events, in the order that fixes the random draws (the
#     rows of an event table, the columns of wide data).
#   kind: "rate" (parameters and a time) or "probability" (no time).
#   dist, p2: one value per event.
#   p1, mult: rows x k matrices, the first parameter and its what-if multiplier
#     (1 here; spec_scenarios() sets others). An event table gives one row, wide
#     data one per input row.
#   row, time: one value per cell, a (row, time) pair to evaluate: the row of p1
#     and mult it uses, and its time (NULL for probabilities).
#   keys: a tibble with one row per cell, the `scenario` and `time` columns of
#     the result, where there are any.
event_spec = function(f, data, time = NULL) {
  if (!is.function(f))
    stop("`f` must be a function from formulate().", call. = FALSE)
  fargs = methods::formalArgs(f)
  if (is.numeric(data) && !is.null(names(data)) && !is.data.frame(data))
    data = tibble::as_tibble(as.list(data))
  if (!is.data.frame(data))
    stop("`data` must be a data frame (one row per scenario) or a named numeric vector, ",
         "one value per basic event; or an event table with columns `event`, `dist`, ",
         "`p1` and `p2`.", call. = FALSE)
  if (nrow(data) == 0)
    stop("`data` has no rows.", call. = FALSE)

  if (is_event_table(data)) {
    if (is.null(time))
      stop("An event table needs `time`, in the units of its parameters.", call. = FALSE)
    if (!valid_times(time))
      stop("`time` must be one or more finite, non-negative numbers (hours, by default).",
           call. = FALSE)
    tab = read_event_table(data, f)
    check_life(tab$events, tab$dist, tab$p1, tab$p2)
    k = length(tab$events)
    time = as.numeric(time)
    return(list(
      events = tab$events, kind = "rate", dist = tab$dist,
      p1 = matrix(tab$p1, nrow = 1, ncol = k), p2 = tab$p2,
      mult = matrix(1, nrow = 1, ncol = k),
      row = rep(1L, length(time)), time = time, keys = tibble::tibble(time = time)
    ))
  }

  missing = setdiff(fargs, names(data))
  if (length(missing) > 0)
    stop("`data` must have a column for every basic event of `f`. Missing: ",
         paste(missing, collapse = ", "), ".", call. = FALSE)
  events = names(data)[names(data) %in% fargs]
  is_num = vapply(data[events], is.numeric, logical(1))
  if (!all(is_num))
    stop("`data` event columns must be numeric. Not numeric: ",
         paste(events[!is_num], collapse = ", "), ".", call. = FALSE)
  values = unname(as.matrix(data[events]))
  storage.mode(values) = "double"
  if (any(!is.finite(values)) || any(values < 0))
    stop("`data` values must be finite and non-negative.", call. = FALSE)

  has_time = "time" %in% names(data) && !("time" %in% fargs)
  if (has_time && !is.null(time))
    stop("`data` already has a `time` column; leave `time` NULL, or drop the column.",
         call. = FALSE)
  if (!is.null(time) && !valid_times(time))
    stop("`time` must be one or more finite, non-negative numbers (hours, by default), ",
         "or NULL when `data` holds probabilities.", call. = FALSE)
  if (has_time && !valid_times(data$time))
    stop("The `time` column of `data` must hold finite, non-negative numbers.", call. = FALSE)
  rates = has_time || !is.null(time)
  if (!rates && any(values > 1))
    stop("Without `time`, `data` must hold probabilities in [0, 1]. Above 1: ",
         paste(events[colSums(values > 1) > 0], collapse = ", "),
         ". If these are failure rates, pass `time`.", call. = FALSE)

  # The cells: every row of `data`, crossed with `time` if given.
  row = rep(seq_len(nrow(data)), each = max(1L, length(time)))
  cell_time = if (has_time) as.numeric(data$time) else
    if (rates) rep(as.numeric(time), times = nrow(data))
  keys = list()
  if ("scenario" %in% names(data)) keys$scenario = data$scenario[row]
  if (rates) keys$time = cell_time
  k = length(events)
  list(
    events = events, kind = if (rates) "rate" else "probability",
    dist = rep("exponential", k), p1 = values, p2 = rep(NA_real_, k),
    mult = matrix(1, nrow = nrow(values), ncol = k),
    row = row, time = cell_time, keys = tibble::as_tibble(keys, .rows = length(row))
  )
}

# Turn a spec with one row of parameters into one row per scenario.
#   mult: scenarios x k matrix of multipliers, columns in the order of
#     spec$events.
#   scenario: the scenarios' names, one per row of `mult`, or NULL.
spec_scenarios = function(spec, mult, scenario = NULL) {
  s = nrow(mult)
  row = rep(seq_len(s), each = length(spec$time))
  spec$row = row
  spec$time = rep(spec$time, times = s)
  spec$p1 = spec$p1[rep(1L, s), , drop = FALSE]
  spec$mult = unname(mult)
  spec$keys = if (is.null(scenario)) tibble::tibble(time = spec$time) else
    tibble::tibble(scenario = scenario[row], time = spec$time)
  spec
}

# TRUE when x is a non-empty numeric vector of finite, non-negative times.
valid_times = function(x) {
  is.numeric(x) && length(x) >= 1 && all(is.finite(x)) && all(x >= 0)
}
