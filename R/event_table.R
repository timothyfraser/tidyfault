# The five life distributions an event table may name.
life_dists = c("exponential", "weibull", "gamma", "lognormal", "normal")

# Read an event table into short vectors.
#   data: a data frame with at least the columns `event`, `dist` and `p1`; `p2`
#     may be missing (then every p2 is empty); any other column is ignored.
#   f: the function from formulate(); its arguments are the basic events.
# Returns list(events, dist, p1, p2), four plain vectors (no names) with one
# value per basic event of `f`, in the order of the rows of `data`:
#   events, dist: character; p1, p2: double, p2 is NA_real_ where not used.
# Rows for events that `f` does not use are dropped. Every rule on the table's
# contents is checked here and stops with its own message, except `time`, which
# event_spec() has already checked.
read_event_table = function(data, f) {
  data = as.data.frame(data)
  fargs = methods::formalArgs(f)
  event = as.character(data$event)

  absent = setdiff(fargs, event)
  if (length(absent) > 0)
    stop("The event table has no row for these basic events: ",
         paste(absent, collapse = ", "), ". Add one row for each.", call. = FALSE)

  data = data[event %in% fargs, , drop = FALSE]
  event = as.character(data$event)
  twice = unique(event[duplicated(event)])
  if (length(twice) > 0)
    stop("The event table has more than one row for these basic events: ",
         paste(twice, collapse = ", "), ". Keep one row for each.", call. = FALSE)

  dist = tolower(trimws(as.character(data$dist)))
  bad = is.na(dist) | !dist %in% life_dists
  if (any(bad))
    stop("Unknown `dist` for: ", paste(event[bad], collapse = ", "),
         ". Use one of ", paste0("\"", life_dists, "\"", collapse = ", "), ".",
         call. = FALSE)

  p1 = number_column(data$p1, "p1")
  life = dist %in% c("weibull", "lognormal", "normal")
  bad = !is.finite(p1) | p1 < 0 | (life & p1 == 0)
  if (any(bad))
    stop("`p1` must be finite and not negative, and above zero for a life ",
         "(weibull, lognormal, normal). Fix it for: ",
         paste(event[bad], collapse = ", "), ".", call. = FALSE)

  p2 = if ("p2" %in% names(data)) number_column(data$p2, "p2") else
    rep(NA_real_, length(event))
  need = dist != "exponential"
  bad = need & (!is.finite(p2) | p2 <= 0)
  if (any(bad))
    stop("`p2` must be finite and above zero for every distribution except ",
         "\"exponential\" (a shape or a standard deviation). Fix it for: ",
         paste(event[bad], collapse = ", "), ".", call. = FALSE)
  p2[!need] = NA_real_

  list(events = event, dist = dist, p1 = unname(p1), p2 = unname(p2))
}

# A column as plain doubles; logical NA is allowed, text is not.
number_column = function(x, name) {
  if (is.factor(x) || !(is.numeric(x) || is.logical(x)))
    stop("`", name, "` must be a numeric column.", call. = FALSE)
  as.numeric(x)
}
