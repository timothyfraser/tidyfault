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
  stop("Event tables are not available yet.", call. = FALSE)
}
