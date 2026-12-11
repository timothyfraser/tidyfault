# quantify_ci() on probabilities with no `time` warns once per session; the test
# of that warning clears this flag first.
assign("no_time", TRUE, envir = session_flags)
