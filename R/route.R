# One message when "auto" leaves the default way of working for a large tree.
inform_switch = function(message) rlang::inform(message, class = "tidyfault_switch")

# Runs `expr` and says whether it sent a switch message (the message still
# reaches the user).
noting_switch = function(expr) {
  switched = FALSE
  value = withCallingHandlers(expr, tidyfault_switch = function(m) switched <<- TRUE)
  list(value = value, switched = switched)
}

# The exact probability for each row of P by the chosen method, or NULL when
# the caller should use the truth table.
prob_by_method = function(f, P, method, n_events) {
  pivotal = function() {
    tryCatch(
      quantify_prob_direct(f, P),
      tidyfault_too_many_splits = function(e) {
        if (n_events > 20L)
          stop("The tree has too many repeated basic events for the exact ",
               "probability method: more than ",
               getOption("tidyfault.max_splits", 2000000L),
               " splits were needed for its ", n_events,
               " basic events, and the truth table would need 2^",
               n_events, " rows.", call. = FALSE)
        NULL
      }
    )
  }
  diagram = function() {
    tryCatch(
      quantify_prob_direct(f, P, engine = "table"),
      tidyfault_too_many_nodes = function(e) if (n_events <= 20L) NULL else stop(e)
    )
  }
  if (method == "pivotal") return(pivotal())
  if (method == "bdd") return(diagram())

  if (is.call(body(f)) && identical(body(f)[[1L]], as.name("{"))) {
    inform_switch(paste0(
      "The equation of this tree is in compact form (a very large tree), so the ",
      "exact probability was found with a binary decision diagram. The answer is ",
      "the same. Choose with `method`."))
    return(diagram())
  }
  budget = getOption("tidyfault.switch_splits", 5000)
  over = structure(list(), class = "over_budget")
  direct = tryCatch(
    quantify_prob_direct(f, P, max_splits = budget),
    tidyfault_too_many_splits = function(e) over
  )
  if (!inherits(direct, "over_budget")) return(direct)
  inform_switch(paste0(
    "This tree is too large for the default method (pivotal decomposition passed ",
    format(budget, big.mark = ",", scientific = FALSE),
    " splits), so the exact probability was found with a binary decision diagram. ",
    "The answer is the same. Choose with `method`."))
  diagram()
}
