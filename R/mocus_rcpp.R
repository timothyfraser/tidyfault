#' @name mocus_rcpp
#' @title MOCUS with the C++ backend
#' @description
#' Drop-in replacement for mocus() that delegates the inner expansion loop to
#' compiled C++ via Rcpp. The R layer handles encoding/decoding; C++ handles
#' the queue-based gate expansion with zero R-level allocation in the hot path.
#'
#' @details
#' Encoding strategy:
#'   - Every unique token (gate name or basic event name) is mapped to a
#'     positive integer ID once. All C++ operations work on ints.
#'   - Gate children are stored in a flat integer vector with per-gate start/end
#'     offsets, giving cache-friendly sequential access.
#'   - After C++ returns a list of integer-vector cutsets, R decodes them back
#'     to character vectors in one vectorized pass.
#'
#' @param data data.frame produced by curate(). Must have columns:
#'   gate (chr), type (chr/fct), class (chr/fct), items (list of chr vectors).
#' @return Named list where each element is a character vector of basic events
#'   forming one cutset. Identical structure to mocus() / mocus_r() output.
#' @examples
#' data(db_nodes, db_edges, package = "tidyfault")
#' gates <- curate(db_nodes, db_edges)
#'
#' # mocus(), mocus_r() and mocus_rcpp() return the same cut sets;
#' # concentrate() then minimizes them.
#' mocus_rcpp(gates)
#'
#' @export
mocus_rcpp <- function(data) {
  out <- mocus_rcpp_ids(data)

  # Decode integer IDs -> event name strings
  lapply(out$raw, function(ids) out$tokens[ids])
}

# The MOCUS expansion in C++, returning the raw products as integer token ids
# (`raw`) and the token names they index (`tokens`), so concentrate() can
# absorb them without decoding every product to strings.
mocus_rcpp_ids <- function(data) {
  if (!exists("mocus_cpp_impl", mode = "function")) {
    stop(
      "mocus_cpp_impl() is not available. ",
      "Reinstall tidyfault so compiled Rcpp routines are registered."
    )
  }

  # 1. Normalise input
  data$type <- as.character(data$type)
  data$class <- as.character(data$class)

  # 2. Build integer encoding
  all_tokens <- unique(c(data$gate, unlist(data$items)))
  tok2id <- seq_along(all_tokens)
  names(tok2id) <- all_tokens
  id2tok <- all_tokens

  # 3. Encode gate table
  n <- nrow(data)
  gate_ids <- tok2id[data$gate]

  # type encoding: 0 = and, 1 = or. The top row is never expanded: the queue
  # starts at the top event's one gate (SPEC TF4.2).
  gate_types <- ifelse(data$type == "or", 1L, 0L)

  # Flatten children into a single vector with start/end offsets
  children_list <- lapply(data$items, function(x) tok2id[unlist(x)])
  child_lengths <- lengths(children_list)
  child_flat <- unlist(children_list, use.names = FALSE)
  child_end <- cumsum(child_lengths)
  child_start <- c(0L, child_end[-n])
  child_start_0 <- child_start
  child_end_0 <- child_end

  # 4. Start at the top event's one gate
  top_id <- tok2id[[mocus_start(data)]]

  # 5. Call C++
  impl <- get("mocus_cpp_impl", mode = "function", inherits = TRUE)

  raw <- impl(
    gate_ids = gate_ids,
    gate_types = gate_types,
    child_flat = child_flat,
    child_start = child_start_0,
    child_end = child_end_0,
    top_id = top_id
  )

  list(raw = raw, tokens = id2tok)
}

#' @rdname mocus_rcpp
#' @export
mocus_cpp <- function(data) {
  mocus_rcpp(data)
}
