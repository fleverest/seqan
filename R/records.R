# Records are the observations a procedure consumes one at a time: the elements
# of a vector, or the rows of a matrix or data frame.

is_tabular <- function(x) is.matrix(x) || is.data.frame(x)

n_records <- function(x) NROW(x)

take_records <- function(x, idx) {
  if (is_tabular(x)) x[idx, , drop = FALSE] else x[idx]
}

bind_records <- function(x, y) {
  if (is.null(x)) {
    return(y)
  }
  if (is_tabular(x) != is_tabular(y)) {
    stop("New data must have the same shape as the data seen so far.")
  }
  if (is_tabular(x)) rbind(x, y) else c(x, y)
}

# A stored path --------------------------------------------------------------
#
# The values of a process after each observation, kept in the `values` and `t`
# fields of an environment (a process's state) so that more can be added
# cheaply. Only the first `t` records of `values` are in use.
#
# A path that is a plain vector (atomic, no attributes) is grown by doubling,
# so that adding observations one at a time does not copy everything stored so
# far each time. Anything else (rows of a matrix or data frame, a named or
# classed vector, a list) is kept at its exact length and added to with
# bind_records(), which does copy: correct for every shape, but each addition
# costs as much as what is already there.

is_plain <- function(x) {
  # Not raw vectors, which cannot take in values of the other types
  is.atomic(x) && !is.null(x) && !is.raw(x) && is.null(attributes(x))
}

store_clear <- function(state) {
  state$values <- NULL
  state$t <- 0L
  invisible(state)
}

# Replace everything stored with `values`, which hold exactly `t` records.
store_set <- function(state, values, t) {
  state$values <- values
  state$t <- t
  invisible(state)
}

# Add records to the end. The store is left as it was if this fails.
store_append <- function(state, new) {
  n_new <- n_records(new)
  if (n_new == 0L) {
    return(invisible(state))
  }
  t <- state$t
  values <- state$values
  if (is.null(values) || t == 0L) {
    state$values <- new
    state$t <- n_new
    return(invisible(state))
  }
  t_after <- t + n_new
  if (!is_plain(values) || !is_plain(new)) {
    if (n_records(values) > t) {
      values <- take_records(values, seq_len(t))
    }
    state$values <- bind_records(values, new)
    state$t <- t_after
    return(invisible(state))
  }

  # Take the values out of the state while changing them, so that they are
  # modified in place and not copied. Assigning one plain vector into another
  # cannot fail, so they are always put back.
  state$values <- NULL
  if (t_after > length(values)) {
    length(values) <- max(t_after, 2L * length(values))
  }
  values[(t + 1L):t_after] <- new
  state$values <- values
  state$t <- t_after
  invisible(state)
}

# Everything stored: NULL if nothing is.
store_all <- function(state) {
  values <- state$values
  if (is.null(values) || n_records(values) == state$t) {
    return(values)
  }
  take_records(values, seq_len(state$t))
}

# The records for observations `from` to `to`, which must be stored.
store_range <- function(state, from, to) {
  take_records(state$values, from:to)
}
