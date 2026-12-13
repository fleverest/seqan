#' @include base_classes.R records.R
NULL

#' Counter
#'
#' @description
#' A simple process that counts the number of records seen so far: the
#' elements of a vector, or the rows of a matrix or data frame.
#'
#' @inheritParams running_summaries
#' @return A [process].
#' 
#' @examples
#' 
#' n_seen <- counter()
#' update(n_seen, new_x = c(1, 2, 3))
#' value(n_seen)
#' 
#' @name counter
NULL

counter_leaf <- S7::new_class("counter",
  parent = process,
  constructor = function(stream = NULL) {
    state <- new.env(parent = emptyenv())
    state$n <- 0L
    state$values <- integer(0)
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Data point counter",
      state = state
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, counter_leaf) <- function(object, new_x = NULL, ...) {
  process <- object
  new_x <- new_data(process, new_x)

  new_len <- n_records(new_x)

  # Update statistics
  process@state$values <- c(
    process@state$values,
    process@state$n + seq_len(new_len)
  )
  process@state$n <- process@state$n + new_len
  
  invisible(process)
}

S7::method(reset, counter_leaf) <- function(object, ...) {
  # Reset count to zero
  object@state$n <- 0L
  object@state$values <- integer(0)
  
  # Reset stream if attached
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  
  invisible(object)
}

S7::method(print, counter_leaf) <- function(x, ...) {
  cat("Counter\n")
  cat("Number of observations:", x@state$n, "\n")
  if (!is.null(x@stream)) {
    cat("Stream attached: Yes\n")
  } else {
    cat("Stream attached: No\n")
  }
  invisible(x)
}

S7::method(value, counter_leaf) <- function(process, n = 1L, ...) {
  # The count so far, which is zero before any data
  if (n == 1L) {
    return(process@state$n)
  }
  tail(process@state$values, n = n)
}

S7::method(n_obs, counter_leaf) <- function(process, ...) {
  process@state$n
}
