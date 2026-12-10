#' Counter Stat
#'
#' @description
#' A simple stat that counts the number of data points seen so far.
#' 
#' @param stream Optional [Stream] to fetch data from; `NULL` to feed data
#'   directly with `update(counter, new_x = data)`
#' 
#' @examples
#' 
#' counter <- Counter()
#' update(counter, new_x = c(1, 2, 3))
#' value(counter)
#' 
#' @export
Counter <- S7::new_class("Counter",
  parent = Stat,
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

#' @rdname update.Stat
#' @usage NULL
S7::method(update, Counter) <- function(object, new_x = NULL, ...) {
  stat <- object
  new_x <- new_data(stat, new_x)

  new_len <- length(new_x)

  # Update statistics
  stat@state$values <- c(
    stat@state$values,
    stat@state$n + seq_len(new_len)
  )
  stat@state$n <- stat@state$n + new_len
  
  invisible(stat)
}

S7::method(reset, Counter) <- function(object, ...) {
  # Reset count to zero
  object@state$n <- 0L
  object@state$values <- integer(0)
  
  # Reset stream if attached
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  
  invisible(object)
}

S7::method(is_stopped, Counter) <- function(stat, ...) {
  # Counter never stops
  FALSE
}

S7::method(print, Counter) <- function(x, ...) {
  cat("Counter Statistic\n")
  cat("Number of observations:", x@state$n, "\n")
  if (!is.null(x@stream)) {
    cat("Stream attached: Yes\n")
  } else {
    cat("Stream attached: No\n")
  }
  invisible(x)
}

S7::method(value, Counter) <- function(stat, n = 1L, ...) {
  tail(stat@state$values, n = n)
}

S7::method(n_obs, Counter) <- function(stat, ...) {
  stat@state$n
}
