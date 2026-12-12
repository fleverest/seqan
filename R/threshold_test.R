#' @include base_classes.R records.R
NULL

#' Threshold Test Abstract Base Class
#'
#' @description
#' Abstract base class for sequential tests that add up one log-scale increment
#' per record and stop the first time the running total crosses a threshold.
#' [sprt] and [product_process] are built on it.
#'
#' @details
#' A threshold_test keeps a running total of the increments returned by
#' [log_increments()]. The first time the total is at or above
#' `upper_threshold` the decision becomes `"reject_H0"`; the first time it is
#' at or below a finite `lower_threshold` the decision becomes `"accept_H0"`.
#' After that the decision and stopping time are frozen, but further data still
#' update the running total.
#'
#' The running total is absorbed by the first infinite value it takes: once it
#' is `Inf` (or `-Inf`) it stays there, whatever comes later.
#'
#' The running total starts at zero, so `value(test)` is defined before any
#' data. `value(test, n)` gives the totals after each of the last `n` records,
#' so `value(test, Inf)` is the whole path, which is empty before any data.
#'
#' Concrete implementations must provide a method for
#' `log_increments(test, new_x)`. Methods for `update()`, `reset()`,
#' `is_stopped()`, `decision()`, `stopping_time()`, `n_obs()` and `value()` are
#' inherited.
#'
#' @inheritParams process
#' @param lower_threshold Lower (accept) threshold on the log scale; `-Inf` for
#'   a test that can never accept the null hypothesis
#' @param upper_threshold Upper (reject) threshold on the log scale
#'
#' @export
threshold_test <- S7::new_class("threshold_test",
  parent = sequential_test,
  properties = list(
    lower_threshold = S7::class_numeric,
    upper_threshold = S7::class_numeric
  ),
  abstract = TRUE
)

#' Log-scale increments for new records
#'
#' @description
#' The extension point of [threshold_test]: how much each new record adds to the
#' running total.
#'
#' @param test A threshold_test object
#' @param new_x New records: a vector, or a matrix or data frame with one
#'   record per row
#' @param ... Additional arguments passed to methods
#' @return Numeric vector with one increment per record
#' @export
log_increments <- S7::new_generic(
  "log_increments", "test",
  function(test, new_x, ...) {
    S7::S7_dispatch()
  }
)

# The mutable state shared by all threshold tests.
threshold_state <- function() {
  state <- new.env(parent = emptyenv())
  reset_threshold_state(state)
  state
}

reset_threshold_state <- function(state) {
  state$log_value <- 0 # Running total of the increments
  state$history <- numeric(0) # Running total after each record
  state$n <- 0L
  state$stopping_time <- NA_integer_
  state$decision <- "continue"
  # Used only by tests that score records in batches (see product_process)
  state$records <- NULL # Every record received, scored or not
  state$n_scored <- 0L # How many of them belong to completed batches
  state$current <- NULL # The batch now being filled
  state$batches <- list() # Completed batches
  invisible(state)
}

# Running totals after each increment, starting from `start`. The first
# infinite total is absorbing, so that e.g. an infinite e-value followed by a
# zero one stays infinite rather than becoming NaN.
accumulate <- function(start, increments) {
  totals <- cumsum(c(start, increments))
  absorbed <- which(!is.finite(totals))
  if (length(absorbed) > 0L) {
    first <- absorbed[1L]
    totals[first:length(totals)] <- totals[first]
  }
  totals[-1L]
}

check_increments <- function(increments, n_new, what = "increment") {
  if (!is.numeric(increments) || length(increments) != n_new) {
    stop(
      sprintf(
        "Expected one %s per record (%d), but got %s of length %d.",
        what, n_new, class(increments)[1L], length(increments)
      ),
      "\nFunctions applied to a batch of records must be vectorised over it.",
      call. = FALSE
    )
  }
  if (anyNA(increments)) {
    stop(sprintf("Got a missing or undefined %s.", what), call. = FALSE)
  }
  invisible(increments)
}

#' @rdname update.process
#' @usage NULL
S7::method(update, threshold_test) <- function(object, new_x = NULL, ...) {
  update_threshold_test(object, new_x)
}

update_threshold_test <- function(test, new_x = NULL) {
  state <- test@state

  new_x <- new_data(test, new_x)
  if (n_records(new_x) == 0L) {
    return(invisible(test))
  }

  # All or nothing: if anything fails part-way, put the state back as it was
  snapshot <- as.list.environment(state, all.names = TRUE)
  done <- FALSE
  on.exit(
    if (!done) {
      rm(list = ls(state, all.names = TRUE), envir = state)
      list2env(snapshot, envir = state)
    }
  )
  consume(test, new_x)
  done <- TRUE

  invisible(test)
}

# Take in new records. By default all of them are scored at once with
# `log_increments()`; tests that must work through the records in order
# override this and call `record_increments()` as they go.
consume <- S7::new_generic("consume", "test", function(test, new_x, ...) {
  S7::S7_dispatch()
})

S7::method(consume, threshold_test) <- function(test, new_x, ...) {
  increments <- log_increments(test, new_x)
  check_increments(increments, n_records(new_x))
  record_increments(test, increments)
}

# Add increments (one per record) to the running total, and note the first
# threshold crossing if the test has not already stopped.
record_increments <- function(test, increments) {
  n_new <- length(increments)
  if (n_new == 0L) {
    return(invisible(test))
  }
  state <- test@state
  totals <- accumulate(state$log_value, increments)

  state$history <- c(state$history, totals)
  state$log_value <- totals[n_new]

  if (state$decision == "continue") {
    rejects <- totals >= test@upper_threshold
    accepts <- is.finite(test@lower_threshold) &
      totals <= test@lower_threshold
    crossed <- which(rejects | accepts)
    if (length(crossed) > 0L) {
      first <- crossed[1L]
      state$decision <- if (rejects[first]) "reject_H0" else "accept_H0"
      state$stopping_time <- state$n + first
    }
  }
  state$n <- state$n + n_new

  invisible(test)
}

S7::method(reset, threshold_test) <- function(object, ...) {
  reset_threshold_state(object@state)

  # Reset stream if attached
  if (!is.null(object@stream)) {
    reset(object@stream)
  }

  invisible(object)
}

S7::method(is_stopped, threshold_test) <- function(process, ...) {
  decision(process) != "continue"
}

S7::method(decision, threshold_test) <- function(test, ...) {
  test@state$decision
}

S7::method(stopping_time, threshold_test) <- function(test, ...) {
  test@state$stopping_time
}

S7::method(n_obs, threshold_test) <- function(process, ...) {
  process@state$n
}

# The running total on the log scale: the current one for n = 1, which is
# defined (as zero) before any data, or the totals after each of the most
# recent n records.
log_values <- function(test, n = 1L) {
  if (n == 1L) test@state$log_value else tail(test@state$history, n = n)
}

S7::method(value, threshold_test) <- function(process, n = 1L, ...) {
  log_values(process, n)
}

# Shared lines of the print methods
print_threshold_test <- function(x) {
  cat("Number of observations:", x@state$n, "\n")
  if (is_stopped(x)) cat("Stopping time:", x@state$stopping_time, "\n")
  cat("Decision:", decision(x), "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
}
