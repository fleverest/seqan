#' @include base_classes.R
NULL

#' Running mean and variance
#'
#' @description
#' Processes that track the mean and the variance of the observations seen so
#' far, updated as data arrive without going back over the earlier
#' observations.
#'
#' - `running_mean()`: the mean of the observations so far.
#' - `running_variance()`: their variance.
#'
#' @details
#' Both are computed with Welford's online algorithm, which stays accurate
#' where the textbook "mean of squares minus square of the mean" loses
#' precision.
#'
#' The variance is the *population* variance, which divides by the number of
#' observations `n`. This differs from [stats::var()], which divides by
#' `n - 1`; multiply by `n / (n - 1)` to convert. It is zero after a single
#' observation.
#'
#' Before any data the value of either process is `NaN`, as `mean(numeric(0))`
#' is.
#'
#' Observations must be numeric and are taken one element at a time. Missing
#' values are an error.
#'
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(process, new_x = data)`
#'
#' @examples
#' average <- running_mean()
#' spread <- running_variance()
#'
#' readings <- c(20.1, 19.8, 20.4, 21.0)
#' update(average, new_x = readings)
#' update(spread, new_x = readings)
#'
#' value(average)       # the mean so far
#' value(average, Inf)  # the mean after each reading
#' value(spread)
#'
#' # More readings arrive
#' update(average, new_x = c(20.7, 19.9))
#' value(average)
#'
#' # Watch a growing vector through a stream
#' x <- c(1.5, 2.5, 1.7)
#' average <- running_mean(stream(vector_source(x)))
#' update(average)
#' x <- c(x, 1.0, 1.2)
#' update(average)
#' value(average, Inf)
#'
#' @name running
NULL

# State shared by the running summaries: the count, sum and mean so far, the
# sum of squared deviations from the mean, and the path of the process's own
# value.
running_state <- function() {
  state <- new.env(parent = emptyenv())
  reset_running_state(state)
  state
}

reset_running_state <- function(state) {
  state$n <- 0L
  state$sum <- 0
  state$mean <- NaN
  state$sum_squares <- 0
  state$values <- numeric(0)
  invisible(state)
}

# Take in new observations and return the mean and variance after each one.
# Welford's update, done for the whole batch at once: the sum of squared
# deviations grows by (x - previous mean) * (x - new mean) at each observation.
advance_running <- function(process, new_x) {
  if (is_tabular(new_x) || !is.numeric(new_x)) {
    stop(
      "A running summary needs numeric observations, one per element. ",
      "Use a stream's `transform_records` to turn records into numbers.",
      call. = FALSE
    )
  }
  if (anyNA(new_x)) {
    stop("A running summary cannot take missing values.", call. = FALSE)
  }
  state <- process@state
  k <- length(new_x)
  if (k == 0L) {
    return(list(means = numeric(0), variances = numeric(0)))
  }

  counts <- state$n + seq_len(k)
  means <- (state$sum + cumsum(new_x)) / counts
  previous_means <- c(state$mean, means[-k])
  growth <- (new_x - previous_means) * (new_x - means)
  if (state$n == 0L) {
    growth[1L] <- 0 # A single observation has no spread
  }
  sum_squares <- state$sum_squares + cumsum(growth)

  state$n <- counts[k]
  state$sum <- state$sum + sum(new_x)
  state$mean <- means[k]
  state$sum_squares <- sum_squares[k]

  list(means = means, variances = sum_squares / counts)
}

# The current value for n = 1 (NaN before any data), otherwise the values
# after each of the last n observations.
running_value <- function(process, n = 1L) {
  values <- process@state$values
  if (n == 1L) {
    return(if (length(values) == 0L) NaN else values[length(values)])
  }
  tail(values, n = n)
}

reset_running <- function(object) {
  reset_running_state(object@state)
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  invisible(object)
}

print_running <- function(x, label) {
  cat(label, "\n", sep = "")
  cat("Current value:", format(running_value(x), digits = 4), "\n")
  cat("Number of observations:", x@state$n, "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  invisible(x)
}

#' @rdname running
#' @export
running_mean <- S7::new_class("running_mean",
  parent = process,
  constructor = function(stream = NULL) {
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Running mean",
      state = running_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, running_mean) <- function(object, new_x = NULL, ...) {
  after <- advance_running(object, new_data(object, new_x))
  object@state$values <- c(object@state$values, after$means)
  invisible(object)
}

S7::method(reset, running_mean) <- function(object, ...) reset_running(object)

S7::method(value, running_mean) <- function(process, n = 1L, ...) {
  running_value(process, n)
}

S7::method(n_obs, running_mean) <- function(process, ...) process@state$n

S7::method(print, running_mean) <- function(x, ...) {
  print_running(x, "Running mean")
}

#' @rdname running
#' @export
running_variance <- S7::new_class("running_variance",
  parent = process,
  constructor = function(stream = NULL) {
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Running variance",
      state = running_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, running_variance) <- function(object, new_x = NULL, ...) {
  after <- advance_running(object, new_data(object, new_x))
  object@state$values <- c(object@state$values, after$variances)
  invisible(object)
}

S7::method(reset, running_variance) <- function(object, ...) {
  reset_running(object)
}

S7::method(value, running_variance) <- function(process, n = 1L, ...) {
  running_value(process, n)
}

S7::method(n_obs, running_variance) <- function(process, ...) process@state$n

S7::method(print, running_variance) <- function(x, ...) {
  print_running(x, "Running variance")
}
