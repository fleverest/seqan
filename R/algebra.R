#' @include base_classes.R records.R combine.R running.R counter.R
NULL

#' Build processes from other processes
#'
#' @description
#' Four small operations for making a process out of others. Together with
#' the running summaries ([running_sum()], [running_mean()],
#' [remaining_mean()], [counter()]) and [product_process()], they are enough
#' to write most sequential tests as a short formula.
#'
#' - `observations()`: the data themselves, as a process. Its value after
#'   each observation is that observation.
#' - [`lag()`][lag.process]: a process as it stood *before* each observation.
#'   Its first value is the starting value of the process it is given, and
#'   from then on it is one observation behind.
#' - `combine()`: a function of the values of several processes at the same
#'   moment, observation by observation.
#' - `running()`: a running summary you define, by saying how the summary
#'   changes with each new value.
#'
#' @details
#' A process built this way keeps no data of its own. Its values are worked
#' out, when asked for, from the processes it was built from, and so on down
#' to the processes that receive data, normally a single `observations()`.
#' `update()` on any process passes the new data to the processes underneath
#' that receive data, each of which gets it once.
#'
#' `lag()` is what makes a quantity usable in a test. A bet on the next
#' observation may depend on anything seen before it, but not on the
#' observation itself: `lag(running_mean(x))` is the mean of the observations
#' *before* the current one, and so is a fair thing to base that bet on.
#'
#' By default `combine()` calls `f` once per observation, with one value from
#' each process, so any function of single values works: `combine(min, a, b)`
#' is the smaller of `a` and `b` at each observation. With
#' `vectorised = TRUE`, `f` is called once with the whole paths and must
#' return one value per observation, which is much faster for long paths but
#' needs a vectorised function (`pmin`, not `min`).
#'
#' The processes given to `combine()` are passed to `f` in order, or by name
#' if they are named.
#'
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(process, new_x = data)`
#' @param f For `combine()`, a function of one value from each process (or of
#'   their whole paths, with `vectorised = TRUE`). For `running()`, a function
#'   of the summary so far and the new value, returning the new summary.
#' @param ... The processes to combine, or a single list of them.
#' @param vectorised Whether `f` takes whole paths and returns one value per
#'   observation.
#' @param x A [process].
#' @param start The value of the summary before any data.
#'
#' @return A [process].
#'
#' @examples
#' x <- observations()
#' total <- running_sum(x)
#' before <- lag(total)
#' both <- combine(\(x, before) x + before, x, before)
#'
#' update(both, new_x = c(1, 0, 1, 1))
#'
#' value(x, Inf)       # the data
#' value(total, Inf)   # the sum so far
#' value(before, Inf)  # the sum before each observation
#' value(both, Inf)    # the two added together: the sum again
#'
#' # A running summary of your own: an exponentially weighted mean
#' recent <- running(x, \(mean, x) 0.9 * mean + 0.1 * x, start = 0.5)
#' value(recent, Inf)
#'
#' # The value before any data comes from the starting values
#' reset(both)
#' value(before)
#' value(recent)
#'
#' @name process_algebra
NULL

is_stream <- function(x) S7::S7_inherits(x, stream)

is_process <- function(x) S7::S7_inherits(x, process)

# `...` as a list of processes, allowing them to be given as one list.
as_process_list <- function(...) {
  processes <- list(...)
  if (length(processes) == 1L && is.list(processes[[1L]]) &&
        !S7::S7_inherits(processes[[1L]])) {
    processes <- processes[[1L]]
  }
  for (component in processes) {
    check_process(component, "...")
  }
  processes
}

# The data themselves ---------------------------------------------------------

#' @rdname process_algebra
#' @export
observations <- S7::new_class("observations",
  parent = process,
  constructor = function(stream = NULL) {
    state <- new.env(parent = emptyenv())
    state$records <- NULL
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Observations",
      state = state
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, observations) <- function(object, new_x = NULL, ...) {
  new_x <- new_data(object, new_x)
  if (n_records(new_x) > 0L) {
    object@state$records <- bind_records(object@state$records, new_x)
  }
  invisible(object)
}

S7::method(reset, observations) <- function(object, ...) {
  object@state$records <- NULL
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  invisible(object)
}

S7::method(n_obs, observations) <- function(process, ...) {
  n_records(process@state$records)
}

S7::method(path, observations) <- function(process, log = FALSE, ...) {
  records <- process@state$records
  if (is.null(records)) {
    return(numeric(0))
  }
  if (log) log(records) else records
}

S7::method(initial, observations) <- function(process, log = FALSE, ...) NA

S7::method(value, observations) <- function(process, n = 1L, ...) {
  records <- process@state$records
  total <- n_records(records)
  if (total == 0L) {
    return(if (n == 1L) NA else numeric(0))
  }
  take_records(records, seq.int(max(total - n + 1, 1), total))
}

S7::method(print, observations) <- function(x, ...) {
  cat("Observations\n")
  cat("Number of observations:", n_obs(x), "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  invisible(x)
}

# Processes worked out from other processes -----------------------------------

# A process with no data of its own. `compute` turns the paths of its inputs
# into its own path, and `start` turns their starting values into its own.
derived_process <- S7::new_class("derived_process",
  parent = process,
  properties = list(
    inputs = S7::class_list,
    compute = S7::class_function,
    start = S7::class_function
  )
)

derive <- function(inputs, compute, start, description) {
  derived_process(
    inputs = inputs,
    compute = compute,
    start = start,
    stream = NULL,
    description = description,
    state = no_state()
  )
}

#' @rdname update.process
#' @usage NULL
S7::method(update, derived_process) <- function(object, new_x = NULL, ...) {
  update_leaves(object, new_x)
}

S7::method(reset, derived_process) <- function(object, ...) {
  reset_leaves(object)
}

S7::method(leaves, derived_process) <- function(process, ...) {
  distinct_leaves(process@inputs)
}

S7::method(n_obs, derived_process) <- function(process, ...) {
  # All the processes underneath share one clock, so any one of them will do
  n_obs(process@inputs[[1L]])
}

S7::method(path, derived_process) <- function(process, log = FALSE, ...) {
  # Worked out once for each state of the data, however many routes lead here
  # and however often it is asked for
  state <- process@state
  if (!identical(state$version, data_version$count)) {
    shared_clock(process@inputs)
    state$values <- process@compute(lapply(process@inputs, path))
    state$version <- data_version$count
  }
  if (log) log(state$values) else state$values
}

S7::method(initial, derived_process) <- function(process, log = FALSE, ...) {
  value <- process@start(lapply(process@inputs, initial))
  if (log) log(value) else value
}

S7::method(value, derived_process) <- function(process, n = 1L, log = FALSE,
                                               ...) {
  value_from_path(process, n = n, log = log)
}

S7::method(print, derived_process) <- function(x, ...) {
  cat(x@description, "\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  invisible(x)
}

# A path that is a plain vector, as the arithmetic here needs.
check_vector_path <- function(values, what) {
  if (is_tabular(values)) {
    stop(
      sprintf("%s needs a process of single values, not rows of a table.", what),
      "\nUse combine() to turn each row into a number first.",
      call. = FALSE
    )
  }
  invisible(values)
}

check_numeric_path <- function(values, what) {
  check_vector_path(values, what)
  if (!is.numeric(values) && !is.logical(values)) {
    stop(sprintf("%s needs a process of numbers.", what), call. = FALSE)
  }
  if (anyNA(values)) {
    stop(sprintf("%s cannot take missing values.", what), call. = FALSE)
  }
  invisible(values)
}

#' @rdname process_algebra
#' @export
combine <- function(f, ..., vectorised = FALSE) {
  if (!is.function(f)) {
    stop("`f` must be a function.", call. = FALSE)
  }
  processes <- as_process_list(...)
  if (length(processes) == 0L) {
    stop("Provide at least one process to combine.", call. = FALSE)
  }

  compute <- if (vectorised) {
    function(paths) {
      n <- n_records(paths[[1L]])
      values <- do.call(f, paths)
      if (length(values) != n) {
        stop(
          sprintf(
            "`f` returned %d values for %d observations.",
            length(values), n
          ),
          "\nWith `vectorised = TRUE` it must return one value per ",
          "observation.",
          call. = FALSE
        )
      }
      values
    }
  } else {
    function(paths) {
      n <- n_records(paths[[1L]])
      values <- if (any(vapply(paths, is_tabular, logical(1)))) {
        lapply(seq_len(n), function(i) {
          do.call(f, lapply(paths, take_records, i))
        })
      } else {
        .mapply(f, paths, NULL)
      }
      if (any(lengths(values) != 1L)) {
        stop("`f` must return a single value at each observation.",
             call. = FALSE)
      }
      if (n == 0L) numeric(0) else unlist(values)
    }
  }

  start <- function(initials) {
    value <- tryCatch(do.call(f, initials), error = function(e) NA)
    if (length(value) == 1L) value else NA
  }

  derive(
    processes, compute, start,
    description = sprintf("Combination of %d processes", length(processes))
  )
}

#' A process as it stood before each observation
#'
#' @description
#' `lag(x)` is the process `x` one observation behind: its value after each
#' observation is the value `x` had before it. Its first value is the starting
#' value of `x`. With `k`, it is `k` observations behind, as
#' `lag(x, k = 2)`.
#'
#' This is what makes a quantity usable in a test. A bet on the next
#' observation may depend on anything seen before it, but not on the
#' observation itself: `lag(running_mean(x))` is the mean of the observations
#' *before* the current one, and so is a fair thing to base that bet on.
#'
#' @details
#' This is a method for the [stats::lag()] generic, so that seqan does not
#' mask it. If dplyr is attached, its own `lag()` takes precedence: call
#' `stats::lag()` explicitly there.
#'
#' @param x A [process].
#' @param k How many observations to lag by.
#' @param ... Unused.
#' @return A [process].
#'
#' @examples
#' x <- observations()
#' total <- running_sum(x)
#' update(x, new_x = c(1, 0, 1, 1))
#'
#' value(total, Inf)
#' value(lag(total), Inf)
#' value(lag(total, k = 2), Inf)
#'
#' @seealso [observations()], [combine()] and [running()], the other
#'   operations for building processes.
#' @name lag.process
#' @aliases lag
#' @importFrom stats lag
#' @usage NULL
S7::method(lag, process) <- function(x, k = 1L, ...) {
  if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 1 ||
        k != trunc(k)) {
    stop("`k` must be a positive whole number.", call. = FALSE)
  }
  compute <- function(paths) {
    values <- paths[[1L]]
    check_vector_path(values, "lag()")
    n <- length(values)
    if (n == 0L) {
      return(values)
    }
    c(rep(initial(x), min(k, n)), values[seq_len(max(n - k, 0L))])
  }
  derive(
    list(x), compute,
    start = function(initials) initials[[1L]],
    description = paste0(x@description, ", lagged")
  )
}

#' @rdname process_algebra
#' @export
running <- function(x, f, start) {
  check_process(x, "x")
  if (!is.function(f)) {
    stop("`f` must be a function.", call. = FALSE)
  }
  force(start)
  compute <- function(paths) {
    values <- paths[[1L]]
    check_vector_path(values, "running()")
    steps <- Reduce(f, as.list(values), accumulate = TRUE, start)[-1L]
    if (any(lengths(steps) != 1L)) {
      stop("`f` must return a single value at each observation.",
           call. = FALSE)
    }
    if (length(steps) == 0L) numeric(0) else unlist(steps)
  }
  derive(
    list(x), compute,
    start = function(initials) start,
    description = "Running summary"
  )
}

# Running summaries of a process ----------------------------------------------

# What a summary is asked to summarise: another process, or data it receives
# itself, fed directly or fetched from a stream.
summary_input <- function(x, stream) {
  if (is_process(x)) {
    if (!is.null(stream)) {
      stop("A summary of a process cannot also have a stream.", call. = FALSE)
    }
    return(list(process = x, stream = NULL))
  }
  if (is_stream(x)) {
    if (!is.null(stream)) {
      stop("Give the stream once, as `x` or as `stream`.", call. = FALSE)
    }
    return(list(process = NULL, stream = x))
  }
  if (!is.null(x)) {
    stop("`x` must be a process or a stream.", call. = FALSE)
  }
  list(process = NULL, stream = stream)
}

# Mean and population variance after each value (Welford's update).
running_moments <- function(values) {
  k <- length(values)
  if (k == 0L) {
    return(list(means = numeric(0), variances = numeric(0)))
  }
  counts <- seq_len(k)
  means <- cumsum(values) / counts
  growth <- (values - c(values[1L], means[-k])) * (values - means)
  list(means = means, variances = cumsum(growth) / counts)
}

summarise_process <- function(x, summarise, start, description) {
  derive(
    list(x),
    compute = function(paths) summarise(paths[[1L]]),
    start = function(initials) start,
    description = description
  )
}

#' @rdname running_summaries
#' @export
running_sum <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  of <- input$process
  if (is.null(of)) {
    of <- observations(input$stream)
  }
  summarise_process(
    of,
    function(values) cumsum(check_numeric_path(values, "running_sum()")),
    start = 0, description = "Running sum"
  )
}

#' @rdname running_summaries
#' @export
running_mean <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(running_mean_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(values) {
      running_moments(check_numeric_path(values, "running_mean()"))$means
    },
    start = NaN, description = "Running mean"
  )
}

#' @rdname running_summaries
#' @export
running_variance <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(running_variance_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(values) {
      running_moments(check_numeric_path(values, "running_variance()"))$variances
    },
    start = NaN, description = "Running variance"
  )
}

#' @rdname remaining_mean
#' @export
remaining_mean <- function(x = NULL, pop_size, pop_mean, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(remaining_mean_leaf(
      pop_size = pop_size, pop_mean = pop_mean, stream = input$stream
    ))
  }
  check_population(pop_size, pop_mean)
  summarise_process(
    input$process,
    function(values) {
      check_numeric_path(values, "remaining_mean()")
      n <- seq_along(values)
      if (length(values) > pop_size) {
        stop(
          sprintf(
            "There are %d observations, but the population holds only %d.",
            length(values), pop_size
          ),
          call. = FALSE
        )
      }
      remaining <- (pop_size * pop_mean - cumsum(values)) / (pop_size - n)
      # Nothing is left once the whole population is sampled
      remaining[n == pop_size] <- NaN
      remaining
    },
    start = pop_mean,
    description = "Mean of the unsampled part of a finite population"
  )
}

#' @rdname counter
#' @export
counter <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(counter_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(values) seq_len(n_records(values)),
    start = 0L, description = "Data point counter"
  )
}
