#' @import S7
#' @importFrom stats update
#' @importFrom utils tail
NULL


#' Data Source Abstract Base Class
#'
#' @description
#' Abstract base class for data sources. A data_source provides a unified interface
#' for accessing data from various backends (R objects, databases, files, APIs).
#' Sources are a stateless interface - they don't track position, that's the
#' stream's job.
#'
#' @details
#' Concrete implementations must provide methods for:
#' - `get_n(source, n, from)`: Get n records starting from position 'from'
#' - `get_rest(source, from)`: Get all remaining records from position 'from'
#' - `get_length(source)`: Get current total length of data source
#'
#' @param description A short description of the data source
#'
#' @export
data_source <- S7::new_class("data_source",
  properties = list(
    description = S7::class_character
  ),
  abstract = TRUE
)

#' Get n records from source
#'
#' @param source A data_source object
#' @param from Starting position, 1-indexed
#' @param n Number of records to retrieve
#' @param ... Additional arguments passed to methods
#' @return Vector of at most `n` records; empty if `from` is past the end of
#'   the source
#' @export
get_n <- S7::new_generic("get_n", "source", function(source, from, n, ...) {
  S7::S7_dispatch()
})

#' Get remaining records from source
#'
#' @param source A data_source object
#' @param from Starting position, 1-indexed
#' @param ... Additional arguments passed to methods
#' @return Vector of remaining records; empty if `from` is past the end of
#'   the source
#' @export
get_rest <- S7::new_generic("get_rest", "source", function(source, from, ...) {
  S7::S7_dispatch()
})

#' Get current length of source
#'
#' @param source A data_source object
#' @param ... Additional arguments passed to methods
#' @return Integer length of data source
#' @export
get_length <- S7::new_generic("get_length", "source", function(source, ...) {
  S7::S7_dispatch()
})


#' Data Stream Class
#'
#' @description
#' Class for data streams. A stream manages the flow of data from a data_source to a
#' process, maintaining state about position and optionally transforming records.
#'
#' @details
#' A stream:
#' - Wraps a data_source and tracks the current position
#' - Optionally transforms records via a transformation function
#' - Provides a stateful interface for fetching unseen data
#'
#' Concrete implementations must provide methods for:
#' - `fetch(stream)`: Fetch new records, transform, and update position state
#' - `reset(stream)`: Reset stream state to initial position
#'
#' @param source A [data_source] object
#' @param current_idx Position of the first record to fetch, 1-indexed
#' @param transform_records Function applied to each batch of fetched records
#'
#' @examples
#' 
#' x <- c(0, 1, 0, 0, 1, 1)
#' src <- vector_source(x)
#' s <- stream(source = src, transform_records = function(x) x + 1)
#' fetch(s) # Returns c(1, 2, 1, 1, 2, 2)
#' fetch(s) # Returns numeric(0) since no new data
#' x <- c(x, 0, 1)
#' fetch(s) # Returns c(1, 2)
#' 
#' @export
stream <- S7::new_class("stream",
  properties = list(
    source = data_source,
    transform_records = S7::class_function,  # Function to transform each record
    state = S7::class_environment # For tracking internal state (index, etc)
  ),
  constructor = function(source, current_idx = 1L, transform_records = identity) {
    state <- new.env(parent = emptyenv())
    state$current_idx <- current_idx

    S7::new_object(
      S7::S7_object(),
      source = source,
      transform_records = transform_records,
      state = state
    )
  }
)

#' Fetch new data from stream
#'
#' @param stream A stream object
#' @param ... Additional arguments passed to methods
#' @return Transformed records fetched from the stream's current position
#' @export
fetch <- S7::new_generic("fetch", "stream", function(stream, ...) {
  S7::S7_dispatch()
})

S7::method(fetch, stream) <- function(stream, ...) {
  current_idx <- stream@state$current_idx

  # A single read, so a source that grows between calls can't be seen in two
  # different states. Empty (but correctly typed) once the source is exhausted.
  raw_data <- get_rest(stream@source, from = current_idx)

  # Update state to reflect we've consumed this data
  stream@state$current_idx <- current_idx + length(raw_data)

  # Transform and return
  stream@transform_records(raw_data)
}

#' Reset object to initial state
#'
#' @param object A stream or process object
#' @param ... Additional arguments passed to methods
#' @return The object (invisibly), with state reset
#' @export
reset <- S7::new_generic("reset", "object", function(object, ...) {
  S7::S7_dispatch()
})

S7::method(reset, stream) <- function(object, ...) {
  # Reset stream position to beginning
  object@state$current_idx <- 1L
  invisible(object)
}

#' Process Abstract Base Class
#'
#' @description
#' Abstract base class for sequential statistics: processes whose value is
#' updated as data arrive. A process consumes data and
#' produces sequential statistics, decisions,
#' or estimates.
#'
#' @details
#' A process can operate in two modes:
#' 1. Direct data feed: User calls `update(process, new_x = data)`
#' 2. Stream-based: the process has an associated stream, user calls `update(process)`
#'
#' Concrete implementations must provide methods for:
#' - `update(process, ...)`: Update internal state with new data
#' - `reset(process)`: Reset to initial state
#' - `is_stopped(process)`: Check if procedure has reached a stopping condition
#'
#' Common attributes across implementations:
#' - decision/result: Current state of the analysis
#' - history: Record of sequential statistics over time
#'
#' @param stream Optional [stream] to fetch data from, `NULL` if data are fed
#'   directly
#' @param description A short description of the procedure
#' @param state Environment holding the procedure's mutable state
#'
#' @name process
#' @export
process <- S7::new_class("process",
  properties = list(
    stream = S7::class_any,  # Optional stream object, NULL if direct feed
    description = S7::class_character,
    state = S7::class_environment
  ),
  abstract = TRUE
)

#' Update a process with new data
#'
#' @description
#' Stats are updated with methods for the [stats::update()] generic, so that
#' seqan does not mask it.
#'
#' @param object A process object
#' @param new_x New data to feed directly. If `NULL` (the default), unseen data
#'   are fetched from the process's stream.
#' @param ... Additional arguments (unused)
#' @return The process (invisibly), with its state updated
#' @name update.process
#' @aliases update
NULL

# New data for an update: `new_x` if given, otherwise whatever is unseen on the
# process's stream.
new_data <- function(process, new_x = NULL) {
  if (!is.null(new_x)) {
    return(new_x)
  }
  if (is.null(process@stream)) {
    stop("You must provide `new_x` when no stream is available.")
  }
  fetch(process@stream)
}

#' Check if procedure has stopped
#'
#' @param process A process object
#' @param ... Additional arguments passed to methods
#' @return Logical indicating if stopping condition reached
#' @export
is_stopped <- S7::new_generic("is_stopped", "process")


#' Get the statistic value(s)
#' 
#' @param process A process object
#' @param n Number of historical values to retrieve
#' @param ... Additional arguments passed to methods
#' @return The value(s) taken by the statistic
#' @export
value <- S7::new_generic("value", "process", function(process, n = 1L, ...) {
  S7::S7_dispatch()
})


#' The number of data points processed so far
#' 
#' @param process A process object
#' @param ... Additional arguments passed to methods
#' @return Integer count of data points processed
#' @export
n_obs <- S7::new_generic("n_obs", "process", function(process, ...) {
  S7::S7_dispatch()
})


#' Sequential Test Abstract Base Class
#'
#' @description
#' Abstract base class for sequential hypothesis tests. A sequential_test extends process
#' with decisions. A decision indicates whether to continue sampling, reject
#' the null hypothesis, or accept the null hypothesis.
#'
#' @details
#' A sequential_test provides additional generics and attributes specific to hypothesis
#' testing, including:
#' - `decision(test)`: Returns the current decision (`"continue"`,
#'   `"reject_H0"` or `"accept_H0"`)
#' - Test-specific stopping rules based on evidence accumulation
#'
#' Common test attributes:
#' - alpha: Type I error rate
#' - beta: Type II error rate
#'
#' @inheritParams process
#'
#' @name sequential_test
#' @export
sequential_test <- S7::new_class("sequential_test",
  parent = process,
  abstract = TRUE
)

#' Get the current test decision
#'
#' @param test A sequential_test object
#' @param ... Additional arguments passed to methods
#' @return Character string indicating the current decision:
#'   `"continue"` (insufficient evidence), `"reject_H0"` (reject the null
#'   hypothesis), or `"accept_H0"` (accept the null hypothesis)
#' @export
decision <- S7::new_generic("decision", "test", function(test, ...) {
  S7::S7_dispatch()
})

#' Get the stopping time of a sequential test
#'
#' @param test A sequential_test object
#' @param ... Additional arguments passed to methods
#' @return Integer giving the number of observations processed when the test
#'   stopped, or \code{NA} if the test has not yet stopped
#' @export
stopping_time <- S7::new_generic("stopping_time", "test", function(test, ...) {
  S7::S7_dispatch()
})
