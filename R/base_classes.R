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
#' @return At most `n` records: a vector, or a matrix or data frame with one
#'   record per row. Empty if `from` is past the end of the source.
#' @export
get_n <- S7::new_generic("get_n", "source", function(source, from, n, ...) {
  S7::S7_dispatch()
})

#' Get remaining records from source
#'
#' @param source A data_source object
#' @param from Starting position, 1-indexed
#' @param ... Additional arguments passed to methods
#' @return The remaining records: a vector, or a matrix or data frame with one
#'   record per row. Empty if `from` is past the end of the source.
#' @export
get_rest <- S7::new_generic("get_rest", "source", function(source, from, ...) {
  S7::S7_dispatch()
})

#' Get current length of source
#'
#' @param source A data_source object
#' @param ... Additional arguments passed to methods
#' @return The number of records in the data source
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
#' - Optionally transforms records via a transformation function, which is
#'   given each batch of fetched records (a vector, or a matrix or data frame
#'   with one record per row) and returns what the process should receive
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
  stream@state$current_idx <- current_idx + n_records(raw_data)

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
#' updated as data arrive, such as a count, a running mean or a running
#' product.
#'
#' @details
#' A process can be fed in two ways:
#' 1. Directly: call `update(process, new_x = data)`
#' 2. From a stream: give the process a [stream] and call `update(process)`
#'
#' Concrete implementations must provide methods for:
#' - `update(process, ...)`: Update internal state with new data
#' - `reset(process)`: Reset to initial state
#' - `value(process, n)`: The current value, or the values after each of the
#'   last `n` observations
#' - `n_obs(process)`: The number of observations seen
#'
#' A process on its own never stops. Pair it with a [stopping_rule] to freeze
#' it at a stopping time ([stopped()]) or to test a hypothesis
#' ([sequential_test()]).
#'
#' @param stream Optional [stream] to fetch data from, `NULL` if data are fed
#'   directly
#' @param description A short description of the process
#' @param state Environment holding the process's mutable state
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
#' Processes are updated with methods for the [stats::update()] generic, so
#' that seqan does not mask it.
#'
#' Updating a process built from other processes ([stopped()],
#' [min_process()], [mean_process()]) or a [sequential_test()] passes the data
#' on to the processes underneath, each of which receives it once.
#'
#' @param object A process or a [sequential_test()]
#' @param new_x New data to feed directly. If `NULL` (the default), unseen data
#'   are fetched from the process's stream.
#' @param ... Additional arguments (unused)
#' @return The object (invisibly), with its state updated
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

#' Get the value(s) of a process
#'
#' @param process A process or a [sequential_test()]
#' @param n Number of most recent values to retrieve; `Inf` for the whole path
#' @param ... Additional arguments passed to methods
#' @return The value(s) taken by the process
#' @export
value <- S7::new_generic("value", "process", function(process, n = 1L, ...) {
  S7::S7_dispatch()
})


#' The number of data points processed so far
#'
#' @param process A process or a [sequential_test()]
#' @param ... Additional arguments passed to methods
#' @return Integer count of data points processed
#' @export
n_obs <- S7::new_generic("n_obs", "process", function(process, ...) {
  S7::S7_dispatch()
})


# Internal protocol -----------------------------------------------------------
#
# Stopping rules and the processes built from other processes work with whole
# paths. These generics let them do that without knowing how a process stores
# its values.

# The value after each observation so far, optionally on the log scale.
path <- S7::new_generic("path", "process", function(process, log = FALSE, ...) {
  begin_evaluation()
  on.exit(end_evaluation())
  S7::S7_dispatch()
})

# One evaluation is everything worked out for a single outermost request for
# a path. No data can arrive part-way through one, so a process that is
# reached by several routes need only work its path out once: processes with
# no data of their own remember their path for the evaluation they are in.
evaluation <- new.env(parent = emptyenv())
evaluation$depth <- 0L
evaluation$id <- 0

begin_evaluation <- function() {
  if (evaluation$depth == 0L) {
    evaluation$id <- evaluation$id + 1
  }
  evaluation$depth <- evaluation$depth + 1L
  invisible(NULL)
}

end_evaluation <- function() {
  evaluation$depth <- evaluation$depth - 1L
  invisible(NULL)
}

# Run `expr`, which may ask for several paths, as one evaluation.
as_one_evaluation <- function(expr) {
  begin_evaluation()
  on.exit(end_evaluation())
  expr
}

S7::method(path, process) <- function(process, log = FALSE, ...) {
  values <- value(process, Inf)
  if (log) log(values) else values
}

# The value before any data.
initial <- S7::new_generic(
  "initial", "process",
  function(process, log = FALSE, ...) {
    S7::S7_dispatch()
  }
)

S7::method(initial, process) <- function(process, log = FALSE, ...) {
  start <- value(process)
  if (log) log(start) else start
}

# The processes that actually consume data: the process itself, or for one
# built from others, the ones underneath.
leaves <- S7::new_generic("leaves", "process")

S7::method(leaves, process) <- function(process, ...) list(process)

# Distinct leaves of several processes. Two views of one process share its
# state, and it must be fed (or reset) only once.
distinct_leaves <- function(processes) {
  found <- unlist(lapply(processes, leaves), recursive = FALSE)
  distinct <- list()
  for (leaf in found) {
    seen <- vapply(
      distinct, function(other) identical(other@state, leaf@state), logical(1)
    )
    if (!any(seen)) {
      distinct[[length(distinct) + 1L]] <- leaf
    }
  }
  distinct
}

update_leaves <- function(object, new_x = NULL) {
  for (leaf in distinct_leaves(list(object))) {
    update(leaf, new_x = new_x)
  }
  invisible(object)
}

reset_leaves <- function(object) {
  for (leaf in distinct_leaves(list(object))) {
    reset(leaf)
  }
  invisible(object)
}

# value() for a process defined through its path.
value_from_path <- function(process, n = 1L, log = FALSE) {
  values <- path(process, log = log)
  if (n == 1L && length(values) == 0L) {
    return(initial(process, log = log))
  }
  tail(values, n = n)
}

# State for a process that keeps none of its own.
no_state <- function() new.env(parent = emptyenv())
