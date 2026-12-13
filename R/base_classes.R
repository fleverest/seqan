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
  data_changed()
  data_version$resets <- data_version$resets + 1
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
#' In the notation of `vignette("notation")`, a process \eqn{A} is a sequence
#' \eqn{A_1, A_2, \dots} in which \eqn{A_t} depends only on the first
#' \eqn{t} observations \eqn{X_1, \dots, X_t}. `value(A)` is \eqn{A_t} for
#' the current \eqn{t}, `n_obs(A)` is \eqn{t}, and `value(A, Inf)` is the
#' path \eqn{A_1, \dots, A_t}. Before any data, `value(A)` is the starting
#' value \eqn{A_0}, where there is one.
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
  # Every process that receives data gets it through here
  data_changed()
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
  S7::S7_dispatch()
})

S7::method(path, process) <- function(process, log = FALSE, ...) {
  values <- value(process, Inf)
  if (log) log(values) else values
}

# A count of every time data has reached, or been cleared from, any process.
# A process with no data of its own is up to date for as long as this count
# has not moved since it last looked at the processes it is built from.
data_version <- new.env(parent = emptyenv())
data_version$count <- 0
# How many times anything has been reset: after a reset, data cannot be
# assumed to continue what came before
data_version$resets <- 0
# How many epochs have been handed out (see "Incremental paths" below)
data_version$epochs <- 0

data_changed <- function() {
  data_version$count <- data_version$count + 1
  invisible(NULL)
}

# Incremental paths -----------------------------------------------------------
#
# A process built from other processes (a "composite") does not work its path
# out afresh from all the data each time some arrive. It keeps what it has
# already worked out and adds the values for the new observations only, at a
# cost proportional to the number of new observations. Three internal
# generics make that possible, and safe.
#
# * path_range(process, from, to, log) is path(process, log)[from:to], without
#   building the whole path. `from <= to`, and both are observations the
#   process has seen. A composite reads the new part of its inputs with this.
#
# * epoch(process) brings the process up to date with the data and returns a
#   token saying which "edition" of its path that is. The contract:
#
#     if epoch(p) is identical() to what it was at an earlier moment, the path
#     of p now begins with the whole of its path at that moment.
#
#   So a consumer that remembers the epoch of each of its inputs can tell "my
#   input only grew" (same token: extend) from "my input's past may have
#   changed" (new token: discard everything carried and start again from the
#   first observation) with one identical() per input, and no comparison of
#   paths. A process hands out a new token (new_epoch()) only when its earlier
#   values may have changed, which is in exactly three cases:
#
#     1. Something was reset. Every composite compares `data_version$resets`
#        with its value when it last started, and starts again if it has
#        moved, whatever was reset. A process that receives data itself (a
#        leaf) has that count as its epoch: its past changes in no other way.
#     2. One of its inputs has a new epoch.
#     3. It recomputed its whole path (combine(vectorised = TRUE), whose
#        function sees whole paths and may make earlier values depend on later
#        ones) and the result no longer begins with the path it had before.
#        The old path is compared with the start of the new one, bit for bit.
#        If they agree the epoch is kept, so that the processes downstream of
#        a well-behaved vectorised function still extend.
#
# * The epoch is only ever looked at for the first time after the data
#   change: each composite records `data_version$count` when it is brought up
#   to date (`state$version`) and does nothing while that has not moved.
#
# The fields a composite keeps in its state:
#
#   version   data_version$count when it was last brought up to date
#   resets    data_version$resets when it last started from the beginning
#   seen      the epoch(s) of its input(s) at that time
#   epoch     its own token
#   values, t its stored path, where it stores one (see records.R)
#   carry     whatever it needs to continue from observation t: a running
#             total, the last few values of its input, ...
#
# Nothing in the state is changed until the new values have been worked out,
# so an error raised part-way (by a user's function, say) leaves the process
# as it was, not up to date, and the next read tries again and fails the same
# way.
#
# Which composite does what:
#
#   derived_process (algebra.R)  lag(), running(), per-observation combine()
#       and the summaries of a process store their path and extend it;
#       combine(vectorised = TRUE) stores its path and recomputes it (case 3).
#   product_process (product_process.R)  of a factor process, or applied to
#       `x`: stores the log of its path and extends it.
#   stopped (stopped.R)  stores only whether and when it stopped, and reads
#       its values through to the process underneath.
#   min_process, mean_process (algebra.R)  store nothing but their epoch, and
#       work out any range of values from the same range of their components.

new_epoch <- function() {
  data_version$epochs <- data_version$epochs + 1
  data_version$epochs
}

epoch <- S7::new_generic("epoch", "process")

# A process that receives data itself only ever gains values, until a reset
S7::method(epoch, process) <- function(process, ...) data_version$resets

path_range <- S7::new_generic(
  "path_range", "process",
  function(process, from, to, log = FALSE, ...) {
    S7::S7_dispatch()
  }
)

S7::method(path_range, process) <- function(process, from, to, log = FALSE,
                                            ...) {
  take_records(path(process, log = log), from:to)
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

# The distinct leaves of one process. What a process is built from never
# changes, so they are found once and kept in its state.
own_leaves <- function(object) {
  state <- object@state
  if (is.null(state$leaf_cache)) {
    state$leaf_cache <- distinct_leaves(list(object))
  }
  state$leaf_cache
}

update_leaves <- function(object, new_x = NULL, settle = NULL) {
  found <- own_leaves(object)
  if (is.null(settle)) {
    for (leaf in found) {
      update(leaf, new_x = new_x)
    }
    return(invisible(object))
  }

  # All or nothing: `settle()` takes the new data in straight away, so that a
  # failure (a factor that cannot score them, say) is reported here and not
  # at some later read, and the data are then taken back out
  holders <- lapply(found, function(leaf) leaf@state)
  streams <- Filter(Negate(is.null), lapply(found, function(leaf) leaf@stream))
  holders <- c(holders, lapply(streams, function(stream) stream@state))
  snapshots <- lapply(holders, as.list.environment, all.names = TRUE)
  done <- FALSE
  on.exit(
    if (!done) {
      for (i in seq_along(holders)) {
        rm(list = ls(holders[[i]], all.names = TRUE), envir = holders[[i]])
        list2env(snapshots[[i]], envir = holders[[i]])
      }
      # Anything worked out from the data that were taken back is stale
      data_changed()
      data_version$resets <- data_version$resets + 1
    }
  )
  for (leaf in found) {
    update(leaf, new_x = new_x)
  }
  settle()
  done <- TRUE

  invisible(object)
}

reset_leaves <- function(object) {
  for (leaf in own_leaves(object)) {
    reset(leaf)
  }
  invisible(object)
}

# value() for a process defined through its path.
value_from_path <- function(process, n = 1L, log = FALSE) {
  # The last few values are read on their own, not cut from the whole path
  if (is.numeric(n) && length(n) == 1L && is.finite(n) && n >= 1 &&
        n == trunc(n)) {
    t <- n_obs(process)
    if (t >= 1L) {
      values <- path_range(process, max(t - n + 1L, 1L), t, log = log)
      if (!is_tabular(values)) {
        return(values)
      }
    }
  }
  values <- path(process, log = log)
  if (n == 1L && length(values) == 0L) {
    return(initial(process, log = log))
  }
  tail(values, n = n)
}

# State for a process that keeps none of its own.
no_state <- function() new.env(parent = emptyenv())

# Predictability --------------------------------------------------------------

#' Is a process predictable?
#'
#' @description
#' A process \eqn{A} is predictable when \eqn{A_t} depends only on the earlier
#' observations \eqn{X_1, \dots, X_{t-1}}, and not on \eqn{X_t}: its value at
#' each observation is known before that observation is seen. Anything a bet
#' on the next observation uses, other than the observation itself, must be
#' predictable.
#'
#' `predictable()` works this out from how a process was built:
#'
#' - [`lag()`][lag.process] of any process is predictable.
#' - [counter()] is predictable, because it does not depend on the data.
#' - [observations()], and any process that is fed data directly, is not.
#'   Nor is a [batched()] process, which scores what it is given with a
#'   function.
#' - [combine()], [running()], the running summaries, [remaining_mean()],
#'   [product_process()], [stopped()], [min_process()] and
#'   [mean_process()] are predictable when every process they are built from
#'   is.
#'
#' @details
#' `TRUE` means the process is predictable by construction. `FALSE` means only
#' that this could not be shown: a process may be predictable for reasons the
#' structure does not reveal.
#'
#' The check looks at processes, not inside functions. It takes a function
#' given to [combine()] or [running()] to use only the values it is handed. A
#' function that reads the data from elsewhere, or one used with
#' `vectorised = TRUE` that makes a value depend on later ones (`rev`, say),
#' is not predictable whatever this says.
#'
#' A factor is never predictable, since it depends on the current observation.
#' Check the quantities that go into it, not the factor itself.
#'
#' @param process A [process].
#' @param ... Unused.
#' @return `TRUE` or `FALSE`.
#'
#' @examples
#' x <- observations()
#' predictable(x)
#' predictable(running_mean(x))
#' predictable(lag(running_mean(x)))
#'
#' # A guess at the mean built from lagged summaries is predictable
#' guess <- combine(
#'   \(total, seen) (1 + total) / (2 + seen),
#'   lag(running_sum(x)), lag(counter(x))
#' )
#' predictable(guess)
#'
#' # The bet made from it is not: it also uses the observation
#' bet <- combine(\(x, p) ifelse(x == 1, p, 1 - p) / 0.5, x, guess)
#' predictable(bet)
#'
#' @export
predictable <- S7::new_generic("predictable", "process", function(process, ...) {
  S7::S7_dispatch()
})

# Unless shown otherwise: a process fed data directly depends on that data
S7::method(predictable, process) <- function(process, ...) FALSE

all_predictable <- function(processes) {
  all(vapply(processes, predictable, logical(1)))
}
