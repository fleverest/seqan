#' @include base_classes.R stopping_rule.R
NULL

#' Stop a process at a stopping time
#'
#' @description
#' The process that follows `process` up to a stopping time and stays at the
#' value it had there from then on. `B <- stopped(A, stopping_time = tau)` is
#' \deqn{B_t = A_{t \wedge \tau}}{B_t = A_min(t, tau)}
#'
#' @details
#' A stopped e-process is still an e-process, whatever the stopping time. This
#' is what lets stopped e-processes be combined: for instance, the minimum of
#' several e-processes each stopped when it first reaches `1 / alpha` (see
#' [min_process()]) reaches `1 / alpha` once every one of them has done so at
#' some point, not only when all are above it at once.
#'
#' The stopped process is a view of `process`, not a copy. Updating either
#' one updates both, and the original keeps moving after the stopping time.
#' `n_obs()` counts every observation, including those after the stopping
#' time. Arguments such as `log = TRUE` are understood by `value()` whenever
#' they are by `process`. `stopping_time()` of a stopped process is the
#' observation at which it stopped, or `NA` if it has not yet.
#'
#' @param process A [process]
#' @param stopping_time A [stopping_rule] giving the stopping time, such as
#'   `above(20)`
#'
#' @return A process.
#'
#' @examples
#' # H0: a coin is fair, against heads having probability 0.7
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#' ep <- product_process(lr)
#' frozen <- stopped(ep, stopping_time = above(20))
#'
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#'
#' stopping_time(frozen)
#' value(ep)      # still moving
#' value(frozen)  # the value at the stopping time
#'
#' @export
stopped <- S7::new_class("stopped",
  parent = process,
  properties = list(
    process = process,
    stopping_time = stopping_rule
  ),
  constructor = function(process, stopping_time) {
    check_process(process)
    check_rule(stopping_time, "stopping_time")
    S7::new_object(
      S7::S7_object(),
      process = process,
      stopping_time = stopping_time,
      stream = NULL,
      description = paste0(
        process@description, ", stopped when ", stopping_time@label
      ),
      state = no_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, stopped) <- function(object, new_x = NULL, ...) {
  update_leaves(object, new_x)
}

S7::method(reset, stopped) <- function(object, ...) reset_leaves(object)

S7::method(leaves, stopped) <- function(process, ...) leaves(process@process)

S7::method(n_obs, stopped) <- function(process, ...) n_obs(process@process)

S7::method(initial, stopped) <- function(process, log = FALSE, ...) {
  initial(process@process, log = log)
}

# The observation at which the process stopped, or NA if it has not yet. Kept
# up to date as described under "Incremental paths" in base_classes.R: the
# state holds the stopping time (`time`) and how many observations the rule
# has been tried on (`checked`), so that the rule is asked only about the
# observations since, and not at all once it has fired. The values themselves
# are not stored, but read from the process underneath.
stopped_at <- function(process) {
  state <- process@state
  if (identical(state$version, data_version$count)) {
    return(state$time)
  }
  inner <- process@process
  seen <- epoch(inner)
  t <- n_obs(inner)
  restart <- !identical(state$resets, data_version$resets) ||
    !identical(state$seen, seen) || t < state$checked
  time <- if (restart) NA_integer_ else state$time
  checked <- if (restart) 0L else state$checked
  if (is.na(time) && (t > checked || restart)) {
    time <- process@stopping_time@first(inner, checked + 1L)
  }

  # Nothing has been changed up to here
  if (restart) {
    state$epoch <- new_epoch()
  }
  state$time <- time
  state$checked <- t
  state$seen <- seen
  state$resets <- data_version$resets
  state$version <- data_version$count
  time
}

S7::method(epoch, stopped) <- function(process, ...) {
  stopped_at(process)
  process@state$epoch
}

S7::method(path, stopped) <- function(process, log = FALSE, ...) {
  time <- stopped_at(process)
  values <- path(process@process, log = log)
  if (!is.na(time) && time < length(values)) {
    values[time:length(values)] <- values[time]
  }
  values
}

S7::method(path_range, stopped) <- function(process, from, to, log = FALSE,
                                            ...) {
  time <- stopped_at(process)
  inner <- process@process
  if (is.na(time) || time >= to) {
    return(path_range(inner, from, to, log = log))
  }
  values <- path_range(inner, from, to, log = log)
  if (is_tabular(values)) {
    return(take_records(path(process, log = log), from:to))
  }
  frozen <- max(time, from) - from + 1L
  values[frozen:length(values)] <- path_range(inner, time, time, log = log)
  values
}

S7::method(stopping_time, stopped) <- function(x, ...) {
  as.integer(stopped_at(x))
}

# Whether the stopping time has passed is known from the earlier values
S7::method(predictable, stopped) <- function(process, ...) {
  predictable(process@process)
}

S7::method(value, stopped) <- function(process, n = 1L, log = FALSE, ...) {
  value_from_path(process, n = n, log = log)
}

S7::method(print, stopped) <- function(x, ...) {
  time <- stopped_at(x)
  cat("Stopped process\n")
  cat("Process:", x@process@description, "\n")
  cat("Stopped when:", x@stopping_time@label, "\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  cat("Stopping time:", if (is.na(time)) "not reached" else time, "\n")
  invisible(x)
}
