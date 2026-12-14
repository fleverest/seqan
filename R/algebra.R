#' @include base_classes.R records.R stopping_rule.R
NULL

#' Build processes from other processes
#'
#' @description
#' Operations for making a process out of others. Together with
#' the running summaries ([running_sum()], [running_mean()],
#' [remaining_mean()], [counter()]) and [product_process()], they are enough
#' to write most sequential tests as a short formula.
#'
#' - `observations()`: the data themselves, as a process. Its value after
#'   each observation is that observation, \eqn{X_t}.
#' - [`lag()`][lag.process]: a process as it stood *before* each observation.
#'   Its first value is the starting value of the process it is given, and
#'   from then on it is one observation behind. `B <- lag(A)` is
#'   \deqn{B_t = A_{t-1}}{B_t = A_(t-1)}
#' - `combine()`: a function of the values of several processes at the same
#'   moment, observation by observation. `C <- combine(f, A, B)` is
#'   \deqn{C_t = f(A_t, B_t)}
#' - `running()`: a running summary you define, by saying how the summary
#'   changes with each new value. `B <- running(A, f, start = b)` is
#'   \deqn{B_0 = b, \quad B_t = f(B_{t-1}, A_t)}{B_0 = b, B_t = f(B_(t-1), A_t)}
#' - `min_process()` and `mean_process()`: the minimum, or a mean with fixed
#'   weights, of several processes after each observation. They are
#'   `combine()` for the two cases that matter most for tests.
#'   `C <- min_process(A, B)` and `C <- mean_process(A, B, weights = w)` are
#'   \deqn{C_t = \min\{A_t, B_t\}}{C_t = min(A_t, B_t)}
#'   \deqn{C_t = w_1 A_t + w_2 B_t}{C_t = w_1 * A_t + w_2 * B_t}
#'
#' @details
#' A process built this way receives no data of its own. Its values are worked
#' out, when asked for, from the processes it was built from, and so on down
#' to the processes that receive data, normally a single `observations()`.
#' Values already worked out are kept, and when more data arrive only the
#' values for the new observations are added.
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
#' return one value per observation. That is much faster when a lot of data
#' arrive at once, but needs a vectorised function (`pmin`, not `min`), and
#' `f` is called again on the whole paths each time more data arrive.
#'
#' The processes given to `combine()` are passed to `f` in order, or by name
#' if they are named.
#'
#' @section Minimum and mean of e-processes:
#' The main use of `min_process()` and `mean_process()` is combining e-processes for several null hypotheses:
#'
#' - **`min_process()`, for intersection-union tests.** If each component is
#'   an e-process for its own null hypothesis, the minimum is an e-process for
#'   the *union* of those nulls: whichever null is true, the minimum is no
#'   larger than that null's e-process. Rejecting when the minimum reaches
#'   `1 / alpha` is a level `alpha` test that rejects only when every
#'   component null is rejected.
#' - **`mean_process()`, for union-intersection tests.** If every component is
#'   an e-process under the *intersection* of the nulls (all of them true at
#'   once), so is their mean with fixed weights. Rejecting when it reaches
#'   `1 / alpha` is a level `alpha` test of the intersection, which can reject
#'   on the strength of a single component.
#'
#' As elsewhere, seqan only does the arithmetic: whether the result is an
#' e-process depends on whether the components are.
#'
#' For an intersection-union test, take the minimum of the *stopped*
#' e-processes, each frozen when it first reaches `1 / alpha`:
#'
#' ```
#' tau <- above(1 / alpha)
#' min_process(
#'   stopped(ep1, stopping_time = tau),
#'   stopped(ep2, stopping_time = tau)
#' )
#' ```
#'
#' The plain minimum reaches `1 / alpha` only if every component is above it
#' at the same moment. The minimum of the stopped processes reaches it once
#' every component has been above it at some point, which happens at least as
#' often, and it is still an e-process because a stopped e-process is one.
#'
#' `mean_process()` is a *mixture*: the wealth is split once, in the
#' proportions given by `weights`, and each share is left to grow. Its weights
#' must be fixed in advance. Choosing them from the data seen so far is not
#' valid: weights that follow whichever component is currently largest would
#' give the running maximum, which is not an e-process.
#'
#' Weights that adapt are a different construction, [rebalanced()], in which
#' the wealth is divided again before each observation. `mean_process()` is
#' the special case of it in which the wealth is never moved: with weights
#' \eqn{\pi_j}, the share in component \eqn{A^{(j)}} before observation
#' \eqn{t} has drifted to
#' \eqn{\pi_j A^{(j)}_{t-1} / \sum_k \pi_k A^{(k)}_{t-1}}, and rebalancing
#' to those proportions changes nothing. The two ask different things of
#' their components. A mean of e-processes is an e-process, whatever they
#' are. Rebalancing uses how each component moves from one observation to
#' the next, and is valid only when each is a test supermartingale, as a
#' product of e-variables is.
#'
#' The components share one clock. `update()` on the combined process passes
#' the same data to every process underneath, each of which receives it once,
#' even if it appears in several components. Each component must have seen the
#' same number of observations whenever a value is asked for, so do not update
#' some components on their own.
#'
#' `value()` of either accepts `log = TRUE`.
#'
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(process, new_x = data)`
#' @param f For `combine()`, a function of one value from each process (or of
#'   their whole paths, with `vectorised = TRUE`). For `running()`, a function
#'   of the summary so far and the new value, returning the new summary.
#' @param ... The processes to combine, or a single list of them. At least
#'   two for `min_process()` and `mean_process()`.
#' @param weights For `mean_process()`, one non-negative weight per process,
#'   summing to 1. Equal weights by default.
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
#' # Two e-processes for two nulls about the same coin flips.
#' # H0a: p = 0.5 and H0b: p = 0.55, each against p = 0.7.
#' against <- function(p0) {
#'   function(x) ifelse(x == 1, 0.7 / p0, 0.3 / (1 - p0))
#' }
#' ep_a <- product_process(against(0.5))
#' ep_b <- product_process(against(0.55))
#'
#' # Intersection-union test: reject "p is 0.5 or 0.55" at level 0.05
#' tau <- above(1 / 0.05)
#' both <- min_process(
#'   stopped(ep_a, stopping_time = tau),
#'   stopped(ep_b, stopping_time = tau)
#' )
#' iut <- sequential_test(both, reject = tau)
#'
#' set.seed(1)
#' update(iut, new_x = rbinom(300, 1, 0.7))
#' stopping_time(tau, ep_a)
#' stopping_time(tau, ep_b)
#' stopping_time(iut)  # once both have been reached
#'
#' # Averaging two bets against the single null p = 0.5
#' bold <- product_process(function(x) ifelse(x == 1, 1.8, 0.2))
#' timid <- product_process(function(x) ifelse(x == 1, 1.2, 0.8))
#' hedged <- mean_process(bold, timid, weights = c(0.25, 0.75))
#' update(hedged, new_x = rbinom(50, 1, 0.7))
#' value(hedged)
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
    # The records received, as a stored path (see records.R)
    store_clear(state)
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
  store_append(object@state, new_x)
  invisible(object)
}

S7::method(reset, observations) <- function(object, ...) {
  store_clear(object@state)
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  invisible(object)
}

S7::method(n_obs, observations) <- function(process, ...) {
  process@state$t
}

S7::method(path, observations) <- function(process, log = FALSE, ...) {
  records <- store_all(process@state)
  if (is.null(records)) {
    return(numeric(0))
  }
  if (log) log(records) else records
}

S7::method(path_range, observations) <- function(process, from, to,
                                                 log = FALSE, ...) {
  records <- store_range(process@state, from, to)
  if (log) log(records) else records
}

S7::method(initial, observations) <- function(process, log = FALSE, ...) NA

S7::method(value, observations) <- function(process, n = 1L, ...) {
  total <- process@state$t
  if (total == 0L) {
    return(if (n == 1L) NA else numeric(0))
  }
  store_range(process@state, max(total - n + 1, 1), total)
}

S7::method(print, observations) <- function(x, ...) {
  cat("Observations\n")
  cat("Number of observations:", n_obs(x), "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  invisible(x)
}

# Processes worked out from other processes -----------------------------------

# A process with no data of its own, worked out from the paths of its inputs
# and kept up to date as described under "Incremental paths" in
# base_classes.R. `start` turns the starting values of the inputs into its
# own. Its values come from one of two functions:
#
# * `extend(carry, new, from, to)` gives the values for observations `from` to
#   `to` only. `new` holds the values of each input for those observations,
#   and `carry` is what the previous call returned as its `carry` (NULL for
#   the first observations). It returns list(values =, carry =), and must not
#   change anything itself: what it returns is stored only once it has
#   returned. Before any data it is called with the (empty) paths of the
#   inputs and `to = 0`, to give the empty path.
# * `compute(paths)` turns the whole paths of the inputs into the whole path.
#   It is called again whenever the inputs have changed.
derived_process <- S7::new_class("derived_process",
  parent = process,
  properties = list(
    inputs = S7::class_list,
    extend = S7::new_union(NULL, S7::class_function),
    compute = S7::new_union(NULL, S7::class_function),
    start = S7::class_function,
    # "inputs": predictable when every input is; "always": whatever they are
    predictable = S7::class_character
  )
)

# How as_mermaid() draws a process: its label, a line of explanation, and whether it
# holds data, accumulates, combines or decides. Returns the process.
drawn_as <- function(process, label, sub, kind) {
  process@state$draw <- list(label = label, sub = sub, kind = kind)
  process
}

derive <- function(inputs, start, description, extend = NULL, compute = NULL,
                   predictable = "inputs") {
  derived_process(
    inputs = inputs,
    predictable = predictable,
    extend = extend,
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
  # Known already if the stored path is up to date
  state <- process@state
  if (identical(state$version, data_version$count)) {
    return(state$t)
  }
  # All the processes underneath share one clock, so any one of them will do
  n_obs(process@inputs[[1L]])
}

# Bring the stored path of a derived process up to date with its inputs.
# Worked out once for each state of the data, however many routes lead here
# and however often it is asked for.
follow_inputs <- function(process) {
  state <- process@state
  if (identical(state$version, data_version$count)) {
    return(invisible(process))
  }
  inputs <- process@inputs
  # Their epochs first: once an input is up to date, it knows its clock
  seen <- lapply(inputs, input_epoch)
  t <- as.integer(input_clock(inputs[[1L]]))
  if (length(inputs) > 1L) {
    t <- as.integer(same_clock(vapply(inputs, input_clock, numeric(1))))
  }
  reset_since <- !identical(state$resets, data_version$resets)
  moved <- !identical(state$seen, seen)

  extend <- process@extend
  if (is.null(extend)) {
    recompute_path(
      state, inputs, process@compute, t, restart = reset_since, moved = moved
    )
  } else {
    extend_path(
      state, inputs, extend, t,
      restart = reset_since || moved || t < state$t
    )
  }
  state$seen <- seen
  state$resets <- data_version$resets
  state$version <- data_version$count
  invisible(process)
}

# What follow_inputs() needs from an input: epoch(), n_obs() once it is up to
# date, and path_range(). Most inputs are themselves derived processes, and
# for those the answers are taken straight from their state, which saves the
# cost of S7 dispatch on every link of the graph at every update.
is_derived <- function(process) inherits(process, "seqan::derived_process")

input_epoch <- function(process) {
  if (is_derived(process)) {
    follow_inputs(process)
    attr(process, "state", exact = TRUE)$epoch
  } else {
    epoch(process)
  }
}

input_clock <- function(process) {
  if (is_derived(process)) {
    attr(process, "state", exact = TRUE)$t
  } else {
    n_obs(process)
  }
}

input_range <- function(process, from, to) {
  if (is_derived(process)) {
    store_range(attr(process, "state", exact = TRUE), from, to)
  } else {
    path_range(process, from = from, to = to)
  }
}

# Add the values for the observations not yet covered, or for all of them
# after a `restart`.
extend_path <- function(state, inputs, extend, t, restart) {
  from <- if (restart) 1L else state$t + 1L
  if (t < from && !restart) {
    return(invisible(state))
  }
  new <- if (t >= from) {
    lapply(inputs, input_range, from = from, to = t)
  } else {
    lapply(inputs, path)
  }
  out <- extend(if (restart) NULL else state$carry, new, from, t)

  # Nothing has been changed up to here
  if (restart) {
    store_clear(state)
    state$carry <- NULL
    state$epoch <- new_epoch()
  }
  if (t >= from) {
    store_append(state, out$values)
    state$carry <- out$carry
  } else {
    state$empty <- out$values
  }
  invisible(state)
}

# Work the whole path out again from the whole paths of the inputs. The epoch
# moves only if the path no longer begins with the path there was before.
recompute_path <- function(state, inputs, compute, t, restart, moved) {
  if (!restart && !moved && identical(t, state$t)) {
    # The inputs are exactly as they were
    return(invisible(state))
  }
  values <- compute(lapply(inputs, path))

  if (restart || is.null(state$epoch) ||
        !begins_with(values, store_all(state), state$t)) {
    state$epoch <- new_epoch()
  }
  if (t == 0L) {
    store_clear(state)
    state$empty <- values
  } else {
    store_set(state, values, t)
  }
  invisible(state)
}

# Do `values` begin with the `t` records of `before`, bit for bit?
begins_with <- function(values, before, t) {
  if (t == 0L) {
    return(TRUE)
  }
  if (n_records(values) < t) {
    return(FALSE)
  }
  if (n_records(values) > t) {
    values <- take_records(values, seq_len(t))
  }
  # num.eq = FALSE: 0 and -0 differ, as they can in what is made from them
  identical(values, before, num.eq = FALSE)
}

# The stored path of a derived process that is up to date.
stored_path <- function(state) {
  if (state$t == 0L) state$empty else store_all(state)
}

S7::method(epoch, derived_process) <- function(process, ...) {
  follow_inputs(process)
  process@state$epoch
}

S7::method(path, derived_process) <- function(process, log = FALSE, ...) {
  follow_inputs(process)
  values <- stored_path(process@state)
  if (log) log(values) else values
}

S7::method(path_range, derived_process) <- function(process, from, to,
                                                    log = FALSE, ...) {
  follow_inputs(process)
  values <- store_range(process@state, from, to)
  if (log) log(values) else values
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
  f_name <- substitute(f)
  if (!is.function(f)) {
    stop("`f` must be a function.", call. = FALSE)
  }
  processes <- as_process_list(...)
  if (length(processes) == 0L) {
    stop("Provide at least one process to combine.", call. = FALSE)
  }

  compute <- function(paths) {
    t <- n_records(paths[[1L]])
    values <- do.call(f, paths)
    if (length(values) != t) {
      stop(
        sprintf(
          "`f` returned %d values for %d observations.",
          length(values), t
        ),
        "\nWith `vectorised = TRUE` it must return one value per ",
        "observation.",
        call. = FALSE
      )
    }
    values
  }
  # One call for each new observation: nothing is carried between them
  extend <- function(carry, new, from, to) {
    t_new <- to - from + 1L
    values <- if (any(vapply(new, is_tabular, logical(1)))) {
      lapply(seq_len(t_new), function(i) {
        do.call(f, lapply(new, take_records, i))
      })
    } else {
      .mapply(f, new, NULL)
    }
    if (any(lengths(values) != 1L)) {
      stop("`f` must return a single value at each observation.",
           call. = FALSE)
    }
    list(values = if (t_new == 0L) numeric(0) else unlist(values))
  }

  start <- function(initials) {
    value <- tryCatch(do.call(f, initials), error = function(e) NA)
    if (length(value) == 1L) value else NA
  }

  # A vectorised function may look at its whole input (a cumulative sum,
  # say), so it is never given the new observations alone
  combined <- derive(
    processes, start,
    extend = if (!vectorised) extend,
    compute = if (vectorised) compute,
    description = sprintf("Combination of %d processes", length(processes))
  )
  # For as_mermaid(): the function by name, if it was given by name
  f_text <- paste(deparse(f_name), collapse = " ")
  named <- is.name(f_name) ||
    (is.call(f_name) && nchar(f_text) <= 24L &&
       !grepl("^(function|\\\\)", f_text))
  drawn_as(
    combined, sprintf("combine(%s, ...)", if (named) f_text else "f"),
    "at each observation", "combine"
  )
}

#' A process as it stood before each observation
#'
#' @description
#' `lag(x)` is the process `x` one observation behind: its value after each
#' observation is the value `x` had before it. Its first value is the starting
#' value of `x`. With `k`, it is `k` observations behind, as
#' `lag(x, k = 2)`. In the notation of `vignette("notation")`, `B <- lag(A, k)`
#' is
#' \deqn{B_t = A_{t-k}}{B_t = A_(t-k)}
#' where \eqn{A_{t-k}} is the starting value \eqn{A_0} while \eqn{t \le k}.
#' Some processes have no starting value (a running mean, or the observations
#' themselves), and their lag then begins with `NA` or `NaN`. `default` gives
#' the value to use in place of \eqn{A_0}.
#'
#' `lagged()` is the same thing as an ordinary function, for use where another
#' package's `lag()` is in the way.
#'
#' This is what makes a quantity usable in a test. A bet on the next
#' observation may depend on anything seen before it, but not on the
#' observation itself: `lag(running_mean(x))` is the mean of the observations
#' *before* the current one, and so is a fair thing to base that bet on.
#'
#' @details
#' `lag()` here is a method for the [stats::lag()] generic, so that seqan does
#' not mask it. If dplyr is attached, its own `lag()` takes precedence: use
#' `lagged()`, or call `stats::lag()` explicitly.
#'
#' @param x A [process].
#' @param k How many observations to lag by.
#' @param default The value to use before `x` has any: a single value, or
#'   `NULL` for the starting value of `x`.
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
#' # A running mean has no value before any data
#' average <- running_mean(x)
#' value(lag(average), Inf)
#' value(lag(average, default = 0.5), Inf)
#' value(lagged(average, default = 0.5), Inf)
#'
#' @seealso [observations()], [combine()] and [running()], the other
#'   operations for building processes.
#' @name lag.process
#' @aliases lag
#' @importFrom stats lag
#' @usage NULL
S7::method(lag, process) <- function(x, k = 1L, default = NULL, ...) {
  if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 1 ||
        k != trunc(k)) {
    stop("`k` must be a positive whole number.", call. = FALSE)
  }
  k <- as.integer(k)
  if (!is.null(default) && (!is.atomic(default) || length(default) != 1L)) {
    stop("`default` must be a single value, or NULL.", call. = FALSE)
  }
  # The value before `x` has one: its own starting value, unless one is given
  first <- function() if (is.null(default)) initial(x) else default
  # Carried: how many of the first `k` values (the starting value of `x`) are
  # still to come, and the values of `x` not yet passed on, at most `k`
  extend <- function(carry, new, from, to) {
    values <- new[[1L]]
    check_vector_path(values, "lag()")
    t_new <- length(values)
    if (t_new == 0L) {
      return(list(values = values, carry = carry))
    }
    if (is.null(carry)) {
      carry <- list(n_start = k, held = NULL)
    }
    n_start <- min(carry$n_start, t_new)
    held <- if (is.null(carry$held)) values else c(carry$held, values)
    n_passed <- t_new - n_start
    passed <- held[seq_len(n_passed)]
    if (n_start > 0L) {
      passed <- c(rep(first(), n_start), passed)
    }
    list(
      values = passed,
      carry = list(
        n_start = carry$n_start - n_start,
        held = held[n_passed + seq_len(length(held) - n_passed)]
      )
    )
  }
  lagged <- derive(
    list(x),
    start = function(initials) if (is.null(default)) initials[[1L]] else default,
    extend = extend,
    description = paste0(x@description, ", lagged"),
    predictable = "always"
  )
  drawn_as(
    lagged, if (k == 1L) "lag()" else sprintf("lag(k = %d)", k),
    "before each observation", "data"
  )
}

#' @rdname lag.process
#' @usage lagged(x, k = 1L, default = NULL)
#' @export
lagged <- function(x, k = 1L, default = NULL) {
  check_process(x, "x")
  stats::lag(x, k = k, default = default)
}

# Arithmetic on processes -------------------------------------------------------

#' Arithmetic on processes
#'
#' @description
#' `+`, `-`, `*`, `/` and `^` work on processes, observation by observation,
#' and give a process. Either side may be a single number. In the notation of
#' `vignette("notation")`, `C <- A * B` is \eqn{C_t = A_t B_t}{C_t = A_t * B_t}
#' and `C <- 2 * A` is \eqn{C_t = 2 A_t}{C_t = 2 * A_t}.
#'
#' Each is a shorthand for [combine()]: `A * B` is
#' `combine(`\verb{`*`}`, A, B, vectorised = TRUE)`.
#'
#' @details
#' Before any data, the value is the same arithmetic on the starting values.
#' The result is [predictable()] when every process in it is.
#'
#' @param e1,e2 Processes, or one process and a single number.
#' @return A [process].
#'
#' @examples
#' x <- observations()
#' total <- running_sum(x)
#' seen <- counter(x)
#'
#' # A guess at a proportion, from the sum and the count
#' guess <- (1 + total) / (2 + seen)
#' update(x, new_x = c(1, 0, 1, 1))
#' value(guess, Inf)
#'
#' # The same guess as it stood before each observation
#' value(lag(guess), Inf)
#' predictable(lag(guess) * 2 - 1)
#'
#' @name process_arithmetic
#' @aliases Ops.process
NULL

process_operation <- function(op, e1, e2) {
  f <- match.fun(op)
  number <- function(value) {
    if (!is.numeric(value) || length(value) != 1L) {
      stop(
        sprintf("`%s` needs a process and a single number, or two processes.", op),
        call. = FALSE
      )
    }
    value
  }
  result <- if (is_process(e1) && is_process(e2)) {
    combine(f, e1, e2, vectorised = TRUE)
  } else if (is_process(e1)) {
    constant <- number(e2)
    combine(function(a) f(a, constant), e1, vectorised = TRUE)
  } else {
    constant <- number(e1)
    combine(function(b) f(constant, b), e2, vectorised = TRUE)
  }
  drawn_as(
    result,
    sprintf(
      "%s %s %s",
      if (is_process(e1)) "A" else format(e1), op,
      if (is_process(e2)) { if (is_process(e1)) "B" else "A" } else format(e2)
    ),
    "at each observation", "combine"
  )
  result@description <- sprintf(
    "%s %s %s",
    if (is_process(e1)) paste0("(", e1@description, ")") else format(e1),
    op,
    if (is_process(e2)) paste0("(", e2@description, ")") else format(e2)
  )
  result
}

for (op in c("+", "-", "*", "/", "^")) {
  local({
    op <- op
    generic <- match.fun(op)
    operate <- function(e1, e2) process_operation(op, e1, e2)
    S7::method(generic, list(process, process)) <- operate
    S7::method(generic, list(process, S7::class_numeric)) <- operate
    S7::method(generic, list(S7::class_numeric, process)) <- operate
  })
}

# -A, with nothing on the left
S7::method(`-`, list(process, S7::class_missing)) <- function(e1, e2) {
  result <- combine(function(a) -a, e1, vectorised = TRUE)
  drawn_as(result, "-A", "at each observation", "combine")
  result@description <- paste0("-(", e1@description, ")")
  result
}

#' @rdname process_algebra
#' @export
running <- function(x, f, start) {
  check_process(x, "x")
  if (!is.function(f)) {
    stop("`f` must be a function.", call. = FALSE)
  }
  force(start)
  # Carried: the summary after the last observation, exactly as `f` gave it
  extend <- function(carry, new, from, to) {
    values <- as.list(new[[1L]])
    check_vector_path(new[[1L]], "running()")
    before <- if (is.null(carry)) start else carry$last
    steps <- vector("list", length(values))
    last <- before
    for (i in seq_along(values)) {
      last <- f(last, values[[i]])
      steps[i] <- list(last)
    }
    # As Reduce(accumulate = TRUE) does: the summaries, the one before them
    # included, become a vector when each is a single value
    if (all(lengths(c(list(before), steps)) == 1L)) {
      steps <- unlist(c(list(before), steps), recursive = FALSE)[-1L]
    }
    if (any(lengths(steps) != 1L)) {
      stop("`f` must return a single value at each observation.",
           call. = FALSE)
    }
    if (length(steps) == 0L) {
      return(list(values = numeric(0), carry = carry))
    }
    list(values = unlist(steps), carry = list(last = last))
  }
  summary <- derive(
    list(x),
    start = function(initials) start,
    extend = extend,
    description = "Running summary"
  )
  drawn_as(summary, "running()", "a summary so far", "accumulate")
}

# Predictable when built only from predictable processes, or always (a lag)
S7::method(predictable, derived_process) <- function(process, ...) {
  identical(process@predictable, "always") || all_predictable(process@inputs)
}

# Minimum and weighted mean of several processes ------------------------------

# The components given as `...`, or as a single list.
component_list <- function(...) {
  processes <- list(...)
  if (length(processes) == 1L && is.list(processes[[1L]]) &&
        !S7::S7_inherits(processes[[1L]])) {
    processes <- processes[[1L]]
  }
  processes
}

check_components <- function(processes) {
  if (length(processes) < 2L) {
    stop("Provide at least two processes.", call. = FALSE)
  }
  for (component in processes) {
    check_process(component, "...")
  }
  invisible(processes)
}

# The number of observations the components have seen, which must be the same
# for all of them.
shared_clock <- function(processes) {
  same_clock(vapply(processes, n_obs, numeric(1)))
}

same_clock <- function(lengths) {
  if (length(lengths) > 1L && any(lengths != lengths[[1L]])) {
    stop(
      "The combined processes have seen different numbers of observations (",
      paste(lengths, collapse = ", "), ").\n",
      "Update them together, through the combined process.",
      call. = FALSE
    )
  }
  lengths[[1L]]
}

# Paths of the components as columns of a matrix, one row per observation.
# `keep` leaves out components whose paths are not needed. With `from` and
# `to`, only the rows for those observations.
component_paths <- function(processes, log = FALSE,
                            keep = rep(TRUE, length(processes)),
                            from = NULL, to = NULL) {
  shared_clock(processes)
  paths <- if (is.null(from)) {
    lapply(processes[keep], path, log = log)
  } else {
    lapply(processes[keep], path_range, from = from, to = to, log = log)
  }
  matrix(
    unlist(paths, use.names = FALSE),
    ncol = sum(keep)
  )
}

component_initials <- function(processes, log = FALSE) {
  vapply(processes, function(p) as.numeric(initial(p, log = log)), numeric(1))
}

describe_components <- function(what, processes) {
  sprintf("%s of %d processes", what, length(processes))
}

#' @rdname process_algebra
#' @export
min_process <- S7::new_class("min_process",
  parent = process,
  properties = list(processes = S7::class_list),
  constructor = function(...) {
    processes <- component_list(...)
    check_components(processes)
    S7::new_object(
      S7::S7_object(),
      processes = processes,
      stream = NULL,
      description = describe_components("Minimum", processes),
      state = no_state()
    )
  }
)

#' @rdname process_algebra
#' @export
mean_process <- S7::new_class("mean_process",
  parent = process,
  properties = list(
    processes = S7::class_list,
    weights = S7::class_numeric
  ),
  constructor = function(..., weights = NULL) {
    processes <- component_list(...)
    check_components(processes)
    weights <- check_weights(weights, length(processes))
    S7::new_object(
      S7::S7_object(),
      processes = processes,
      weights = weights,
      stream = NULL,
      description = describe_components("Weighted mean", processes),
      state = no_state()
    )
  }
)

# Weights for `n` components: non-negative, summing to one. Equal if NULL.
check_weights <- function(weights, n) {
  if (is.null(weights)) {
    return(rep(1 / n, n))
  }
  if (!is.numeric(weights) || length(weights) != n || anyNA(weights)) {
    stop(sprintf("`weights` must be %d numbers, one per component.", n),
         call. = FALSE)
  }
  if (any(weights < 0) || abs(sum(weights) - 1) > 1e-8) {
    stop("`weights` must be non-negative and sum to 1.", call. = FALSE)
  }
  as.numeric(weights)
}

# The smallest (pmin) or largest (pmax) entry of each row
row_extreme <- function(values, extreme) {
  do.call(extreme, lapply(seq_len(ncol(values)), function(j) values[, j]))
}

# log(sum(weights * exp(log_values))) for each row, without overflow
log_weighted_sum <- function(log_values, weights) {
  shifted <- sweep(log_values, 2, log(weights), `+`)
  peak <- row_extreme(shifted, pmax)
  out <- peak + log(rowSums(exp(shifted - peak)))
  # Rows that are infinite throughout: exp(Inf - Inf) is undefined
  out[is.infinite(peak)] <- peak[is.infinite(peak)]
  out
}

weighted_sum <- function(values, weights) {
  as.numeric(values %*% weights)
}

# Methods shared by both kinds of combined process. They are registered for
# each class in turn, not for a union of the two, which older versions of S7
# do not accept for S3 generics such as update().
for (combined in list(min_process, mean_process)) {
  S7::method(predictable, combined) <- function(process, ...) {
    all_predictable(process@processes)
  }

  S7::method(update, combined) <- function(object, new_x = NULL, ...) {
    update_leaves(object, new_x)
  }

  S7::method(reset, combined) <- function(object, ...) reset_leaves(object)

  S7::method(leaves, combined) <- function(process, ...) {
    distinct_leaves(process@processes)
  }

  S7::method(n_obs, combined) <- function(process, ...) {
    shared_clock(process@processes)
  }

  S7::method(value, combined) <- function(process, n = 1L, log = FALSE, ...) {
    value_from_path(process, n = n, log = log)
  }

  # Each value is made from the values of the components at the same
  # observation, so nothing is stored but the epoch (see "Incremental paths"
  # in base_classes.R), which moves when that of any component does
  S7::method(epoch, combined) <- function(process, ...) {
    state <- process@state
    if (!identical(state$version, data_version$count)) {
      seen <- lapply(process@processes, epoch)
      if (is.null(state$epoch) || !identical(state$seen, seen)) {
        state$epoch <- new_epoch()
        state$seen <- seen
      }
      state$version <- data_version$count
    }
    state$epoch
  }

  S7::method(path, combined) <- function(process, log = FALSE, ...) {
    combined_values(process, log = log)
  }

  S7::method(path_range, combined) <- function(process, from, to, log = FALSE,
                                               ...) {
    combined_values(process, log = log, from = from, to = to)
  }

  S7::method(print, combined) <- function(x, ...) print_combined(x)
}
rm(combined)

# The values of a minimum or mean of processes, for the observations `from`
# to `to` or for all of them.
combined_values <- S7::new_generic(
  "combined_values", "process",
  function(process, log = FALSE, from = NULL, to = NULL) {
    S7::S7_dispatch()
  }
)

S7::method(combined_values, min_process) <- function(process, log = FALSE,
                                                     from = NULL, to = NULL) {
  paths <- component_paths(process@processes, log = log, from = from, to = to)
  if (nrow(paths) == 0L) numeric(0) else row_extreme(paths, pmin)
}

S7::method(initial, min_process) <- function(process, log = FALSE, ...) {
  min(component_initials(process@processes, log = log))
}

S7::method(combined_values, mean_process) <- function(process, log = FALSE,
                                                      from = NULL,
                                                      to = NULL) {
  processes <- process@processes
  # Components with no weight are fed, but their values are never needed
  keep <- process@weights > 0
  if (log) {
    # From the components' logs, so that large values do not overflow
    paths <- component_paths(
      processes, log = TRUE, keep = keep, from = from, to = to
    )
    if (nrow(paths) == 0L) {
      return(numeric(0))
    }
    return(log_weighted_sum(paths, process@weights[keep]))
  }
  weighted_sum(
    component_paths(processes, keep = keep, from = from, to = to),
    process@weights[keep]
  )
}

S7::method(initial, mean_process) <- function(process, log = FALSE, ...) {
  start <- sum(
    (component_initials(process@processes) * process@weights)[
      process@weights > 0
    ]
  )
  if (log) log(start) else start
}

print_combined <- function(x) {
  cat(x@description, "\n")
  for (i in seq_along(x@processes)) {
    weight <- if (S7::S7_inherits(x, mean_process)) {
      sprintf(" (weight %s)", format(x@weights[i], digits = 3))
    } else {
      ""
    }
    cat(sprintf("  %d. %s%s\n", i, x@processes[[i]]@description, weight))
  }
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  invisible(x)
}
