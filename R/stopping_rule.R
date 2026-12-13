#' @include base_classes.R
NULL

#' Stopping rules
#'
#' @description
#' A stopping rule says when to stop watching a process: it turns the path of
#' a process into a stopping time \eqn{\tau}, the first observation at which
#' the rule fires. Applied to a process \eqn{M}:
#'
#' - `above(threshold)` fires the first time the value is at or above
#'   `threshold`. `tau <- above(c)` is
#'   \deqn{\tau = \min\{t \ge 1 : M_t \ge c\}}{tau = the first t >= 1 with M_t >= c}
#' - `below(threshold)` fires the first time the value is at or below
#'   `threshold`. `tau <- below(c)` is
#'   \deqn{\tau = \min\{t \ge 1 : M_t \le c\}}{tau = the first t >= 1 with M_t <= c}
#' - With `log = TRUE`, `above()` and `below()` compare the log of the value
#'   with `threshold` instead.
#' - `after(n)` fires at the `n`th observation: \eqn{\tau = n}.
#' - `tau1 | tau2` fires as soon as either rule has fired (the earlier of the
#'   two stopping times, \eqn{\tau_1 \wedge \tau_2}{min(tau_1, tau_2)}).
#' - `tau1 & tau2` fires once both rules have fired (the later of the two
#'   stopping times, \eqn{\tau_1 \vee \tau_2}{max(tau_1, tau_2)}). The rules
#'   need not be firing at the same moment.
#' - `stopping_rule(fires)` makes a rule of your own.
#'
#' Stopping rules are used in two places: [stopped()] freezes a process at a
#' stopping time, and [sequential_test()] makes a decision at one.
#' `stopping_time(tau, process)` gives the stopping time itself.
#'
#' @details
#' A stopping time must be decided by what has been seen so far: whether to
#' stop at an observation cannot depend on later ones. The rules built here
#' all respect that. A rule made with `stopping_rule()` does so by
#' construction, because `fires` is only ever shown the path up to the
#' observation in question. It is called once for each observation until it
#' returns `TRUE`, so it is slower than the built-in rules on long paths.
#'
#' A rule carries no guarantee by itself. `above(1 / alpha)` controls the
#' Type I error at `alpha` when the process is an e-process (see
#' [product_process()]); applied to, say, a running mean it is still a
#' stopping rule, but nothing is promised about error rates.
#'
#' Rules do not fire before any data: the value a process starts at is not
#' part of its path.
#'
#' `above()` and `below()` compare on the scale you ask for, and nothing is
#' converted behind your back: by default the values `value(process)` gives,
#' and with `log = TRUE` the values `value(process, log = TRUE)` gives (or the
#' log of the values, for a process without a `log` argument). The two can
#' disagree in the last decimal place. A [product_process()] keeps its total
#' as a log, so its values are rounded when they are converted back. If it
#' matters whether a product sitting exactly on a threshold counts as having
#' reached it, or the values are too large or small to be represented, give
#' the threshold on the log scale: `above(log(20), log = TRUE)`.
#'
#' @param threshold A single number, on the scale of `value(process)`, or of
#'   its log when `log = TRUE`
#' @param log If `TRUE`, compare the log of the value with `threshold`
#' @param n A whole number of observations, at least 1
#' @param fires A function given the values of the process after each
#'   observation so far (a numeric vector with one entry per observation, the
#'   latest last), returning `TRUE` if the rule fires at the latest one and
#'   `FALSE` otherwise
#' @param label A short description of the rule, used when printing
#'
#' @return A `stopping_rule` object.
#'
#' @examples
#' # H0: a coin is fair, against heads having probability 0.7
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#' ep <- product_process(lr)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#'
#' stopping_time(above(20), ep)
#'
#' # Stop at 20, or after 30 flips, whichever comes first
#' stopping_time(above(20) | after(30), ep)
#'
#' # A rule of your own: two rises of at least 30% in a row
#' tau <- stopping_rule(
#'   function(path) {
#'     n <- length(path)
#'     n >= 3 && all(path[(n - 1):n] >= 1.3 * path[(n - 2):(n - 1)])
#'   },
#'   label = "two rises in a row"
#' )
#' stopping_time(tau, ep)
#'
#' @name stopping_rule
#' @export
stopping_rule <- S7::new_class("stopping_rule",
  properties = list(
    # Function of a process giving the first observation at which the rule
    # fires, or NA if it has not fired yet. With `from`, the caller knows
    # that the rule did not fire before observation `from`, and only the
    # observations from there on need looking at.
    first = S7::class_function,
    label = S7::class_character,
    # Values of the process at which the rule fires, where it is of that
    # form: plot() draws a line at each.
    thresholds = S7::class_numeric
  ),
  constructor = function(fires, label = "custom rule") {
    if (!is.function(fires)) {
      stop("`fires` must be a function of the path so far.")
    }
    check_label(label)
    first <- if (inherits(fires, "seqan_direct_rule")) {
      unclass(fires)
    } else {
      first_firing(fires)
    }
    thresholds <- attr(fires, "thresholds")
    attr(first, "thresholds") <- NULL
    S7::new_object(
      S7::S7_object(), first = first, label = label,
      thresholds = if (is.null(thresholds)) numeric() else thresholds
    )
  }
)

# The stopping time of a rule given as a function of the path so far: try each
# observation in turn, showing the function only the path up to it.
first_firing <- function(fires) {
  function(process, from = 1L) {
    values <- path(process)
    for (t in seq_along(values)[seq_along(values) >= from]) {
      fired <- fires(values[seq_len(t)])
      if (!is.logical(fired) || length(fired) != 1L || is.na(fired)) {
        stop("`fires` must return a single TRUE or FALSE.", call. = FALSE)
      }
      if (fired) {
        return(t)
      }
    }
    NA_integer_
  }
}

# A rule whose stopping time is computed directly from the process: `first`
# gives the first observation at which it fires, or NA. Only for rules known
# to be decided by the past.
direct_rule <- function(first, label, thresholds = numeric()) {
  stopping_rule(
    structure(first, class = "seqan_direct_rule", thresholds = thresholds),
    label = label
  )
}

check_label <- function(label) {
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("`label` must be a single string.", call. = FALSE)
  }
  invisible(label)
}

check_rule <- function(rule, arg) {
  if (!S7::S7_inherits(rule, stopping_rule)) {
    stop(
      sprintf("`%s` must be a stopping rule, such as above(20).", arg),
      call. = FALSE
    )
  }
  invisible(rule)
}

check_process <- function(x, arg = "process") {
  if (!S7::S7_inherits(x, process)) {
    stop(sprintf("`%s` must be a process.", arg), call. = FALSE)
  }
  invisible(x)
}

check_threshold <- function(threshold) {
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold)) {
    stop("`threshold` must be a single number.", call. = FALSE)
  }
  invisible(threshold)
}

check_log <- function(log) {
  if (!is.logical(log) || length(log) != 1L || is.na(log)) {
    stop("`log` must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(log)
}

# The first observation at which the path, or its log, is on the far side of a
# threshold.
first_crossing <- function(process, threshold, crossed, log = FALSE,
                           from = 1L) {
  if (from <= 1L) {
    values <- path(process, log = log)
    hits <- which(crossed(values, threshold))
    return(if (length(hits) == 0L) NA_integer_ else hits[1L])
  }
  t <- n_obs(process)
  if (t < from) {
    return(NA_integer_)
  }
  values <- path_range(process, from, t, log = log)
  hits <- which(crossed(values, threshold))
  if (length(hits) == 0L) NA_integer_ else as.integer(from) - 1L + hits[1L]
}

#' @rdname stopping_rule
#' @export
above <- function(threshold, log = FALSE) {
  check_threshold(threshold)
  check_log(log)
  direct_rule(
    first = function(process, from = 1L) {
      first_crossing(process, threshold, `>=`, log, from)
    },
    label = threshold_label(">=", threshold, log),
    thresholds = if (log) exp(threshold) else threshold
  )
}

#' @rdname stopping_rule
#' @export
below <- function(threshold, log = FALSE) {
  check_threshold(threshold)
  check_log(log)
  direct_rule(
    first = function(process, from = 1L) {
      first_crossing(process, threshold, `<=`, log, from)
    },
    label = threshold_label("<=", threshold, log),
    thresholds = if (log) exp(threshold) else threshold
  )
}

threshold_label <- function(comparison, threshold, log) {
  paste(
    if (log) "log value" else "value",
    comparison,
    format(threshold, digits = 4)
  )
}

#' @rdname stopping_rule
#' @export
after <- function(n) {
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1 ||
        n != trunc(n)) {
    stop("`n` must be a positive whole number.", call. = FALSE)
  }
  n <- as.integer(n)
  direct_rule(
    first = function(process, from = 1L) {
      if (n_obs(process) >= n) n else NA_integer_
    },
    label = paste("observations >=", n)
  )
}

# Whichever rule fires first
S7::method(`|`, list(stopping_rule, stopping_rule)) <- function(e1, e2) {
  direct_rule(
    first = function(process, from = 1L) {
      # Neither rule has fired before the earlier of the two has
      times <- c(e1@first(process, from), e2@first(process, from))
      if (all(is.na(times))) NA_integer_ else min(times, na.rm = TRUE)
    },
    label = sprintf("(%s) or (%s)", e1@label, e2@label),
    thresholds = c(e1@thresholds, e2@thresholds)
  )
}

# Once both rules have fired
S7::method(`&`, list(stopping_rule, stopping_rule)) <- function(e1, e2) {
  direct_rule(
    first = function(process, from = 1L) {
      # One of the rules may have fired before `from`, so both look at
      # everything
      times <- c(e1@first(process), e2@first(process))
      if (anyNA(times)) NA_integer_ else max(times)
    },
    label = sprintf("(%s) and (%s)", e1@label, e2@label),
    thresholds = c(e1@thresholds, e2@thresholds)
  )
}

S7::method(print, stopping_rule) <- function(x, ...) {
  cat("Stopping rule:", x@label, "\n")
  invisible(x)
}

#' Get a stopping time
#'
#' @description
#' The observation at which a [sequential_test()] reached its decision, at
#' which a [stopped()] process stopped, or at which a [stopping_rule] first
#' fires on a process.
#'
#' @param x A [sequential_test()], a [stopped()] process or a [stopping_rule]
#' @param ... For a stopping rule, the [process] to apply it to:
#'   `stopping_time(tau, process)`. Nothing otherwise.
#' @return Integer giving the number of observations processed at the stopping
#'   time, or `NA` if it has not been reached yet
#'
#' @examples
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#' ep <- product_process(lr)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#'
#' stopping_time(above(20), ep)
#' stopping_time(sequential_test(ep, reject = above(20)))
#' stopping_time(stopped(ep, stopping_time = above(20)))
#'
#' @export
stopping_time <- S7::new_generic("stopping_time", "x", function(x, ...) {
  S7::S7_dispatch()
})

S7::method(stopping_time, stopping_rule) <- function(x, process, ...) {
  check_process(process)
  as.integer(x@first(process))
}
