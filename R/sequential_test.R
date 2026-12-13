#' @include base_classes.R stopping_rule.R
NULL

#' Sequential test
#'
#' @description
#' A sequential hypothesis test: a process to watch, and stopping rules saying
#' when to reject or accept the null hypothesis. The decision is made by
#' whichever rule fires first, and is `"continue"` until one does.
#'
#' @details
#' The test is a view of `process`, not a copy, and keeps no data of its own:
#' its decision is read off the path of the process. So
#'
#' - updating the test and updating the process are the same thing;
#' - the process keeps moving after the test has stopped, but the decision and
#'   stopping time are fixed by the first rule to fire, and never change;
#' - several tests can watch one process, for instance at different error
#'   rates.
#'
#' If both rules first fire at the same observation, the null is rejected.
#'
#' What the test guarantees depends on the process and the rules, and seqan
#' cannot check it. The standard cases are:
#'
#' - **An e-process, rejecting at `1 / alpha`.** If `process` is an e-process
#'   \eqn{M} under the null (see [product_process()]), `reject = above(1 / alpha)`
#'   rejects at
#'   \deqn{\tau = \min\{t \ge 1 : M_t \ge 1/\alpha\}}{tau = the first t >= 1 with M_t >= 1/alpha}
#'   and has Type I error at most `alpha`, by Ville's inequality:
#'   \deqn{P_{H_0}(\tau < \infty) \le \alpha}{P_H0(tau < Inf) <= alpha}
#' - **Wald's SPRT.** A likelihood-ratio process with both a `reject` and an
#'   `accept` rule; see [sprt()].
#'
#' To end a test at some point whatever has happened, such as after a fixed
#' number of observations, test the [stopped()] process:
#' `sequential_test(stopped(process, stopping_time = after(500)), ...)`.
#'
#' `value()` and `n_obs()` give those of the process being watched, and
#' `value()` accepts whatever arguments it does, such as `log = TRUE`.
#'
#' @param process The [process] to watch
#' @param reject A [stopping_rule]: the null hypothesis is rejected when it
#'   fires. `NULL` for a test that never rejects.
#' @param accept A [stopping_rule]: the null hypothesis is accepted when it
#'   fires. `NULL` (the default) for a test that never accepts.
#'
#' @return A `sequential_test` object.
#'
#' @examples
#' # H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable,
#' # so their running product is an e-process.
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#' ep <- product_process(lr)
#'
#' # A level 0.05 test
#' test <- sequential_test(ep, reject = above(1 / 0.05))
#'
#' set.seed(1)
#' update(test, new_x = rbinom(200, 1, 0.7))
#' test
#' decision(test)
#' stopping_time(test)
#'
#' # A stricter test of the same e-process
#' strict <- sequential_test(ep, reject = above(1 / 0.001))
#' decision(strict)
#'
#' # The same test, giving up after 20 flips
#' short <- sequential_test(
#'   stopped(ep, stopping_time = after(20)),
#'   reject = above(1 / 0.05)
#' )
#' decision(short)
#'
#' @export
sequential_test <- S7::new_class("sequential_test",
  properties = list(
    process = process,
    reject = S7::new_union(NULL, stopping_rule),
    accept = S7::new_union(NULL, stopping_rule)
  ),
  constructor = function(process, reject = NULL, accept = NULL) {
    check_process(process)
    if (is.null(reject) && is.null(accept)) {
      stop("Provide at least one of `reject` and `accept`.")
    }
    if (!is.null(reject)) check_rule(reject, "reject")
    if (!is.null(accept)) check_rule(accept, "accept")
    S7::new_object(
      S7::S7_object(),
      process = process,
      reject = reject,
      accept = accept
    )
  }
)

# When, and how, the test stopped: the first of its rules to fire.
outcome <- function(test) {
  first <- function(rule) {
    if (is.null(rule)) NA_integer_ else as.integer(rule@first(test@process))
  }
  rejected <- first(test@reject)
  accepted <- first(test@accept)

  if (is.na(rejected) && is.na(accepted)) {
    return(list(decision = "continue", time = NA_integer_))
  }
  # Ties go to rejection
  if (is.na(accepted) || (!is.na(rejected) && rejected <= accepted)) {
    list(decision = "reject_H0", time = rejected)
  } else {
    list(decision = "accept_H0", time = accepted)
  }
}

#' Get the current test decision
#'
#' @param test A [sequential_test()]
#' @param ... Additional arguments passed to methods
#' @return Character string indicating the current decision:
#'   `"continue"` (insufficient evidence), `"reject_H0"` (reject the null
#'   hypothesis), or `"accept_H0"` (accept the null hypothesis)
#' @export
decision <- S7::new_generic("decision", "test", function(test, ...) {
  S7::S7_dispatch()
})

S7::method(decision, sequential_test) <- function(test, ...) {
  outcome(test)$decision
}

S7::method(stopping_time, sequential_test) <- function(x, ...) {
  outcome(x)$time
}

#' Check if a test has stopped
#'
#' @param test A [sequential_test()]
#' @param ... Additional arguments passed to methods
#' @return `TRUE` once the test has reached a decision, `FALSE` while it is
#'   still `"continue"`
#' @export
is_stopped <- S7::new_generic("is_stopped", "test", function(test, ...) {
  S7::S7_dispatch()
})

S7::method(is_stopped, sequential_test) <- function(test, ...) {
  decision(test) != "continue"
}

#' @rdname update.process
#' @usage NULL
S7::method(update, sequential_test) <- function(object, new_x = NULL, ...) {
  update(object@process, new_x = new_x)
  invisible(object)
}

S7::method(reset, sequential_test) <- function(object, ...) {
  reset(object@process)
  invisible(object)
}

S7::method(value, sequential_test) <- function(process, n = 1L, ...) {
  value(process@process, n = n, ...)
}

S7::method(n_obs, sequential_test) <- function(process, ...) {
  n_obs(process@process)
}

S7::method(print, sequential_test) <- function(x, ...) {
  result <- outcome(x)
  cat("Sequential test\n")
  cat("Process:", x@process@description, "\n")
  if (!is.null(x@reject)) cat("Reject H0 when:", x@reject@label, "\n")
  if (!is.null(x@accept)) cat("Accept H0 when:", x@accept@label, "\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  if (!is.na(result$time)) cat("Stopping time:", result$time, "\n")
  cat("Decision:", result$decision, "\n")
  invisible(x)
}
