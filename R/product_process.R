#' @include base_classes.R records.R batch.R algebra.R batched.R
NULL

#' Product process
#'
#' @description
#' The running product of a process of factors. `M <- product_process(A)` is
#' \deqn{M_0 = 1, \quad M_t = \prod_{i \le t} A_i}{M_0 = 1, M_t = A_1 * ... * A_t}
#'
#' Its main use is as an e-process. When every factor is an e-variable given
#' what came before it, the product is an e-process (a test supermartingale).
#' By Ville's inequality, rejecting the null hypothesis the first time it
#' reaches `1 / alpha` then has Type I error at most `alpha`, however long
#' sampling continues: `sequential_test(ep, reject = above(1 / alpha))`.
#'
#' @details
#' seqan only computes the product. It cannot check that the factors it is
#' given are e-variables, so whether a product process is an e-process, and
#' whether a test built on it has the guarantee above, is up to you.
#'
#' The factors can come from any process:
#'
#' - a [combine()] of other processes, when each factor is a formula in
#'   quantities that are cheap to keep up to date, such as a running mean of
#'   the earlier observations. `vignette("building-test-processes")` builds
#'   the ALPHA martingale this way.
#' - a [batched()] process, when a factor needs a whole batch of
#'   observations, or is chosen from what came before by a `conditional`
#'   function.
#'
#' As a shorthand, `factor` may be a function giving one factor per record,
#' or a [batch()]. `product_process(f)` is then
#' `product_process(batched(observations(), f))`: the factor is applied to
#' the data directly,
#' \deqn{M_t = \prod_{i \le t} f(X_i)}{M_t = f(X_1) * ... * f(X_t)}
#' and `stream` says where the data are fetched from.
#'
#' Factors must be non-negative. The product is accumulated on the log scale,
#' and a [batched()] process hands over the logs of its factors directly, so
#' nothing is lost for factors too large or small to represent.
#'
#' A product process knows nothing about tests or error rates, and never
#' stops: it can always be given more data. `update()` passes the data to the
#' observations underneath the factor process. The first infinite value the
#' product takes is absorbing, so an infinite factor (for an e-variable, an
#' outcome that is impossible under the null) makes the product infinite from
#' then on, and a zero factor makes it zero from then on.
#'
#' `value()` returns the product; use `value(ep, log = TRUE)` for its
#' logarithm. The product starts at 1, so that is its value before any data.
#' `value(ep, n)` gives the values after each of the last `n` observations, so
#' `value(ep, Inf)` is the whole path, which is empty before any data.
#'
#' @param factor A [process] whose value after each observation is the factor
#'   for that observation. Or, as a shorthand, a function mapping records to
#'   their factors, one per record, or a [batch()]; see Details.
#' @param stream With a function or [batch()] as `factor`: optional [stream]
#'   to fetch data from; `NULL` to feed data directly with
#'   `update(ep, new_x = data)`.
#'
#' @aliases e_process
#'
#' @examples
#' # A fixed e-variable (i.i.d. data).
#' # H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable,
#' # so the product is an e-process, and rejecting at 1 / alpha is a level
#' # alpha test.
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#'
#' ep <- product_process(lr)
#' test <- sequential_test(ep, reject = above(1 / 0.05))
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' value(ep)
#' decision(test)
#' stopping_time(test)
#'
#' # The same, with the factor written as a process
#' flips <- observations()
#' ep <- product_process(combine(lr, flips, vectorised = TRUE))
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' value(ep)
#'
#' # A factor built from other processes.
#' # The plug-in bet: before each flip, guess the chance of heads from the
#' # flips so far, and bet accordingly against a fair coin.
#' flips <- observations()
#' guess <- combine(
#'   \(heads, t) (heads + 1) / (t + 2),
#'   running_sum(flips), counter(flips)
#' )
#' bet <- combine(
#'   \(flip, p) ifelse(flip == 1, p, 1 - p) / 0.5,
#'   flips, lag(guess)
#' )
#' ep <- product_process(bet)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' stopping_time(above(1 / 0.05), ep)
#'
#' # A factor for a batch of observations: see batched()
#' heads_in_ten <- function(x) {
#'   dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
#' }
#' ep <- product_process(batched(observations(), heads_in_ten, size = 10))
#' set.seed(1)
#' update(ep, new_x = rbinom(25, 1, 0.7))
#' round(value(ep, Inf), 3)
#'
#' @export
product_process <- S7::new_class("product_process",
  parent = process,
  properties = list(factor = process),
  constructor = function(factor, stream = NULL) {
    if (is.function(factor) || S7::S7_inherits(factor, batch)) {
      factor <- batched(observations(stream), factor)
    } else if (!S7::S7_inherits(factor, process)) {
      stop("`factor` must be a process, a function or a batch().")
    } else if (!is.null(stream)) {
      stop(
        "A product of a factor process takes its data through that process, ",
        "so it cannot have a stream of its own. Give the stream to ",
        "observations()."
      )
    }

    S7::new_object(
      S7::S7_object(),
      factor = factor,
      stream = NULL,
      description = "Product process",
      state = no_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, product_process) <- function(object, new_x = NULL, ...) {
  # A batched factor is scored straight away: see update() for batched
  factor <- object@factor
  update_leaves(
    object, new_x,
    settle = if (is_batched(factor)) function() catch_up(factor)
  )
}

S7::method(reset, product_process) <- function(object, ...) {
  reset_leaves(object)
}

S7::method(n_obs, product_process) <- function(process, ...) {
  n_obs(process@factor)
}

S7::method(path, product_process) <- function(process, log = FALSE, ...) {
  follow_factor(process)
  state <- process@state
  log_values <- if (state$t == 0L) numeric(0) else store_all(state)
  if (log) log_values else exp(log_values)
}

S7::method(path_range, product_process) <- function(process, from, to,
                                                    log = FALSE, ...) {
  follow_factor(process)
  log_values <- store_range(process@state, from, to)
  if (log) log_values else exp(log_values)
}

# See "Incremental paths" in base_classes.R
S7::method(epoch, product_process) <- function(process, ...) {
  follow_factor(process)
  process@state$epoch
}

S7::method(leaves, product_process) <- function(process, ...) {
  leaves(process@factor)
}

S7::method(predictable, product_process) <- function(process, ...) {
  # A product of predictable factors is predictable
  predictable(process@factor)
}

is_batched <- function(x) S7::S7_inherits(x, batched)

# The values of a factor process, checked for use as factors.
check_factor_values <- function(factors) {
  if (is_tabular(factors) || !is.numeric(factors)) {
    stop("The factor process must take single numeric values.", call. = FALSE)
  }
  if (anyNA(factors)) {
    stop("The factor process has a missing or undefined value.", call. = FALSE)
  }
  if (any(factors < 0)) {
    stop("Factors must be non-negative.", call. = FALSE)
  }
  invisible(factors)
}

# The log of the factors for observations `from` to `to`. A batched process
# keeps these, and has already checked them; for any other process they are
# the logs of its values.
log_factors <- function(factor, from, to) {
  if (is_batched(factor)) {
    return(path_range(factor, from, to, log = TRUE))
  }
  log(check_factor_values(input_range(factor, from, to)))
}

# Bring the product up to date with its factor process, as described under
# "Incremental paths" in base_classes.R. The log of its path is a stored path
# (records.R) in its state, and `log_total` carries the log of the product so
# far, so that only the factors for the new observations are multiplied in.
# An infinite total is absorbing, as in accumulate().
follow_factor <- function(process) {
  state <- process@state
  if (identical(state$version, data_version$count)) {
    return(invisible(process))
  }
  factor <- process@factor
  seen <- input_epoch(factor)
  t <- as.integer(input_clock(factor))
  restart <- !identical(state$resets, data_version$resets) ||
    !identical(state$seen, seen) || t < state$t
  from <- if (restart) 1L else state$t + 1L

  totals <- NULL
  if (t >= from) {
    totals <- accumulate(
      if (restart) 0 else state$log_total, log_factors(factor, from, t)
    )
  } else if (restart && !is_batched(factor)) {
    check_factor_values(path(factor))
  }

  # Nothing has been changed up to here
  if (restart) {
    store_clear(state)
    state$log_total <- 0
    state$epoch <- new_epoch()
  }
  if (!is.null(totals)) {
    store_append(state, totals)
    state$log_total <- totals[length(totals)]
  }
  state$seen <- seen
  state$resets <- data_version$resets
  state$version <- data_version$count
  invisible(process)
}

S7::method(initial, product_process) <- function(process, log = FALSE, ...) {
  # The product starts at 1
  if (log) 0 else 1
}

S7::method(value, product_process) <- function(process, n = 1L, log = FALSE,
                                               ...) {
  # The current product of a batched process is kept as a running total,
  # which is exact before any data too
  if (n == 1L && is_batched(process@factor)) {
    return(evidence(process@factor, log = log))
  }
  if (n == 1L) {
    follow_factor(process)
    log_value <- process@state$log_total
    return(if (log) log_value else exp(log_value))
  }
  value_from_path(process, n = n, log = log)
}

S7::method(print, product_process) <- function(x, ...) {
  cat("Product process\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  cat("Factor:", x@factor@description, "\n")
  streams <- vapply(leaves(x), function(leaf) !is.null(leaf@stream), logical(1))
  cat("Stream attached:", if (any(streams)) "Yes" else "No", "\n")
  if (is_batched(x@factor) && n_pending(x) > 0L) {
    cat("Observations waiting for their batch:", n_pending(x), "\n")
  }
  invisible(x)
}
