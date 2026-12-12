#' @include threshold_test.R batch.R
NULL

#' E-process
#'
#' @description
#' A sequential test built from e-variables. Each record contributes an
#' e-value, the e-process is their running product, and the null hypothesis is
#' rejected the first time the product reaches `1 / alpha`. By Ville's
#' inequality this has Type I error at most `alpha`, however long sampling
#' continues.
#'
#' @details
#' Give exactly one of `e_variable` and `conditional`:
#'
#' - `e_variable` uses the same e-variable throughout. This is valid when it is
#'   an e-variable for each record given the records before it, as it is for
#'   independent and identically distributed records.
#' - `conditional` chooses each e-variable from what has happened so far. It is
#'   called with the e-process itself, and must return an e-variable that is
#'   valid conditionally on the observations already scored. Use it when the
#'   alternative is learned from the past, when the null for the next
#'   observation depends on the past (e.g. sampling without replacement), when
#'   the batch size is chosen as you go, or any mix of these.
#'
#' seqan cannot check that what it is given really is an e-variable: the
#' guarantee is only as good as that assumption.
#'
#' The product is accumulated on the log scale. If an e-variable is an S7
#' object with a function-valued `log_f` property (as the random variables of
#' the ripr package are), that is used to get log e-values directly; otherwise
#' the log of its e-values is taken.
#'
#' An e-process can reject the null hypothesis but never accept it, so its
#' [decision()] is `"continue"` or `"reject_H0"`. After rejection the decision
#' and stopping time are frozen, but further data still update the e-process.
#' An infinite e-value (an outcome that is impossible under the null) makes the
#' e-process infinite from then on.
#'
#' `value()` returns the e-process itself; use `value(ep, log = TRUE)` for its
#' logarithm. An e-process starts at 1, so that is its value before any data.
#' `value(ep, n)` gives the values after each of the last `n` observations, so
#' `value(ep, Inf)` is the whole path, which is empty before any data.
#'
#' @section Batches:
#' An e-variable wrapped in [batch()] gives one e-value for several
#' observations. The e-process then holds observations back until the batch is
#' complete:
#'
#' - The history has one entry per observation received. It changes only at the
#'   observation that completes a batch and repeats the previous value in
#'   between, because an incomplete batch carries no evidence.
#' - `stopping_time()` and `n_obs()` count observations, so a rejection is
#'   timed at the observation that completed the rejecting batch.
#' - [n_pending()] is the number of observations waiting for their batch, and
#'   [batches()] lists the completed ones.
#'
#' @section Writing a conditional function:
#' `conditional` is called once for each batch (or each record, when it returns
#' a plain e-variable), before any of that batch's observations are scored. It
#' receives the e-process, from which it can read:
#'
#' - [outcomes()]: the observations scored so far. Observations still waiting
#'   for their batch are never shown.
#' - `value(ep)` or `value(ep, log = TRUE)`: the e-process so far.
#' - [last_batch()] and [batches()]: the size, e-value and stored `data` of the
#'   completed batches.
#' - Its properties, such as `ep@alpha`.
#'
#' It returns either a plain e-variable, for a single record, or a [batch()],
#' which fixes how many observations the next e-value will be based on and can
#' carry `data` forward to later calls. [next_batch()] asks for this choice
#' ahead of the data, for instance to find out how many observations to
#' collect next.
#'
#' @param e_variable A function mapping a batch of records to their e-values,
#'   one per record, or a [batch()]. A batch of records is a vector, or a
#'   matrix or data frame with one record per row.
#' @param alpha Type I error rate. The null hypothesis is rejected when the
#'   e-process reaches `1 / alpha`.
#' @param conditional A function of the e-process returning the e-variable (or
#'   [batch()]) to use next. See the sections below.
#' @param stream Optional [Stream] to fetch data from; `NULL` to feed data
#'   directly with `update(ep, new_x = data)`
#'
#' @examples
#' # A fixed e-variable (i.i.d. data).
#' # H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable.
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#'
#' ep <- e_process(lr, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' decision(ep)
#' stopping_time(ep)
#'
#' # Choosing the alternative from the past (i.i.d. data).
#' # H0: a coin is fair. The alternative for the next flip is the smoothed
#' # proportion of heads seen so far.
#' plug_in <- function(ep) {
#'   past <- outcomes(ep)
#'   p_hat <- (sum(past) + 1) / (length(past) + 2)
#'   function(x) ifelse(x == 1, p_hat, 1 - p_hat) / 0.5
#' }
#'
#' ep <- e_process(conditional = plug_in, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' decision(ep)
#' stopping_time(ep)
#'
#' # A null that changes with the past (sampling without replacement).
#' # An urn holds 100 balls. H0: exactly 50 are red; the alternative says 60.
#' # Each draw removes a ball, so both hypotheses give the next draw a
#' # probability that depends on what has already been drawn.
#' urn <- function(ep, n_balls = 100, red_null = 50, red_alt = 60) {
#'   past <- outcomes(ep)
#'   # Chance the next ball is red, if the urn started with `red` red balls
#'   p_red <- function(red) {
#'     min(max(red - sum(past), 0) / (n_balls - length(past)), 1)
#'   }
#'   p_null <- p_red(red_null)
#'   p_alt <- p_red(red_alt)
#'   function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
#' }
#'
#' ep <- e_process(conditional = urn, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = sample(rep(c(1, 0), c(60, 40))))
#' decision(ep)
#' stopping_time(ep)
#' # Drawing a 51st red ball is impossible under the null, so the e-process
#' # ends up infinite
#' value(ep)
#'
#' # Choosing the batch size as you go.
#' # H0: a coin is fair. Score the flips in batches, with the alternative taken
#' # from the flips so far and each batch twice the size of the one before.
#' doubling <- function(ep) {
#'   past <- outcomes(ep)
#'   p_hat <- (sum(past) + 1) / (length(past) + 2)
#'   previous <- last_batch(ep)
#'   size <- if (is.null(previous)) 8 else 2 * previous$size
#'   batch(
#'     function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
#'     size = size,
#'     data = list(p_hat = p_hat)
#'   )
#' }
#'
#' ep <- e_process(conditional = doubling, alpha = 0.05)
#' next_batch(ep)$size  # how many flips the first e-value needs
#' set.seed(1)
#' update(ep, new_x = rbinom(100, 1, 0.7))
#' batches(ep)[c("size", "n", "e_value", "value")]
#' n_pending(ep)
#'
#' @export
e_process <- S7::new_class("e_process",
  parent = ThresholdTest,
  properties = list(
    e_variable = S7::new_union(NULL, S7::class_function, batch),
    conditional = S7::new_union(NULL, S7::class_function),
    alpha = S7::class_numeric
  ),
  constructor = function(e_variable = NULL,
                         alpha = 0.05,
                         conditional = NULL,
                         stream = NULL) {
    if (is.null(e_variable) == is.null(conditional)) {
      stop("Provide exactly one of `e_variable` and `conditional`.")
    }
    if (!is.null(e_variable) && !is.function(e_variable) &&
          !S7::S7_inherits(e_variable, batch)) {
      stop("`e_variable` must be a function or a batch().")
    }
    if (!is.null(conditional) && !is.function(conditional)) {
      stop("`conditional` must be a function.")
    }
    if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
          alpha <= 0 || alpha >= 1) {
      stop("alpha must be between 0 and 1")
    }

    S7::new_object(
      S7::S7_object(),
      e_variable = e_variable,
      conditional = conditional,
      alpha = alpha,
      lower_threshold = -Inf,
      upper_threshold = log(1 / alpha),
      stream = stream,
      description = "E-process",
      state = threshold_state()
    )
  }
)

# A function giving log e-values for a batch of records, from an e-variable:
# its own log form if it offers one, otherwise the log of its e-values.
log_e_variable <- function(e_variable) {
  if (!is.function(e_variable)) {
    stop("An e-variable must be a function of a batch of records.",
         call. = FALSE)
  }
  if (S7::S7_inherits(e_variable) && S7::prop_exists(e_variable, "log_f")) {
    log_f <- S7::prop(e_variable, "log_f")
    if (is.function(log_f)) {
      return(log_f)
    }
  }
  function(x) {
    e_values <- e_variable(x)
    if (is.numeric(e_values) && any(e_values < 0, na.rm = TRUE)) {
      stop("E-values must be non-negative.", call. = FALSE)
    }
    log(e_values)
  }
}

# Does this e-process score records one batch at a time, in order? Not when it
# has a plain e-variable, which can score every record of an update at once.
is_sequential <- function(ep) {
  !is.null(ep@conditional) || S7::S7_inherits(ep@e_variable, batch)
}

S7::method(log_increments, e_process) <- function(test, new_x, ...) {
  increments <- log_e_variable(test@e_variable)(new_x)
  check_increments(increments, n_records(new_x), what = "e-value")
  increments
}

# The batch to fill next, choosing it if that has not been done yet.
current_batch <- function(ep) {
  state <- ep@state
  if (is.null(state$current)) {
    chosen <- if (is.null(ep@conditional)) ep@e_variable else ep@conditional(ep)
    if (is.function(chosen) && !S7::S7_inherits(chosen, batch)) {
      chosen <- batch(chosen, size = 1L)
    }
    if (!S7::S7_inherits(chosen, batch)) {
      stop("`conditional` must return a function or a batch().", call. = FALSE)
    }
    state$current <- chosen
  }
  state$current
}

S7::method(consume, e_process) <- function(test, new_x, ...) {
  if (!is_sequential(test)) {
    increments <- log_increments(test, new_x)
    return(record_increments(test, increments))
  }

  state <- test@state
  state$records <- bind_records(state$records, new_x)
  n_total <- n_records(state$records)

  # The next e-variable is only chosen once there is something for it to score
  while (state$n_scored < n_total) {
    chosen <- current_batch(test)
    last <- state$n_scored + chosen@size
    if (last > n_total) {
      break
    }
    scored <- take_records(state$records, (state$n_scored + 1L):last)
    increment <- log_e_variable(chosen@e_variable)(scored)
    if (!is.numeric(increment) || length(increment) != 1L) {
      stop(
        sprintf(
          "An e-variable must give one e-value for its batch, not %d.",
          length(increment)
        ),
        call. = FALSE
      )
    }
    check_increments(increment, 1L, what = "e-value")

    # The observations before the last one in the batch change nothing
    record_increments(test, c(numeric(last - state$n - 1L), increment))
    state$n_scored <- last
    state$current <- NULL
    state$batches[[length(state$batches) + 1L]] <- list(
      size = chosen@size,
      n = last,
      log_e_value = increment,
      log_value = state$log_value,
      data = chosen@data
    )
  }

  # Whatever is left waits for its batch, and changes nothing meanwhile
  record_increments(test, numeric(n_total - state$n))
}

check_e_process <- function(ep) {
  if (!S7::S7_inherits(ep, e_process)) {
    stop("`ep` must be an e_process.", call. = FALSE)
  }
  invisible(ep)
}

#' Inspect an e-process
#'
#' @description
#' What an [e_process] has seen and done so far. These are mainly for use
#' inside a `conditional` function, which chooses the next e-variable from
#' them.
#'
#' - `outcomes()`: the observations scored so far.
#' - `n_pending()`: how many observations are waiting for their batch to be
#'   completed.
#' - `batches()`: the completed batches.
#' - `last_batch()`: the most recently completed batch.
#' - `next_batch()`: the batch that will be scored next.
#'
#' @details
#' `outcomes()` and the batch log are kept only when the e-process works
#' through its records in order, that is when it was built with `conditional`
#' or a [batch()]. With a plain `e_variable` nothing is kept, `outcomes()` is
#' `NULL` and `batches()` is empty.
#'
#' The next batch is normally chosen when its first observation arrives.
#' `next_batch()` calls `conditional` if that has not happened yet, and the
#' choice is then kept, so `conditional` is still called only once for each
#' batch.
#'
#' @param ep An [e_process].
#' @return
#' - `outcomes()`: a vector, or a matrix or data frame with one observation
#'   per row; `NULL` if no data have been received.
#' - `n_pending()`: an integer.
#' - `batches()`: a data frame with one row per completed batch: its `size`,
#'   the number of observations `n` scored once it completed, its `e_value`,
#'   the `value` of the e-process after it, and a list column `data` holding
#'   what was stored with [batch()].
#' - `last_batch()`: the last row of `batches()` as a list, or `NULL` if no
#'   batch has completed.
#' - `next_batch()`: a list with the `size` and `data` of the next batch.
#'
#' @examples
#' heads_in_ten <- function(x) {
#'   dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
#' }
#' ep <- e_process(batch(heads_in_ten, size = 10))
#' set.seed(1)
#' update(ep, new_x = rbinom(25, 1, 0.7))
#'
#' outcomes(ep)
#' n_pending(ep)
#' batches(ep)
#' last_batch(ep)$e_value
#' next_batch(ep)$size
#'
#' @name e_process_state
NULL

#' @rdname e_process_state
#' @export
outcomes <- function(ep) {
  check_e_process(ep)
  state <- ep@state
  if (is.null(state$records)) {
    return(NULL)
  }
  take_records(state$records, seq_len(state$n_scored))
}

#' @rdname e_process_state
#' @export
n_pending <- function(ep) {
  check_e_process(ep)
  n_records(ep@state$records) - ep@state$n_scored
}

#' @rdname e_process_state
#' @export
batches <- function(ep) {
  check_e_process(ep)
  log <- ep@state$batches
  field <- function(name, type) {
    vapply(log, function(b) b[[name]], type)
  }
  out <- data.frame(
    size = field("size", integer(1)),
    n = field("n", integer(1)),
    e_value = exp(field("log_e_value", numeric(1))),
    value = exp(field("log_value", numeric(1)))
  )
  out$data <- lapply(log, function(b) b$data)
  out
}

#' @rdname e_process_state
#' @export
last_batch <- function(ep) {
  check_e_process(ep)
  log <- ep@state$batches
  if (length(log) == 0L) {
    return(NULL)
  }
  last <- log[[length(log)]]
  list(
    size = last$size,
    n = last$n,
    e_value = exp(last$log_e_value),
    value = exp(last$log_value),
    data = last$data
  )
}

#' @rdname e_process_state
#' @export
next_batch <- function(ep) {
  check_e_process(ep)
  if (!is_sequential(ep)) {
    return(list(size = 1L, data = NULL))
  }
  chosen <- current_batch(ep)
  list(size = chosen@size, data = chosen@data)
}

S7::method(value, e_process) <- function(stat, n = 1L, log = FALSE, ...) {
  # The current value is defined before any data: an e-process starts at 1
  log_values <- if (n == 1L) {
    stat@state$log_value
  } else {
    tail(stat@state$history, n = n)
  }
  if (log) log_values else exp(log_values)
}

S7::method(print, e_process) <- function(x, ...) {
  cat("E-process\n")
  cat("Current e-value:", format(exp(x@state$log_value), digits = 4), "\n")
  cat("Rejection threshold:", format(1 / x@alpha, digits = 4),
      "(alpha =", x@alpha, ")\n")
  print_threshold_test(x)
  if (n_pending(x) > 0L) {
    cat("Observations waiting for their batch:", n_pending(x), "\n")
  }
  invisible(x)
}
