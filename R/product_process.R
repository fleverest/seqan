#' @include threshold_test.R batch.R
NULL

#' Product process
#'
#' @description
#' The running product of one factor per record (or per batch of records),
#' with a sequential test that rejects the null hypothesis the first time the
#' product reaches `1 / alpha`.
#'
#' Its main use is as an e-process. When every factor is an e-variable given
#' what came before it, the product is an e-process (a test supermartingale),
#' and by Ville's inequality rejecting at `1 / alpha` has Type I error at most
#' `alpha`, however long sampling continues.
#'
#' @details
#' seqan only computes the product. It cannot check that the factors it is
#' given are e-variables, so whether a product process is an e-process, and
#' whether the test has the guarantee above, is up to you.
#'
#' Give exactly one of `factor` and `conditional`:
#'
#' - `factor` uses the same factor throughout. For an e-process it must be an
#'   e-variable for each record given the records before it, as it is for
#'   independent and identically distributed records.
#' - `conditional` chooses each factor from what has happened so far. It is
#'   called with the process itself. For an e-process it must return an
#'   e-variable that is valid conditionally on the observations already scored.
#'   Use it when the alternative is learned from the past, when the null for
#'   the next observation depends on the past (e.g. sampling without
#'   replacement), when the batch size is chosen as you go, or any mix of
#'   these.
#'
#' Factors must be non-negative. The product is accumulated on the log scale.
#' If a factor is an S7 object with a function-valued `log_f` property (as the
#' random variables of the ripr package are), that is used to get log factors
#' directly; otherwise the log of its values is taken.
#'
#' The test can reject the null hypothesis but never accept it, so its
#' [decision()] is `"continue"` or `"reject_H0"`. After rejection the decision
#' and stopping time are frozen, but further data still update the product.
#' An infinite factor (for an e-variable, an outcome that is impossible under
#' the null) makes the product infinite from then on.
#'
#' `value()` returns the product; use `value(ep, log = TRUE)` for its
#' logarithm. The product starts at 1, so that is its value before any data.
#' `value(ep, n)` gives the values after each of the last `n` observations, so
#' `value(ep, Inf)` is the whole path, which is empty before any data.
#'
#' @section Batches:
#' A factor wrapped in [batch()] gives one value for several observations. The
#' process then holds observations back until the batch is complete:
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
#' a plain factor), before any of that batch's observations are scored. It
#' receives the process, from which it can read:
#'
#' - [outcomes()]: the observations scored so far. Observations still waiting
#'   for their batch are never shown.
#' - `value(ep)` or `value(ep, log = TRUE)`: the product so far.
#' - [last_batch()] and [batches()]: the size, factor and stored `data` of the
#'   completed batches.
#' - Its properties, such as `ep@alpha`.
#'
#' It returns either a plain factor, for a single record, or a [batch()],
#' which fixes how many observations the next factor will be based on and can
#' carry `data` forward to later calls. [next_batch()] asks for this choice
#' ahead of the data, for instance to find out how many observations to
#' collect next.
#'
#' @param factor A function mapping a batch of records to their factors, one
#'   per record, or a [batch()]. A batch of records is a vector, or a matrix or
#'   data frame with one record per row.
#' @param alpha Type I error rate when the process is an e-process. The null
#'   hypothesis is rejected when the product reaches `1 / alpha`.
#' @param conditional A function of the process returning the factor (or
#'   [batch()]) to use next. See the sections below.
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(ep, new_x = data)`
#'
#' @aliases e_process
#'
#' @examples
#' # A fixed e-variable (i.i.d. data).
#' # H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable.
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#'
#' ep <- product_process(lr, alpha = 0.05)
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
#' ep <- product_process(conditional = plug_in, alpha = 0.05)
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
#' ep <- product_process(conditional = urn, alpha = 0.05)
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
#' ep <- product_process(conditional = doubling, alpha = 0.05)
#' next_batch(ep)$size  # how many flips the first e-value needs
#' set.seed(1)
#' update(ep, new_x = rbinom(100, 1, 0.7))
#' batches(ep)[c("size", "n", "factor", "value")]
#' n_pending(ep)
#'
#' @export
product_process <- S7::new_class("product_process",
  parent = threshold_test,
  properties = list(
    factor = S7::new_union(NULL, S7::class_function, batch),
    conditional = S7::new_union(NULL, S7::class_function),
    alpha = S7::class_numeric
  ),
  constructor = function(factor = NULL,
                         alpha = 0.05,
                         conditional = NULL,
                         stream = NULL) {
    if (is.null(factor) == is.null(conditional)) {
      stop("Provide exactly one of `factor` and `conditional`.")
    }
    if (!is.null(factor) && !is.function(factor) &&
          !S7::S7_inherits(factor, batch)) {
      stop("`factor` must be a function or a batch().")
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
      factor = factor,
      conditional = conditional,
      alpha = alpha,
      lower_threshold = -Inf,
      upper_threshold = log(1 / alpha),
      stream = stream,
      description = "Product process",
      state = threshold_state()
    )
  }
)

# A function giving log factors for a batch of records, from a factor: its
# own log form if it offers one, otherwise the log of its values.
log_factor <- function(factor) {
  if (!is.function(factor)) {
    stop("A factor must be a function of a batch of records.",
         call. = FALSE)
  }
  if (S7::S7_inherits(factor) && S7::prop_exists(factor, "log_f")) {
    log_f <- S7::prop(factor, "log_f")
    if (is.function(log_f)) {
      return(log_f)
    }
  }
  function(x) {
    e_values <- factor(x)
    if (is.numeric(e_values) && any(e_values < 0, na.rm = TRUE)) {
      stop("Factors must be non-negative.", call. = FALSE)
    }
    log(e_values)
  }
}

# Does this process score records one batch at a time, in order? Not when it
# has a plain factor, which can score every record of an update at once.
is_sequential <- function(process) {
  !is.null(process@conditional) || S7::S7_inherits(process@factor, batch)
}

S7::method(log_increments, product_process) <- function(test, new_x, ...) {
  increments <- log_factor(test@factor)(new_x)
  check_increments(increments, n_records(new_x), what = "factor")
  increments
}

# The batch to fill next, choosing it if that has not been done yet.
current_batch <- function(process) {
  state <- process@state
  if (is.null(state$current)) {
    chosen <- if (is.null(process@conditional)) process@factor else process@conditional(process)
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

S7::method(consume, product_process) <- function(test, new_x, ...) {
  if (!is_sequential(test)) {
    increments <- log_increments(test, new_x)
    return(record_increments(test, increments))
  }

  state <- test@state
  state$records <- bind_records(state$records, new_x)
  n_total <- n_records(state$records)

  # The next factor is only chosen once there is something for it to score
  while (state$n_scored < n_total) {
    chosen <- current_batch(test)
    last <- state$n_scored + chosen@size
    if (last > n_total) {
      break
    }
    scored <- take_records(state$records, (state$n_scored + 1L):last)
    increment <- log_factor(chosen@factor)(scored)
    if (!is.numeric(increment) || length(increment) != 1L) {
      stop(
        sprintf(
          "A factor must give one value for its batch, not %d.",
          length(increment)
        ),
        call. = FALSE
      )
    }
    check_increments(increment, 1L, what = "factor")

    # The observations before the last one in the batch change nothing
    record_increments(test, c(numeric(last - state$n - 1L), increment))
    state$n_scored <- last
    state$current <- NULL
    state$batches[[length(state$batches) + 1L]] <- list(
      size = chosen@size,
      n = last,
      log_factor = increment,
      log_value = state$log_value,
      data = chosen@data
    )
  }

  # Whatever is left waits for its batch, and changes nothing meanwhile
  record_increments(test, numeric(n_total - state$n))
}

check_product_process <- function(process) {
  if (!S7::S7_inherits(process, product_process)) {
    stop("`process` must be a product_process.", call. = FALSE)
  }
  invisible(process)
}

#' Inspect a product process
#'
#' @description
#' What a [product_process] has seen and done so far. These are mainly for use
#' inside a `conditional` function, which chooses the next factor from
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
#' `outcomes()` and the batch log are kept only when the process works
#' through its records in order, that is when it was built with `conditional`
#' or a [batch()]. With a plain `factor` nothing is kept, `outcomes()` is
#' `NULL` and `batches()` is empty.
#'
#' The next batch is normally chosen when its first observation arrives.
#' `next_batch()` calls `conditional` if that has not happened yet, and the
#' choice is then kept, so `conditional` is still called only once for each
#' batch.
#'
#' @param process A [product_process].
#' @return
#' - `outcomes()`: a vector, or a matrix or data frame with one observation
#'   per row; `NULL` if no data have been received.
#' - `n_pending()`: an integer.
#' - `batches()`: a data frame with one row per completed batch: its `size`,
#'   the number of observations `n` scored once it completed, its `factor`,
#'   the `value` of the product after it, and a list column `data` holding
#'   what was stored with [batch()].
#' - `last_batch()`: the last row of `batches()` as a list, or `NULL` if no
#'   batch has completed.
#' - `next_batch()`: a list with the `size` and `data` of the next batch.
#'
#' @examples
#' heads_in_ten <- function(x) {
#'   dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
#' }
#' ep <- product_process(batch(heads_in_ten, size = 10))
#' set.seed(1)
#' update(ep, new_x = rbinom(25, 1, 0.7))
#'
#' outcomes(ep)
#' n_pending(ep)
#' batches(ep)
#' last_batch(ep)$factor
#' next_batch(ep)$size
#'
#' @name product_process_state
NULL

#' @rdname product_process_state
#' @export
outcomes <- function(process) {
  check_product_process(process)
  state <- process@state
  if (is.null(state$records)) {
    return(NULL)
  }
  take_records(state$records, seq_len(state$n_scored))
}

#' @rdname product_process_state
#' @export
n_pending <- function(process) {
  check_product_process(process)
  n_records(process@state$records) - process@state$n_scored
}

#' @rdname product_process_state
#' @export
batches <- function(process) {
  check_product_process(process)
  log <- process@state$batches
  field <- function(name, type) {
    vapply(log, function(b) b[[name]], type)
  }
  out <- data.frame(
    size = field("size", integer(1)),
    n = field("n", integer(1)),
    factor = exp(field("log_factor", numeric(1))),
    value = exp(field("log_value", numeric(1)))
  )
  out$data <- lapply(log, function(b) b$data)
  out
}

#' @rdname product_process_state
#' @export
last_batch <- function(process) {
  check_product_process(process)
  log <- process@state$batches
  if (length(log) == 0L) {
    return(NULL)
  }
  last <- log[[length(log)]]
  list(
    size = last$size,
    n = last$n,
    factor = exp(last$log_factor),
    value = exp(last$log_value),
    data = last$data
  )
}

#' @rdname product_process_state
#' @export
next_batch <- function(process) {
  check_product_process(process)
  if (!is_sequential(process)) {
    return(list(size = 1L, data = NULL))
  }
  chosen <- current_batch(process)
  list(size = chosen@size, data = chosen@data)
}

S7::method(value, product_process) <- function(process, n = 1L, log = FALSE, ...) {
  # On the natural scale by default, so the product starts at 1
  log_values <- log_values(process, n)
  if (log) log_values else exp(log_values)
}

S7::method(print, product_process) <- function(x, ...) {
  cat("Product process\n")
  cat("Current value:", format(exp(x@state$log_value), digits = 4), "\n")
  cat("Rejection threshold:", format(1 / x@alpha, digits = 4),
      "(alpha =", x@alpha, ")\n")
  print_threshold_test(x)
  if (n_pending(x) > 0L) {
    cat("Observations waiting for their batch:", n_pending(x), "\n")
  }
  invisible(x)
}
