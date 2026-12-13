#' @include base_classes.R records.R batch.R
NULL

#' Product process
#'
#' @description
#' The running product of one factor per record (or per batch of records).
#' With a function `f` as the factor, `M <- product_process(f)` is
#' \deqn{M_0 = 1, \quad M_t = \prod_{i \le t} f(X_i)}{M_0 = 1, M_t = f(X_1) * ... * f(X_t)}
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
#' A product process knows nothing about tests or error rates, and never
#' stops: it can always be given more data. The first infinite value it takes
#' is absorbing, so an infinite factor (for an e-variable, an outcome that is
#' impossible under the null) makes the product infinite from then on, and a
#' zero factor makes it zero from then on.
#'
#' `value()` returns the product; use `value(ep, log = TRUE)` for its
#' logarithm. The product starts at 1, so that is its value before any data.
#' `value(ep, n)` gives the values after each of the last `n` observations, so
#' `value(ep, Inf)` is the whole path, which is empty before any data.
#'
#' @section Batches:
#' A factor wrapped in [batch()] gives one value for several observations. The
#' process then holds observations back until the batch is complete. Batch
#' \eqn{k} has size \eqn{s_k}, is completed by observation
#' \deqn{n_k = s_1 + \dots + s_k, \quad n_0 = 0}{n_k = s_1 + ... + s_k, n_0 = 0}
#' and has factor \eqn{E_k}, computed from
#' \eqn{X_{n_{k-1}+1}, \dots, X_{n_k}}. The product moves only when a batch
#' completes:
#' \deqn{M_t = \prod_{k : n_k \le t} E_k}{M_t = product of E_k over the batches k with n_k <= t}
#'
#' - The history has one entry per observation received. It changes only at the
#'   observation that completes a batch and repeats the previous value in
#'   between, because an incomplete batch carries no evidence.
#' - `n_obs()` counts observations, so a stopping rule fires at the
#'   observation that completed the batch which triggered it.
#' - [n_pending()] is the number of observations waiting for their batch,
#'   \eqn{t - n_K} once \eqn{K} batches are complete, and [batches()] lists
#'   the completed ones: one row per \eqn{k}, giving \eqn{s_k}, \eqn{n_k},
#'   \eqn{E_k} and \eqn{M_{n_k}}.
#'
#' @section A factor that is a process:
#' The factor can itself be a process, built from other processes with
#' [observations()], [`lag()`][lag.process], [combine()] and the running
#' summaries. The product is then worked out from the values of that process,
#' so that `B <- product_process(A)` is
#' \deqn{B_0 = 1, \quad B_t = \prod_{i \le t} A_i}{B_0 = 1, B_t = A_1 * ... * A_t}
#' and it takes its data through `A`: `update()` passes the data down to the
#' observations underneath. Use this when each factor depends on quantities
#' that are cheap to keep up to date, such as a running mean of the earlier
#' observations. `vignette("building-test-processes")` builds the ALPHA
#' martingale this way.
#'
#' Batches, `conditional` and the functions for inspecting them do not apply
#' to a product of a factor process.
#'
#' @section Applying a factor to another process:
#' With `x`, the factor (or `conditional`) is applied to the values of the
#' process `x` in place of data of its own. The values of `x` are scored
#' exactly as data would be, so batches, `conditional` and the functions for
#' inspecting them all work, and [outcomes()] gives the values of `x` scored
#' so far. `update()` passes the data down to the observations underneath
#' `x`. With `x = A`, read \eqn{A_i} for \eqn{X_i} in every formula above.
#'
#' Use this to give a batched or adaptive product the same recoded
#' observations as other processes: for instance, each of several products
#' applied to a different [combine()] of one shared [observations()].
#'
#' For a plain function `f`, `product_process(f, x = x)` is the same process
#' as `product_process(combine(f, x, vectorised = TRUE))`.
#'
#' @section Writing a conditional function:
#' `conditional` is called once for each batch (or each record, when it returns
#' a plain factor), before any of that batch's observations are scored. It
#' receives the process, from which it can read, when choosing batch \eqn{k}:
#'
#' - [outcomes()]: the observations scored so far,
#'   \eqn{X_1, \dots, X_{n_{k-1}}}. Observations still waiting for their
#'   batch are never shown.
#' - `value(ep)` or `value(ep, log = TRUE)`: the product so far,
#'   \eqn{M_{n_{k-1}}}.
#' - [last_batch()] and [batches()]: the size, factor and stored `data` of the
#'   completed batches, so `last_batch(ep)$size` is \eqn{s_{k-1}} and
#'   `last_batch(ep)$factor` is \eqn{E_{k-1}}.
#'
#' It returns either a plain factor, for a single record, or a [batch()]
#' giving \eqn{E_k} and \eqn{s_k}, which fixes how many observations the
#' next factor will be based on and can carry `data` forward to later calls.
#' [next_batch()] asks for this choice ahead of the data, for instance to find
#' out how many observations to collect next.
#'
#' The process does not know what it will be tested against. A conditional
#' function that needs a threshold or an error rate, say to judge how much
#' more data is needed, should take it from where the function was defined.
#'
#' @param factor A function mapping a batch of records to their factors, one
#'   per record, or a [batch()]. A batch of records is a vector, or a matrix or
#'   data frame with one record per row. Alternatively a [process] whose value
#'   after each observation is the factor for that observation; see the
#'   section below.
#' @param conditional A function of the process returning the factor (or
#'   [batch()]) to use next. See the sections below.
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(ep, new_x = data)`
#' @param x Optional [process] whose values are scored in place of data. Not
#'   with `stream`, nor with a `factor` that is a process.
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
#' # Choosing the alternative from the past (i.i.d. data).
#' # H0: a coin is fair. The alternative for the next flip is the smoothed
#' # proportion of heads seen so far.
#' plug_in <- function(ep) {
#'   past <- outcomes(ep)
#'   p_hat <- (sum(past) + 1) / (length(past) + 2)
#'   function(x) ifelse(x == 1, p_hat, 1 - p_hat) / 0.5
#' }
#'
#' ep <- product_process(conditional = plug_in)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' stopping_time(above(1 / 0.05), ep)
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
#' ep <- product_process(conditional = urn)
#' set.seed(1)
#' update(ep, new_x = sample(rep(c(1, 0), c(60, 40))))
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
#' ep <- product_process(conditional = doubling)
#' next_batch(ep)$size  # how many flips the first e-value needs
#' set.seed(1)
#' update(ep, new_x = rbinom(100, 1, 0.7))
#' batches(ep)[c("size", "n", "factor", "value")]
#' n_pending(ep)
#'
#' # A factor that is itself a process.
#' # The plug-in bet again: before each flip, guess the chance of heads from
#' # the flips so far, and bet accordingly against a fair coin.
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
#' # A batched factor applied to another process.
#' # Votes for candidates 1, 2 and 3. Two products share the same votes, each
#' # scoring its own recoding of them in batches of ten.
#' votes <- observations()
#' is_1 <- combine(\(v) as.numeric(v == 1), votes)
#' is_2 <- combine(\(v) as.numeric(v == 2), votes)
#' ten <- function(p1) {
#'   batch(\(x) dbinom(sum(x), 10, p1) / dbinom(sum(x), 10, 1 / 3), size = 10)
#' }
#' ep_1 <- product_process(ten(0.5), x = is_1)
#' ep_2 <- product_process(ten(0.5), x = is_2)
#'
#' set.seed(1)
#' update(votes, new_x = sample(1:3, 45, replace = TRUE, prob = c(5, 3, 2)))
#' value(ep_1)
#' value(ep_2)
#' n_pending(ep_1)
#'
#' @export
product_process <- S7::new_class("product_process",
  parent = process,
  properties = list(
    factor = S7::new_union(NULL, S7::class_function, batch, process),
    conditional = S7::new_union(NULL, S7::class_function),
    x = S7::new_union(NULL, process)
  ),
  constructor = function(factor = NULL, conditional = NULL, stream = NULL,
                         x = NULL) {
    if (is.null(factor) == is.null(conditional)) {
      stop("Provide exactly one of `factor` and `conditional`.")
    }
    if (!is.null(factor) && !is.function(factor) &&
          !S7::S7_inherits(factor, batch) &&
          !S7::S7_inherits(factor, process)) {
      stop("`factor` must be a function, a batch() or a process.")
    }
    if (S7::S7_inherits(factor, process) && !is.null(stream)) {
      stop(
        "A product of a factor process takes its data from that process, ",
        "so it cannot have a stream of its own."
      )
    }
    if (!is.null(conditional) && !is.function(conditional)) {
      stop("`conditional` must be a function.")
    }
    if (!is.null(x)) {
      if (!S7::S7_inherits(x, process)) {
        stop("`x` must be a process.")
      }
      if (S7::S7_inherits(factor, process)) {
        stop(
          "A factor process already gives the factors themselves, so it ",
          "cannot be applied to `x`. Use combine() to build it from `x`."
        )
      }
      if (!is.null(stream)) {
        stop(
          "A product of the values of `x` takes its data from that process, ",
          "so it cannot have a stream of its own."
        )
      }
    }

    state <- new.env(parent = emptyenv())
    reset_product_state(state)

    S7::new_object(
      S7::S7_object(),
      factor = factor,
      conditional = conditional,
      x = x,
      stream = stream,
      description = "Product process",
      state = state
    )
  }
)

reset_product_state <- function(state) {
  state$log_value <- 0 # Log of the running product
  # Log of the product after each observation. Only the first `t` entries are
  # in use: the vector is grown by doubling, so that adding observations one
  # at a time does not copy the whole history each time.
  state$history <- numeric(0)
  state$t <- 0L
  # Used only when records are scored one batch at a time, in order
  state$records <- NULL # Every record received, scored or not
  state$n_scored <- 0L # How many of them belong to completed batches
  state$current <- NULL # The batch now being filled
  # Completed batches. Only the first `n_batches` entries are in use
  state$batches <- list()
  state$n_batches <- 0L
  invisible(state)
}

# A factor that is known on the log scale: an ordinary factor function that
# also carries its own logarithm, so that nothing is lost going there and back.
log_scale_factor <- S7::new_class("log_scale_factor",
  parent = S7::class_function,
  properties = list(log_f = S7::class_function),
  constructor = function(log_f) {
    S7::new_object(function(x) exp(log_f(x)), log_f = log_f)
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
    values <- factor(x)
    if (is.numeric(values) && any(values < 0, na.rm = TRUE)) {
      stop("Factors must be non-negative.", call. = FALSE)
    }
    log(values)
  }
}

# Running totals after each increment, starting from `start`. The first
# infinite total is absorbing, so that e.g. an infinite factor followed by a
# zero one stays infinite rather than becoming NaN.
accumulate <- function(start, increments) {
  totals <- cumsum(c(start, increments))
  absorbed <- which(!is.finite(totals))
  if (length(absorbed) > 0L) {
    first <- absorbed[1L]
    totals[first:length(totals)] <- totals[first]
  }
  totals[-1L]
}

check_increments <- function(increments, n_new) {
  if (!is.numeric(increments) || length(increments) != n_new) {
    stop(
      sprintf(
        "Expected one factor per record (%d), but got %s of length %d.",
        n_new, class(increments)[1L], length(increments)
      ),
      "\nFunctions applied to a batch of records must be vectorised over it.",
      call. = FALSE
    )
  }
  if (anyNA(increments)) {
    stop("Got a missing or undefined factor.", call. = FALSE)
  }
  invisible(increments)
}

# Add log factors (one per observation) to the running total.
record_increments <- function(process, increments) {
  n_new <- length(increments)
  if (n_new == 0L) {
    return(invisible(process))
  }
  state <- process@state
  totals <- accumulate(state$log_value, increments)

  n_after <- state$t + n_new
  # Take the history out of the state while changing it, so that it is
  # modified in place and not copied
  history <- state$history
  state$history <- NULL
  if (n_after > length(history)) {
    length(history) <- max(n_after, 2L * length(history))
  }
  history[(state$t + 1L):n_after] <- totals
  state$history <- history
  state$log_value <- totals[n_new]
  state$t <- n_after

  invisible(process)
}

# The log of the product after each observation so far.
log_history <- function(state) {
  state$history[seq_len(state$t)]
}

# Add a completed batch to the log.
log_batch <- function(state, entry) {
  n_after <- state$n_batches + 1L
  # Taken out of the state while changing it, as for the history
  batches <- state$batches
  state$batches <- NULL
  if (n_after > length(batches)) {
    length(batches) <- max(8L, 2L * length(batches))
  }
  batches[[n_after]] <- entry
  state$batches <- batches
  state$n_batches <- n_after
  invisible(state)
}

# The completed batches.
batch_log <- function(state) {
  state$batches[seq_len(state$n_batches)]
}

# Does this process score records one batch at a time, in order? Not when it
# has a plain factor, which can score every record of an update at once.
is_sequential <- function(process) {
  !is.null(process@conditional) || S7::S7_inherits(process@factor, batch)
}

# The batch to fill next, choosing it if that has not been done yet: a list
# with its `factor`, `size` and `data`. A plain factor scores one record.
current_batch <- function(process) {
  state <- process@state
  if (is.null(state$current)) {
    chosen <- if (is.null(process@conditional)) {
      process@factor
    } else {
      process@conditional(process)
    }
    state$current <- if (S7::S7_inherits(chosen, batch)) {
      list(factor = chosen@factor, size = chosen@size, data = chosen@data)
    } else if (is.function(chosen)) {
      list(factor = chosen, size = 1L, data = NULL)
    } else {
      stop("`conditional` must return a function or a batch().", call. = FALSE)
    }
  }
  state$current
}

#' @rdname update.process
#' @usage NULL
S7::method(update, product_process) <- function(object, new_x = NULL, ...) {
  if (has_factor_process(object) || has_input_process(object)) {
    return(update_leaves(object, new_x))
  }

  new_x <- new_data(object, new_x)
  if (n_records(new_x) == 0L) {
    return(invisible(object))
  }
  consume_or_restore(object, new_x)

  invisible(object)
}

# Take in new records, all or nothing: if anything fails part-way, put the
# state back as it was.
consume_or_restore <- function(process, new_x) {
  state <- process@state
  snapshot <- as.list.environment(state, all.names = TRUE)
  done <- FALSE
  on.exit(
    if (!done) {
      rm(list = ls(state, all.names = TRUE), envir = state)
      list2env(snapshot, envir = state)
    }
  )
  consume(process, new_x)
  done <- TRUE
  invisible(process)
}

# Does the product score the values of another process, not data of its own?
has_input_process <- function(x) !is.null(x@x)

# Bring a product of the values of `x` up to date with `x`. The values not
# yet seen are taken in exactly as new data would be. Nothing happens while
# this is already under way, which is when `conditional` reads the process.
catch_up <- function(process) {
  state <- process@state
  if (!has_input_process(process) || isTRUE(state$catching_up) ||
        identical(state$version, data_version$count)) {
    return(invisible(process))
  }
  state$catching_up <- TRUE
  on.exit(state$catching_up <- FALSE)

  if (!identical(state$resets, data_version$resets)) {
    # Something was reset, so what `x` holds may not continue what was seen
    reset_product_state(state)
    state$catching_up <- TRUE
    state$resets <- data_version$resets
  }
  values <- path(process@x)
  n_values <- n_records(values)
  if (n_values > state$t) {
    consume_or_restore(
      process, take_records(values, (state$t + 1L):n_values)
    )
  }
  state$version <- data_version$count
  invisible(process)
}

# Take in new records: all at once with a plain factor, otherwise one batch at
# a time, choosing each batch only once there is something for it to score.
consume <- function(process, new_x) {
  if (!is_sequential(process)) {
    increments <- log_factor(process@factor)(new_x)
    check_increments(increments, n_records(new_x))
    return(record_increments(process, increments))
  }

  state <- process@state
  state$records <- bind_records(state$records, new_x)
  n_total <- n_records(state$records)

  while (state$n_scored < n_total) {
    chosen <- current_batch(process)
    last <- state$n_scored + chosen$size
    if (last > n_total) {
      break
    }
    scored <- take_records(state$records, (state$n_scored + 1L):last)
    increment <- log_factor(chosen$factor)(scored)
    if (!is.numeric(increment) || length(increment) != 1L) {
      stop(
        sprintf(
          "A factor must give one value for its batch, not %d.",
          length(increment)
        ),
        call. = FALSE
      )
    }
    check_increments(increment, 1L)

    # The observations before the last one in the batch change nothing
    record_increments(process, c(numeric(last - state$t - 1L), increment))
    state$n_scored <- last
    state$current <- NULL
    log_batch(state, list(
      size = chosen$size,
      n = last,
      log_factor = increment,
      log_value = state$log_value,
      data = chosen$data
    ))
  }

  # Whatever is left waits for its batch, and changes nothing meanwhile
  record_increments(process, numeric(n_total - state$t))
}

S7::method(reset, product_process) <- function(object, ...) {
  if (has_factor_process(object) || has_input_process(object)) {
    return(reset_leaves(object))
  }
  reset_product_state(object@state)

  # Reset stream if attached
  if (!is.null(object@stream)) {
    reset(object@stream)
  }

  invisible(object)
}

S7::method(n_obs, product_process) <- function(process, ...) {
  if (has_factor_process(process)) {
    return(n_obs(process@factor))
  }
  if (has_input_process(process)) {
    return(n_obs(process@x))
  }
  process@state$t
}

S7::method(path, product_process) <- function(process, log = FALSE, ...) {
  log_values <- if (has_factor_process(process)) {
    factor_process_log_path(process@factor)
  } else {
    catch_up(process)
    log_history(process@state)
  }
  if (log) log_values else exp(log_values)
}

S7::method(leaves, product_process) <- function(process, ...) {
  if (has_factor_process(process)) {
    leaves(process@factor)
  } else if (has_input_process(process)) {
    leaves(process@x)
  } else {
    list(process)
  }
}

S7::method(predictable, product_process) <- function(process, ...) {
  # A product of predictable factors is predictable; one that scores data,
  # or the values of another process, with a function is not
  has_factor_process(process) && predictable(process@factor)
}

# Is the factor itself a process, with the product worked out from its path?
has_factor_process <- function(x) S7::S7_inherits(x@factor, process)

# The log of the running product of a factor process.
factor_process_log_path <- function(factor) {
  factors <- path(factor)
  if (is_tabular(factors) || !is.numeric(factors)) {
    stop("The factor process must take single numeric values.", call. = FALSE)
  }
  if (anyNA(factors)) {
    stop("The factor process has a missing or undefined value.", call. = FALSE)
  }
  if (any(factors < 0)) {
    stop("Factors must be non-negative.", call. = FALSE)
  }
  accumulate(0, log(factors))
}

S7::method(initial, product_process) <- function(process, log = FALSE, ...) {
  # The product starts at 1
  if (log) 0 else 1
}

S7::method(value, product_process) <- function(process, n = 1L, log = FALSE,
                                               ...) {
  # On the natural scale by default, so the product starts at 1. The current
  # value comes from the running total, which is exact before any data too.
  if (n == 1L && !has_factor_process(process)) {
    catch_up(process)
    log_value <- process@state$log_value
    return(if (log) log_value else exp(log_value))
  }
  value_from_path(process, n = n, log = log)
}

S7::method(print, product_process) <- function(x, ...) {
  cat("Product process\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  if (has_factor_process(x)) {
    cat("Factor:", x@factor@description, "\n")
    return(invisible(x))
  }
  if (has_input_process(x)) {
    cat("Applied to:", x@x@description, "\n")
  } else {
    cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  }
  if (n_pending(x) > 0L) {
    cat("Observations waiting for their batch:", n_pending(x), "\n")
  }
  invisible(x)
}

check_product_process <- function(process) {
  if (!S7::S7_inherits(process, product_process)) {
    stop("`process` must be a product_process.", call. = FALSE)
  }
  catch_up(process)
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
  log <- batch_log(process@state)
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
  state <- process@state
  if (state$n_batches == 0L) {
    return(NULL)
  }
  last <- state$batches[[state$n_batches]]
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
  list(size = chosen$size, data = chosen$data)
}
