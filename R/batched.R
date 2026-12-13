#' @include base_classes.R records.R batch.R algebra.R
NULL

#' Score a process in batches
#'
#' @description
#' A process of factors, made by scoring the values of another process: one
#' record at a time, or several at a time in batches. It is the factor
#' process to give [product_process()] when an e-variable needs a whole batch
#' of observations, or when each factor is chosen from what came before.
#'
#' Its value is the factor of a batch at the observation that completes the
#' batch, and 1 at every other observation. With batch \eqn{k} of size
#' \eqn{s_k} completed by observation
#' \deqn{n_k = s_1 + \dots + s_k, \quad n_0 = 0}{n_k = s_1 + ... + s_k, n_0 = 0}
#' and scored by a factor \eqn{E_k} computed from
#' \eqn{A_{n_{k-1}+1}, \dots, A_{n_k}}, `B <- batched(A, ...)` is
#' \deqn{B_t = E_k \text{ if } t = n_k \text{ for some } k, \quad B_t = 1 \text{ otherwise}}{B_t = E_k if t = n_k for some k, and B_t = 1 otherwise}
#'
#' For example, with batches of ten:
#'
#' | \eqn{t}   | 1 to 9 | 10         | 11 to 19 | 20         | 21 to 25 |
#' |-----------|--------|------------|----------|------------|----------|
#' | \eqn{B_t} | 1      | \eqn{E_1}  | 1        | \eqn{E_2}  | 1        |
#'
#' Multiplying by 1 changes nothing, so the running product
#' `M <- product_process(B)`,
#' \deqn{M_t = \prod_{i \le t} B_i = \prod_{k : n_k \le t} E_k}{M_t = B_1 * ... * B_t = the product of E_k over the batches k with n_k <= t}
#' stands still while a batch fills and moves when it completes.
#'
#' @details
#' Give exactly one of `factor` and `conditional`:
#'
#' - `factor` uses the same factor throughout: a function giving one factor
#'   per record, or, with `size`, one factor for each batch of `size` records.
#'   `batched(x, e, size = 10)` and `batched(x, batch(e, size = 10))` are the
#'   same; [batch()] is what a `conditional` function returns.
#' - `conditional` chooses each factor, and the size of its batch, from what
#'   has happened so far. Use it when the alternative is learned from the
#'   past, when the null for the next observation depends on the past (e.g.
#'   sampling without replacement), when the batch size is chosen as you go,
#'   or any mix of these.
#'
#' Observations are held back until their batch is complete, because an
#' incomplete batch carries no evidence:
#'
#' - [n_pending()] is the number of observations waiting for their batch,
#'   \eqn{t - n_K} once \eqn{K} batches are complete.
#' - [batches()] lists the completed batches, one row per \eqn{k}.
#' - [evidence()] is the product of the factors so far.
#'
#' Factors must be non-negative. They are kept on the log scale: if a factor
#' is an S7 object with a function-valued `log_f` property (as the random
#' variables of the ripr package are), that is used to get log factors
#' directly; otherwise the log of its values is taken. `value(b, log = TRUE)`
#' gives the log factors.
#'
#' seqan only does the arithmetic. For the product to be an e-process each
#' factor must be an e-variable given what came before it, and seqan cannot
#' check that.
#'
#' @section Writing a conditional function:
#' `conditional` is called once for each batch (or each record, when it returns
#' a plain factor), before any of that batch's observations are scored. It is
#' given the past of the batched process, from which it can read, when
#' choosing batch \eqn{k}:
#'
#' - [outcomes()]: the observations scored so far,
#'   \eqn{A_1, \dots, A_{n_{k-1}}}. Observations still waiting for their
#'   batch are never shown.
#' - [evidence()]: the product of the factors so far, \eqn{M_{n_{k-1}}}. Use
#'   `evidence(past, log = TRUE)` for its logarithm.
#' - [last_batch()] and [batches()]: the size, factor and stored `data` of the
#'   completed batches, so `last_batch(past)$size` is \eqn{s_{k-1}} and
#'   `last_batch(past)$factor` is \eqn{E_{k-1}}.
#'
#' It returns either a plain factor, for a single record, or a [batch()]
#' giving \eqn{E_k} and \eqn{s_k}, which fixes how many observations the
#' next factor will be based on and can carry `data` forward to later calls.
#' Outside the function, [next_batch()] asks for this choice ahead of the
#' data, for instance to find out how many observations to collect next.
#'
#' What the function is given is the past, not the process. `value()`,
#' `n_obs()`, [n_pending()] and [next_batch()] are errors on it: the value of
#' a batched process is its latest factor, not the product, and the others
#' would tell the function about observations beyond \eqn{n_{k-1}}.
#'
#' For the same reason, do not read any other process inside the function.
#' Its value may already include observations beyond \eqn{n_{k-1}} when
#' `conditional` is called, and the choice would then depend on data it
#' should not have seen.
#'
#' `evidence()` is the product of this process's own factors. It is the value
#' of `product_process(b)`, but not of a product that multiplies in anything
#' else as well.
#'
#' A conditional function that needs a threshold or an error rate, say to
#' judge how much more data is needed, should take it from where the function
#' was defined.
#'
#' @param x The [process] whose values are scored, such as [observations()]
#'   or a [combine()] of it.
#' @param factor A function mapping a batch of records to their factors, one
#'   per record, or a [batch()]. A batch of records is a vector, or a matrix
#'   or data frame with one record per row.
#' @param size With a function as `factor`: the number of records in each
#'   batch, for a function that gives one value for the whole batch.
#' @param conditional A function of the past of the batched process,
#'   returning the factor (or [batch()]) to use next. See the section below.
#'
#' @return A [process].
#'
#' @examples
#' # Batches of a fixed size.
#' # H0: a coin is fair, against heads having probability 0.7, ten flips at
#' # a time.
#' heads_in_ten <- function(x) {
#'   dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
#' }
#' flips <- observations()
#' b <- batched(flips, heads_in_ten, size = 10)
#' m <- product_process(b)
#'
#' set.seed(1)
#' update(m, new_x = rbinom(25, 1, 0.7))
#' round(value(b, Inf), 3)   # 1, except where a batch completes
#' round(value(m, Inf), 3)   # their running product
#' batches(b)[c("size", "n", "factor", "value")]
#' n_pending(b)
#'
#' # A null that changes with the past (sampling without replacement).
#' # An urn holds 100 balls. H0: exactly 50 are red; the alternative says 60.
#' # Each draw removes a ball, so both hypotheses give the next draw a
#' # probability that depends on what has already been drawn.
#' urn <- function(past, n_balls = 100, red_null = 50, red_alt = 60) {
#'   scored <- outcomes(past)
#'   # Chance the next ball is red, if the urn started with `red` red balls
#'   p_red <- function(red) {
#'     min(max(red - sum(scored), 0) / (n_balls - length(scored)), 1)
#'   }
#'   p_null <- p_red(red_null)
#'   p_alt <- p_red(red_alt)
#'   function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
#' }
#'
#' m <- product_process(batched(observations(), conditional = urn))
#' set.seed(1)
#' update(m, new_x = sample(rep(c(1, 0), c(60, 40))))
#' # Drawing a 51st red ball is impossible under the null, so the e-process
#' # ends up infinite
#' value(m)
#'
#' # Choosing the batch size as you go.
#' # H0: a coin is fair. Score the flips in batches, with the alternative taken
#' # from the flips so far, and small batches once the evidence is strong.
#' adaptive <- function(past) {
#'   scored <- outcomes(past)
#'   p_hat <- (sum(scored) + 1) / (length(scored) + 2)
#'   size <- if (evidence(past) < 4) 20 else 5
#'   batch(
#'     function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
#'     size = size,
#'     data = list(p_hat = p_hat)
#'   )
#' }
#'
#' b <- batched(observations(), conditional = adaptive)
#' m <- product_process(b)
#' next_batch(b)$size  # how many flips the first e-value needs
#' set.seed(2)
#' update(m, new_x = rbinom(78, 1, 0.7))
#' batches(b)[c("size", "n", "factor", "value")]
#' n_pending(b)
#'
#' # Batches of another process.
#' # Votes for candidates 1, 2 and 3. Two products share the same votes, each
#' # scoring its own recoding of them in batches of ten.
#' votes <- observations()
#' ten <- function(x) dbinom(sum(x), 10, 0.5) / dbinom(sum(x), 10, 1 / 3)
#' m_1 <- product_process(
#'   batched(combine(\(v) as.numeric(v == 1), votes), ten, size = 10)
#' )
#' m_2 <- product_process(
#'   batched(combine(\(v) as.numeric(v == 2), votes), ten, size = 10)
#' )
#' set.seed(1)
#' update(votes, new_x = sample(1:3, 45, replace = TRUE, prob = c(5, 3, 2)))
#' value(m_1)
#' value(m_2)
#'
#' @export
batched <- S7::new_class("batched",
  parent = process,
  properties = list(
    x = process,
    factor = S7::new_union(NULL, S7::class_function, batch),
    conditional = S7::new_union(NULL, S7::class_function)
  ),
  constructor = function(x, factor = NULL, size = NULL, conditional = NULL) {
    check_process(x, "x")
    if (is.null(factor) == is.null(conditional)) {
      stop("Provide exactly one of `factor` and `conditional`.", call. = FALSE)
    }
    if (!is.null(factor) && !is.function(factor) &&
          !S7::S7_inherits(factor, batch)) {
      stop("`factor` must be a function or a batch().", call. = FALSE)
    }
    if (!is.null(conditional) && !is.function(conditional)) {
      stop("`conditional` must be a function.", call. = FALSE)
    }
    if (!is.null(size)) {
      if (!is.function(factor) || S7::S7_inherits(factor, batch)) {
        stop(
          "`size` goes with a function as `factor`. A batch() already has a ",
          "size, and `conditional` chooses its own.",
          call. = FALSE
        )
      }
      factor <- batch(factor, size = size)
    }

    state <- new.env(parent = emptyenv())
    reset_batched_state(state)

    S7::new_object(
      S7::S7_object(),
      x = x,
      factor = factor,
      conditional = conditional,
      stream = NULL,
      description = paste0(x@description, ", scored"),
      state = state
    )
  }
)

reset_batched_state <- function(state) {
  state$log_value <- 0 # Log of the product of the factors so far
  # Log of the factor at each observation. Only the first `t` entries are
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

# Record log factors, one per observation, and add them to the running total.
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
  history[(state$t + 1L):n_after] <- increments
  state$history <- history
  state$log_value <- totals[n_new]
  state$t <- n_after

  invisible(process)
}

# The log of the factor at each observation so far.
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
      process@conditional(past_of(process))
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

# Bring a batched process up to date with `x`, as described under
# "Incremental paths" in base_classes.R: the values of `x` not yet seen are
# taken in and scored, or all of them from the start if the past of `x` may
# have changed. Nothing happens while this is already under way, which is when
# `conditional` reads the process.
catch_up <- function(process) {
  state <- process@state
  if (isTRUE(state$catching_up) ||
        identical(state$version, data_version$count)) {
    return(invisible(process))
  }
  state$catching_up <- TRUE
  on.exit(state$catching_up <- FALSE)

  x <- process@x
  seen <- input_epoch(x)
  t <- as.integer(input_clock(x))
  if (!identical(state$resets, data_version$resets) ||
        !identical(state$seen, seen) || t < state$t) {
    # Something was reset, or the earlier values of `x` may have changed, so
    # what `x` holds may not continue what was scored
    reset_batched_state(state)
    state$catching_up <- TRUE
    state$resets <- data_version$resets
    state$seen <- seen
    state$epoch <- new_epoch()
  }
  if (t > state$t) {
    consume_or_restore(process, input_range(x, state$t + 1L, t))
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

#' @rdname update.process
#' @usage NULL
S7::method(update, batched) <- function(object, new_x = NULL, ...) {
  # Scored straight away, so that a factor that fails is reported here and
  # the data it could not score are not kept
  update_leaves(object, new_x, settle = function() catch_up(object))
}

S7::method(reset, batched) <- function(object, ...) reset_leaves(object)

S7::method(leaves, batched) <- function(process, ...) leaves(process@x)

S7::method(n_obs, batched) <- function(process, ...) n_obs(process@x)

S7::method(path, batched) <- function(process, log = FALSE, ...) {
  catch_up(process)
  log_factors <- log_history(process@state)
  if (log) log_factors else exp(log_factors)
}

S7::method(path_range, batched) <- function(process, from, to, log = FALSE,
                                           ...) {
  catch_up(process)
  log_factors <- process@state$history[from:to]
  if (log) log_factors else exp(log_factors)
}

# See "Incremental paths" in base_classes.R
S7::method(epoch, batched) <- function(process, ...) {
  catch_up(process)
  process@state$epoch
}

S7::method(initial, batched) <- function(process, log = FALSE, ...) {
  # No factor yet, which leaves a product where it is
  if (log) 0 else 1
}

S7::method(value, batched) <- function(process, n = 1L, log = FALSE, ...) {
  value_from_path(process, n = n, log = log)
}

S7::method(print, batched) <- function(x, ...) {
  cat("Batched process\n")
  cat("Scoring:", x@x@description, "\n")
  cat("Product of the factors so far:", format(evidence(x), digits = 4), "\n")
  cat("Number of observations:", n_obs(x), "\n")
  cat("Completed batches:", x@state$n_batches, "\n")
  if (n_pending(x) > 0L) {
    cat("Observations waiting for their batch:", n_pending(x), "\n")
  }
  invisible(x)
}

# What a conditional function is handed: the past of a batched process, as
# far as the batch about to be chosen. It reads the same state as the process
# but is not a process, so that the rule cannot read (or do) anything through
# it that it should not: value() would be the latest factor and n_obs() would
# count observations beyond the batch, and neither is the past.
batch_past <- S7::new_class("batch_past",
  properties = list(state = S7::class_environment)
)

# Made once for each batched process, and kept
past_of <- function(process) {
  state <- process@state
  if (is.null(state$past)) {
    state$past <- batch_past(state = state)
  }
  state$past
}

is_past <- function(x) S7::S7_inherits(x, batch_past)

not_in_the_past <- function(what, instead = NULL) {
  stop(
    sprintf("`%s` is not available inside a conditional function.", what),
    if (!is.null(instead)) paste0(" ", instead),
    "\nThe function is given the past of the batched process, which can be ",
    "read with outcomes(), evidence(), last_batch() and batches().",
    call. = FALSE
  )
}

S7::method(value, batch_past) <- function(process, n = 1L, ...) {
  not_in_the_past("value()", "Use evidence() for the product so far.")
}

S7::method(n_obs, batch_past) <- function(process, ...) {
  not_in_the_past("n_obs()", "Use length(outcomes()) for the number scored.")
}

S7::method(update, batch_past) <- function(object, ...) {
  not_in_the_past("update()")
}

S7::method(reset, batch_past) <- function(object, ...) {
  not_in_the_past("reset()")
}

S7::method(predictable, batch_past) <- function(process, ...) {
  not_in_the_past("predictable()")
}

S7::method(print, batch_past) <- function(x, ...) {
  state <- x@state
  cat("The past of a batched process\n")
  cat("Observations scored:", state$n_scored, "\n")
  cat("Completed batches:", state$n_batches, "\n")
  cat(
    "Product of the factors so far:",
    format(exp(state$log_value), digits = 4), "\n"
  )
  invisible(x)
}

# The state to inspect: of a batched process, of the factor of a product, or
# of the past handed to a conditional function.
batched_state <- function(process) {
  if (is_past(process)) {
    return(process@state)
  }
  as_batched(process)@state
}

# The batched process behind `process`: itself, or the factor of a product.
as_batched <- function(process, what = NULL) {
  if (is_past(process)) {
    not_in_the_past(what)
  }
  if (S7::S7_inherits(process, product_process)) {
    process <- process@factor
  }
  if (!S7::S7_inherits(process, batched)) {
    stop(
      "`process` must be a batched() process, or a product of one.",
      call. = FALSE
    )
  }
  catch_up(process)
  process
}

#' Inspect a batched process
#'
#' @description
#' What a [batched()] process has seen and done so far. The first four are
#' also what a `conditional` function reads the past with, to choose the next
#' factor.
#'
#' - `outcomes()`: the observations scored so far.
#' - `evidence()`: the product of the factors so far.
#' - `batches()`: the completed batches.
#' - `last_batch()`: the most recently completed batch.
#' - `n_pending()`: how many observations are waiting for their batch to be
#'   completed.
#' - `next_batch()`: the batch that will be scored next.
#'
#' @details
#' In the notation of `vignette("notation")`, with \eqn{K} batches complete
#' after \eqn{t} observations: `outcomes()` is \eqn{A_1, \dots, A_{n_K}},
#' `evidence()` is \eqn{M_{n_K} = E_1 \cdots E_K}{M_(n_K) = E_1 * ... * E_K},
#' `n_pending()` is \eqn{t - n_K}, the rows of `batches()` give \eqn{s_k},
#' \eqn{n_k}, \eqn{E_k} and \eqn{M_{n_k}}, and `next_batch()$size` is
#' \eqn{s_{K+1}}.
#'
#' Each also accepts a [product_process()] whose factor is a batched process,
#' and reads that.
#'
#' `outcomes()` and the batch log are kept only when records are scored in
#' order, that is with `conditional` or a [batch()]. With a plain function as
#' `factor` nothing is kept, `outcomes()` is `NULL` and `batches()` is empty.
#'
#' The next batch is normally chosen when its first observation arrives.
#' `next_batch()` calls `conditional` if that has not happened yet, and the
#' choice is then kept, so `conditional` is still called only once for each
#' batch.
#'
#' @param process A [batched()] process, or a [product_process()] of one.
#'   Inside a `conditional` function, the past it is given, for `outcomes()`,
#'   `evidence()`, `batches()` and `last_batch()`.
#' @param log For `evidence()`: if `TRUE`, the log of the product.
#' @return
#' - `outcomes()`: a vector, or a matrix or data frame with one observation
#'   per row; `NULL` if no data have been received.
#' - `evidence()`: a number; 1 before any batch is complete.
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
#' b <- batched(observations(), heads_in_ten, size = 10)
#' set.seed(1)
#' update(b, new_x = rbinom(25, 1, 0.7))
#'
#' outcomes(b)
#' evidence(b)
#' n_pending(b)
#' batches(b)
#' last_batch(b)$factor
#' next_batch(b)$size
#'
#' @name batched_state
#' @aliases product_process_state
NULL

#' @rdname batched_state
#' @export
outcomes <- function(process) {
  state <- batched_state(process)
  if (is.null(state$records)) {
    return(NULL)
  }
  take_records(state$records, seq_len(state$n_scored))
}

#' @rdname batched_state
#' @export
evidence <- function(process, log = FALSE) {
  log_value <- batched_state(process)$log_value
  if (log) log_value else exp(log_value)
}

#' @rdname batched_state
#' @export
n_pending <- function(process) {
  state <- as_batched(process, "n_pending()")@state
  n_records(state$records) - state$n_scored
}

#' @rdname batched_state
#' @export
batches <- function(process) {
  log <- batch_log(batched_state(process))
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

#' @rdname batched_state
#' @export
last_batch <- function(process) {
  state <- batched_state(process)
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

#' @rdname batched_state
#' @export
next_batch <- function(process) {
  process <- as_batched(process, "next_batch()")
  if (!is_sequential(process)) {
    return(list(size = 1L, data = NULL))
  }
  chosen <- current_batch(process)
  list(size = chosen$size, data = chosen$data)
}
