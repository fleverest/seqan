#' @include base_classes.R records.R
NULL

# The summaries seqan provides: counts, sums, means and variances of the values
# seen so far. Each has a version that receives data itself and keeps only its
# running totals (defined first), and a version that summarises another process
# (at the end). The exported functions choose between them.

# Counter ---------------------------------------------------------------------

#' Counter
#'
#' @description
#' A simple process that counts the number of records seen so far: the
#' elements of a vector, or the rows of a matrix or data frame. `B <- counter(A)`
#' is \eqn{B_t = t}, with \eqn{B_0 = 0}.
#'
#' @inheritParams running_summaries
#' @return A [process].
#' 
#' @examples
#' 
#' n_seen <- counter()
#' update(n_seen, new_x = c(1, 2, 3))
#' value(n_seen)
#' 
#' @name counter
NULL

counter_leaf <- S7::new_class("counter",
  parent = process,
  constructor = function(stream = NULL) {
    state <- new.env(parent = emptyenv())
    state$t <- 0L
    state$values <- integer(0)
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Data point counter",
      state = state
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, counter_leaf) <- function(object, new_x = NULL, ...) {
  process <- object
  new_x <- new_data(process, new_x)

  new_len <- n_records(new_x)

  # Update statistics
  process@state$values <- c(
    process@state$values,
    process@state$t + seq_len(new_len)
  )
  process@state$t <- process@state$t + new_len
  
  invisible(process)
}

S7::method(reset, counter_leaf) <- function(object, ...) {
  # Reset count to zero
  object@state$t <- 0L
  object@state$values <- integer(0)
  
  # Reset stream if attached
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  
  invisible(object)
}

S7::method(print, counter_leaf) <- function(x, ...) {
  cat("Counter\n")
  cat("Number of observations:", x@state$t, "\n")
  if (!is.null(x@stream)) {
    cat("Stream attached: Yes\n")
  } else {
    cat("Stream attached: No\n")
  }
  invisible(x)
}

S7::method(value, counter_leaf) <- function(process, n = 1L, ...) {
  # The count so far, which is zero before any data
  if (n == 1L) {
    return(process@state$t)
  }
  tail(process@state$values, n = n)
}

S7::method(n_obs, counter_leaf) <- function(process, ...) {
  process@state$t
}

# Running mean, variance and remaining mean ------------------------------------

#' Running sum, mean, variance, maximum and minimum
#'
#' @description
#' Processes that track the sum, the mean, the variance, the largest and the
#' smallest of the values seen so far.
#'
#' - `running_sum()`: the sum of the values so far. `S <- running_sum(A)` is
#'   \deqn{S_t = \sum_{i \le t} A_i}{S_t = A_1 + ... + A_t}
#' - `running_mean()`: their mean. `B <- running_mean(A)` is
#'   \deqn{B_t = \frac{1}{t} \sum_{i \le t} A_i}{B_t = (A_1 + ... + A_t) / t}
#' - `running_variance()`: their variance. With \eqn{B} the running mean,
#'   `V <- running_variance(A)` is
#'   \deqn{V_t = \frac{1}{t} \sum_{i \le t} (A_i - B_t)^2}{V_t = ((A_1 - B_t)^2 + ... + (A_t - B_t)^2) / t}
#' - `running_max()` and `running_min()`: the largest and the smallest.
#'   `B <- running_max(A)` is
#'   \deqn{B_t = \max_{i \le t} A_i}{B_t = max(A_1, ..., A_t)}
#'
#' Each summarises either the data it is fed, directly or from a [stream], or
#' another [process], such as [observations()] or scores made from them with
#' [combine()].
#'
#' @details
#' Both are computed with Welford's online algorithm, which stays accurate
#' where the textbook "mean of squares minus square of the mean" loses
#' precision.
#'
#' The variance is the *population* variance, which divides by the number of
#' observations `n`. This differs from [stats::var()], which divides by
#' `n - 1`; multiply by `n / (n - 1)` to convert. It is zero after a single
#' observation.
#'
#' Before any data the mean and the variance are `NaN`, as
#' `mean(numeric(0))` is, and the sum is 0: \eqn{S_0 = 0}, while \eqn{B_0}
#' and \eqn{V_0} are undefined. The maximum and the minimum are then `-Inf`
#' and `Inf`, as `max(numeric(0))` and `min(numeric(0))` are.
#'
#' Observations must be numeric and are taken one element at a time. Missing
#' values are an error.
#'
#' Fed with data, the mean and variance keep only their running totals, not
#' the observations. A summary of another process is worked out from that
#' process's values whenever it is asked for.
#'
#' @param x What to summarise: a [process], or a [stream] to fetch data from.
#'   `NULL` (the default) to feed data directly with
#'   `update(process, new_x = data)`.
#' @param stream Optional [stream] to fetch data from, as an alternative to
#'   giving it as `x`.
#'
#' @examples
#' average <- running_mean()
#' spread <- running_variance()
#'
#' readings <- c(20.1, 19.8, 20.4, 21.0)
#' update(average, new_x = readings)
#' update(spread, new_x = readings)
#'
#' value(average)       # the mean so far
#' value(average, Inf)  # the mean after each reading
#' value(spread)
#'
#' # More readings arrive
#' update(average, new_x = c(20.7, 19.9))
#' value(average)
#'
#' # Watch a growing vector through a stream
#' x <- c(1.5, 2.5, 1.7)
#' average <- running_mean(stream(vector_source(x)))
#' update(average)
#' x <- c(x, 1.0, 1.2)
#' update(average)
#' value(average, Inf)
#'
#' # Summarise another process: the mean of scores made from the observations
#' ballots <- observations()
#' for_a <- combine(\(ballot) as.numeric(ballot == "a"), ballots)
#' share <- running_mean(for_a)
#' update(share, new_x = c("a", "b", "a", "a"))
#' value(share, Inf)
#'
#' @name running_summaries
#' @aliases running_sum running_mean running_variance
NULL

# State shared by the running summaries: the count, sum and mean so far, the
# sum of squared deviations from the mean, and the path of the process's own
# value.
running_state <- function() {
  state <- new.env(parent = emptyenv())
  reset_running_state(state)
  state
}

reset_running_state <- function(state) {
  state$t <- 0L
  state$sum <- 0
  state$mean <- NaN
  state$sum_squares <- 0
  state$values <- numeric(0)
  invisible(state)
}

# Take in new observations and return the mean and variance after each one.
# Welford's update, done for the whole batch at once: the sum of squared
# deviations grows by (x - previous mean) * (x - new mean) at each observation.
check_observations <- function(new_x) {
  if (is_tabular(new_x) || !is.numeric(new_x)) {
    stop(
      "A running summary needs numeric observations, one per element. ",
      "Use a stream's `transform_records` to turn records into numbers.",
      call. = FALSE
    )
  }
  if (anyNA(new_x)) {
    stop("A running summary cannot take missing values.", call. = FALSE)
  }
  invisible(new_x)
}

advance_running <- function(process, new_x) {
  check_observations(new_x)
  state <- process@state
  k <- length(new_x)
  if (k == 0L) {
    return(list(
      counts = integer(0), sums = numeric(0),
      means = numeric(0), variances = numeric(0)
    ))
  }

  counts <- state$t + seq_len(k)
  sums <- state$sum + cumsum(new_x)
  means <- sums / counts
  previous_means <- c(state$mean, means[-k])
  growth <- (new_x - previous_means) * (new_x - means)
  if (state$t == 0L) {
    growth[1L] <- 0 # A single observation has no spread
  }
  sum_squares <- state$sum_squares + cumsum(growth)

  state$t <- counts[k]
  state$sum <- sums[k]
  state$mean <- means[k]
  state$sum_squares <- sum_squares[k]

  list(
    counts = counts, sums = sums,
    means = means, variances = sum_squares / counts
  )
}

# The current value for n = 1 (NaN before any data), otherwise the values
# after each of the last n observations.
running_value <- function(process, n = 1L) {
  values <- process@state$values
  if (n == 1L) {
    return(if (length(values) == 0L) NaN else values[length(values)])
  }
  tail(values, n = n)
}

reset_running <- function(object) {
  reset_running_state(object@state)
  if (!is.null(object@stream)) {
    reset(object@stream)
  }
  invisible(object)
}

print_running <- function(x, label) {
  cat(label, "\n", sep = "")
  cat("Current value:", format(running_value(x), digits = 4), "\n")
  cat("Number of observations:", x@state$t, "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  invisible(x)
}

running_mean_leaf <- S7::new_class("running_mean",
  parent = process,
  constructor = function(stream = NULL) {
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Running mean",
      state = running_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, running_mean_leaf) <- function(object, new_x = NULL, ...) {
  after <- advance_running(object, new_data(object, new_x))
  object@state$values <- c(object@state$values, after$means)
  invisible(object)
}

S7::method(reset, running_mean_leaf) <- function(object, ...) reset_running(object)

S7::method(value, running_mean_leaf) <- function(process, n = 1L, ...) {
  running_value(process, n)
}

S7::method(n_obs, running_mean_leaf) <- function(process, ...) process@state$t

S7::method(print, running_mean_leaf) <- function(x, ...) {
  print_running(x, "Running mean")
}

running_variance_leaf <- S7::new_class("running_variance",
  parent = process,
  constructor = function(stream = NULL) {
    S7::new_object(
      S7::S7_object(),
      stream = stream,
      description = "Running variance",
      state = running_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, running_variance_leaf) <- function(object, new_x = NULL, ...) {
  after <- advance_running(object, new_data(object, new_x))
  object@state$values <- c(object@state$values, after$variances)
  invisible(object)
}

S7::method(reset, running_variance_leaf) <- function(object, ...) {
  reset_running(object)
}

S7::method(value, running_variance_leaf) <- function(process, n = 1L, ...) {
  running_value(process, n)
}

S7::method(n_obs, running_variance_leaf) <- function(process, ...) process@state$t

S7::method(print, running_variance_leaf) <- function(x, ...) {
  print_running(x, "Running variance")
}


#' Mean of the unsampled part of a finite population
#'
#' @description
#' A process for sampling without replacement from a population of known size.
#' Given the mean of the whole population, it tracks the mean of the part that
#' has not been sampled yet: what is left of the population total, divided by
#' how many members are left. `B <- remaining_mean(A, pop_size = N, pop_mean = mu)`
#' is
#' \deqn{B_t = \frac{N \mu - \sum_{i \le t} A_i}{N - t}}{B_t = (N * mu - (A_1 + ... + A_t)) / (N - t)}
#'
#' @details
#' The usual use is with a *hypothesised* population mean. If the null
#' hypothesis says the population of `pop_size` values has mean `pop_mean`,
#' then after each draw this process gives the mean the null implies for the
#' values still to be drawn, which is the null mean for the next observation.
#'
#' Before any data its value is `pop_mean`, \eqn{B_0 = \mu}. Once the whole
#' population has been sampled nothing is left, and the value is `NaN`. Feeding it more
#' observations than the population holds is an error.
#'
#' If the observations are not really draws from a population with that mean,
#' the value can fall outside the range of the data, or below zero.
#'
#' @param pop_size The number of values in the population. `Inf` for
#'   sampling with replacement, where what is left always has mean
#'   `pop_mean`.
#' @param pop_mean The mean of the whole population, known or hypothesised.
#' @inheritParams running_summaries
#' @return A [process].
#'
#' @examples
#' # An urn of 10 balls, half of them red under the null. Draw without
#' # replacement, scoring a red ball as 1.
#' still_red <- remaining_mean(pop_size = 10, pop_mean = 0.5)
#' value(still_red)  # before any draw
#'
#' update(still_red, new_x = c(1, 1, 0, 1))
#' value(still_red, Inf)  # share of red among the balls left, under the null
#'
#' @name remaining_mean
NULL

check_population <- function(pop_size, pop_mean) {
  if (!is.numeric(pop_size) || length(pop_size) != 1L || is.na(pop_size) ||
        pop_size < 1 || (is.finite(pop_size) && pop_size != trunc(pop_size))) {
    stop("`pop_size` must be a positive whole number, or Inf.", call. = FALSE)
  }
  if (!is.numeric(pop_mean) || length(pop_mean) != 1L || is.na(pop_mean)) {
    stop("`pop_mean` must be a single number.", call. = FALSE)
  }
  invisible(pop_size)
}

remaining_mean_leaf <- S7::new_class("remaining_mean",
  parent = process,
  properties = list(
    pop_size = S7::class_numeric,
    pop_mean = S7::class_numeric
  ),
  constructor = function(pop_size, pop_mean, stream = NULL) {
    check_population(pop_size, pop_mean)
    S7::new_object(
      S7::S7_object(),
      pop_size = pop_size,
      pop_mean = pop_mean,
      stream = stream,
      description = "Mean of the unsampled part of a finite population",
      state = running_state()
    )
  }
)

#' @rdname update.process
#' @usage NULL
S7::method(update, remaining_mean_leaf) <- function(object, new_x = NULL, ...) {
  new_x <- new_data(object, new_x)
  check_observations(new_x)
  state <- object@state
  if (state$t + length(new_x) > object@pop_size) {
    stop(
      sprintf(
        paste(
          "Cannot add %d observations: %d of the population of %d have",
          "already been sampled."
        ),
        length(new_x), state$t, object@pop_size
      ),
      call. = FALSE
    )
  }

  after <- advance_running(object, new_x)
  total <- object@pop_size * object@pop_mean
  left <- object@pop_size - after$counts
  remaining <- (total - after$sums) / left
  # Nothing is left once the whole population is sampled. Set that explicitly:
  # the numerator is zero only up to rounding, so the division can give +-Inf.
  remaining[left == 0L] <- NaN
  # Sampling with replacement: what is left always has the same mean
  if (is.infinite(object@pop_size)) {
    remaining[] <- object@pop_mean
  }
  state$values <- c(state$values, remaining)
  invisible(object)
}

S7::method(reset, remaining_mean_leaf) <- function(object, ...) {
  reset_running(object)
}

S7::method(value, remaining_mean_leaf) <- function(process, n = 1L, ...) {
  values <- process@state$values
  if (n == 1L && length(values) == 0L) {
    return(process@pop_mean)
  }
  running_value(process, n)
}

S7::method(n_obs, remaining_mean_leaf) <- function(process, ...) process@state$t

S7::method(print, remaining_mean_leaf) <- function(x, ...) {
  cat("Mean of the unsampled part of a finite population\n")
  cat("Population: size", x@pop_size, ", mean", x@pop_mean, "\n")
  cat("Current value:", format(value(x), digits = 4), "\n")
  cat("Number of observations:", x@state$t, "\n")
  cat("Stream attached:", if (is.null(x@stream)) "No" else "Yes", "\n")
  invisible(x)
}

# Summaries of another process, and the exported functions ---------------------


# What a summary is asked to summarise: another process, or data it receives
# itself, fed directly or fetched from a stream.
summary_input <- function(x, stream) {
  if (is_process(x)) {
    if (!is.null(stream)) {
      stop("A summary of a process cannot also have a stream.", call. = FALSE)
    }
    return(list(process = x, stream = NULL))
  }
  if (is_stream(x)) {
    if (!is.null(stream)) {
      stop("Give the stream once, as `x` or as `stream`.", call. = FALSE)
    }
    return(list(process = NULL, stream = x))
  }
  if (!is.null(x)) {
    stop("`x` must be a process or a stream.", call. = FALSE)
  }
  list(process = NULL, stream = stream)
}

# Running sums of `values`, continuing from the `total` so far (NULL at the
# beginning).
continue_sum <- function(total, values) {
  if (is.null(total)) cumsum(values) else cumsum(c(total, values))[-1L]
}

# Mean and population variance after each value (Welford's update), continuing
# from what was carried after the values before them: their number, sum and
# mean, and the sum of squared deviations from the mean. NULL at the
# beginning.
running_moments <- function(values, carry = NULL) {
  k <- length(values)
  if (k == 0L) {
    return(list(means = numeric(0), variances = numeric(0), carry = carry))
  }
  counts <- if (is.null(carry)) seq_len(k) else carry$t + seq_len(k)
  sums <- continue_sum(carry$sum, values)
  means <- sums / counts
  before <- if (is.null(carry)) values[1L] else carry$mean
  growth <- (values - c(before, means[-k])) * (values - means)
  sum_squares <- continue_sum(carry$sum_squares, growth)
  list(
    means = means,
    variances = sum_squares / counts,
    carry = list(
      t = counts[k], sum = sums[k], mean = means[k],
      sum_squares = sum_squares[k]
    )
  )
}

# A summary of the process `x`. `summarise(carry, values, from)` gives the
# summary after each of the new `values` of `x`, which are those from
# observation `from` on, as list(values =, carry =). `carry` is what it
# returned as `carry` for the values before them, NULL at the beginning.
summarise_process <- function(x, summarise, start, description, draw,
                              predictable = "inputs") {
  summary <- derive(
    list(x),
    extend = function(carry, new, from, to) summarise(carry, new[[1L]], from),
    start = function(initials) start,
    description = description,
    predictable = predictable
  )
  # For as_mermaid(): the function that made it, and what it keeps
  drawn_as(summary, draw[1L], draw[2L], "accumulate")
}

#' @rdname running_summaries
#' @export
running_sum <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  of <- input$process
  if (is.null(of)) {
    of <- observations(input$stream)
  }
  summarise_process(
    of,
    # Carried: the sum so far
    function(carry, values, from) {
      check_numeric_path(values, "running_sum()")
      sums <- continue_sum(carry$total, values)
      if (length(sums) == 0L) {
        return(list(values = sums, carry = carry))
      }
      list(values = sums, carry = list(total = sums[length(sums)]))
    },
    start = 0, description = "Running sum",
    draw = c("running_sum()", "sum so far")
  )
}

# The largest (or smallest) value after each one, continuing from the extreme
# carried so far.
running_extreme <- function(x, stream, cumulative, start, what, description) {
  input <- summary_input(x, stream)
  of <- input$process
  if (is.null(of)) {
    of <- observations(input$stream)
  }
  summarise_process(
    of,
    # Carried: the extreme so far
    function(carry, values, from) {
      check_numeric_path(values, what)
      if (length(values) == 0L) {
        return(list(values = values, carry = carry))
      }
      extremes <- if (is.null(carry$extreme)) {
        cumulative(values)
      } else {
        cumulative(c(carry$extreme, values))[-1L]
      }
      list(
        values = extremes,
        carry = list(extreme = extremes[length(extremes)])
      )
    },
    start = start, description = description,
    draw = c(what, paste(sub("running ", "", tolower(description)), "so far"))
  )
}

#' @rdname running_summaries
#' @export
running_max <- function(x = NULL, stream = NULL) {
  running_extreme(x, stream, cummax, -Inf, "running_max()", "Running maximum")
}

#' @rdname running_summaries
#' @export
running_min <- function(x = NULL, stream = NULL) {
  running_extreme(x, stream, cummin, Inf, "running_min()", "Running minimum")
}

#' @rdname running_summaries
#' @export
running_mean <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(running_mean_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(carry, values, from) {
      check_numeric_path(values, "running_mean()")
      after <- running_moments(values, carry)
      list(values = after$means, carry = after$carry)
    },
    start = NaN, description = "Running mean",
    draw = c("running_mean()", "mean so far")
  )
}

#' @rdname running_summaries
#' @export
running_variance <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(running_variance_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(carry, values, from) {
      check_numeric_path(values, "running_variance()")
      after <- running_moments(values, carry)
      list(values = after$variances, carry = after$carry)
    },
    start = NaN, description = "Running variance",
    draw = c("running_variance()", "variance so far")
  )
}

#' @rdname remaining_mean
#' @export
remaining_mean <- function(x = NULL, pop_size, pop_mean, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(remaining_mean_leaf(
      pop_size = pop_size, pop_mean = pop_mean, stream = input$stream
    ))
  }
  check_population(pop_size, pop_mean)
  summarise_process(
    input$process,
    # Carried: the sum so far
    function(carry, values, from) {
      check_numeric_path(values, "remaining_mean()")
      t <- seq.int(from, length.out = length(values))
      if (from - 1L + length(values) > pop_size) {
        stop(
          sprintf(
            "There are %d observations, but the population holds only %d.",
            from - 1L + length(values), pop_size
          ),
          call. = FALSE
        )
      }
      sums <- continue_sum(carry$total, values)
      remaining <- (pop_size * pop_mean - sums) / (pop_size - t)
      # Nothing is left once the whole population is sampled
      remaining[t == pop_size] <- NaN
      # Sampling with replacement: what is left always has the same mean
      if (is.infinite(pop_size)) {
        remaining[] <- pop_mean
      }
      if (length(sums) == 0L) {
        return(list(values = remaining, carry = carry))
      }
      list(values = remaining, carry = list(total = sums[length(sums)]))
    },
    start = pop_mean,
    description = "Mean of the unsampled part of a finite population",
    draw = c("remaining_mean()", "mean of what is left")
  )
}

#' @rdname counter
#' @export
counter <- function(x = NULL, stream = NULL) {
  input <- summary_input(x, stream)
  if (is.null(input$process)) {
    return(counter_leaf(stream = input$stream))
  }
  summarise_process(
    input$process,
    function(carry, values, from) {
      list(values = seq.int(from, length.out = n_records(values)))
    },
    start = 0L, description = "Data point counter",
    draw = c("counter()", "how many so far"),
    # The count does not depend on what was observed
    predictable = "always"
  )
}

# The count does not depend on what was observed
S7::method(predictable, counter_leaf) <- function(process, ...) TRUE

# The values before any data. Without these the default would give the
# current value, which is not where the process started once it has data.
S7::method(initial, counter_leaf) <- function(process, log = FALSE, ...) {
  if (log) -Inf else 0L
}

for (summary_leaf in list(running_mean_leaf, running_variance_leaf)) {
  S7::method(initial, summary_leaf) <- function(process, log = FALSE, ...) NaN
}
rm(summary_leaf)

S7::method(initial, remaining_mean_leaf) <- function(process, log = FALSE,
                                                     ...) {
  if (log) log(process@pop_mean) else process@pop_mean
}
