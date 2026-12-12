#' @include base_classes.R stopping_rule.R
NULL

#' Combine processes: minimum and weighted mean
#'
#' @description
#' Processes whose value is the minimum, or a fixed weighted mean, of the
#' values of several other processes after each observation.
#'
#' Their main use is combining e-processes for several null hypotheses:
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
#' @details
#' For an intersection-union test, take the minimum of the *stopped*
#' e-processes, each frozen when it first reaches `1 / alpha`:
#'
#' ```
#' reached <- above(1 / alpha)
#' min_process(
#'   stopped(ep1, stopping_time = reached),
#'   stopped(ep2, stopping_time = reached)
#' )
#' ```
#'
#' The plain minimum reaches `1 / alpha` only if every component is above it
#' at the same moment. The minimum of the stopped processes reaches it once
#' every component has been above it at some point, which happens at least as
#' often, and it is still an e-process because a stopped e-process is one.
#'
#' The weights of `mean_process()` must be fixed in advance. Choosing them
#' from the data seen so far is not valid: weights that follow whichever
#' component is currently largest would give the running maximum, which is not
#' an e-process. To adapt the weights as you go, mix the *factors* instead,
#' with [mix_factors()].
#'
#' The components share one clock. `update()` on the combined process passes
#' the same data to every process underneath, each of which receives it once,
#' even if it appears in several components. Each component must have seen the
#' same number of observations whenever a value is asked for, so do not update
#' some components on their own.
#'
#' `value()` accepts `log = TRUE`.
#'
#' @param ... Two or more [process] objects
#' @param weights For `mean_process()`, one non-negative weight per component,
#'   summing to 1. Equal weights by default.
#'
#' @return A process.
#'
#' @examples
#' # Two e-processes for two nulls about the same coin flips.
#' # H0a: p = 0.5 and H0b: p = 0.55, each against p = 0.7.
#' against <- function(p0) {
#'   function(x) ifelse(x == 1, 0.7 / p0, 0.3 / (1 - p0))
#' }
#' ep_a <- product_process(against(0.5))
#' ep_b <- product_process(against(0.55))
#'
#' # Intersection-union test: reject "p is 0.5 or 0.55" at level 0.05
#' reached <- above(1 / 0.05)
#' both <- min_process(
#'   stopped(ep_a, stopping_time = reached),
#'   stopped(ep_b, stopping_time = reached)
#' )
#' iut <- sequential_test(both, reject = reached)
#'
#' set.seed(1)
#' update(iut, new_x = rbinom(300, 1, 0.7))
#' stopping_time(reached, ep_a)
#' stopping_time(reached, ep_b)
#' stopping_time(iut)  # once both have been reached
#'
#' # Averaging two bets against the single null p = 0.5
#' bold <- product_process(function(x) ifelse(x == 1, 1.8, 0.2))
#' timid <- product_process(function(x) ifelse(x == 1, 1.2, 0.8))
#' hedged <- mean_process(bold, timid, weights = c(0.25, 0.75))
#' update(hedged, new_x = rbinom(50, 1, 0.7))
#' value(hedged)
#'
#' @name combine_processes
NULL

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
  lengths <- vapply(processes, n_obs, numeric(1))
  if (length(unique(lengths)) > 1L) {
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
# `keep` leaves out components whose paths are not needed.
component_paths <- function(processes, log = FALSE,
                            keep = rep(TRUE, length(processes))) {
  shared_clock(processes)
  paths <- lapply(processes[keep], path, log = log)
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

#' @rdname combine_processes
#' @export
min_process <- S7::new_class("min_process",
  parent = process,
  properties = list(processes = S7::class_list),
  constructor = function(...) {
    processes <- list(...)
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

#' @rdname combine_processes
#' @export
mean_process <- S7::new_class("mean_process",
  parent = process,
  properties = list(
    processes = S7::class_list,
    weights = S7::class_numeric
  ),
  constructor = function(..., weights = NULL) {
    processes <- list(...)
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

  S7::method(print, combined) <- function(x, ...) print_combined(x)
}
rm(combined)

S7::method(path, min_process) <- function(process, log = FALSE, ...) {
  paths <- component_paths(process@processes, log = log)
  if (nrow(paths) == 0L) numeric(0) else row_extreme(paths, pmin)
}

S7::method(initial, min_process) <- function(process, log = FALSE, ...) {
  min(component_initials(process@processes, log = log))
}

S7::method(path, mean_process) <- function(process, log = FALSE, ...) {
  processes <- process@processes
  # Components with no weight are fed, but their values are never needed
  keep <- process@weights > 0
  if (log) {
    # From the components' logs, so that large values do not overflow
    paths <- component_paths(processes, log = TRUE, keep = keep)
    if (nrow(paths) == 0L) {
      return(numeric(0))
    }
    return(log_weighted_sum(paths, process@weights[keep]))
  }
  weighted_sum(component_paths(processes, keep = keep), process@weights[keep])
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

#' Mix factors with weights
#'
#' @description
#' A factor whose value is a weighted mean of the values of several factors,
#' for use in a [product_process()].
#'
#' @details
#' A mixture of e-variables is an e-variable, and that stays true when the
#' weights are chosen from the data seen so far, as long as they are fixed
#' before the observation being scored. So, unlike the weights of
#' [mean_process()], these can adapt: return `mix_factors()` from a
#' `conditional` function, with weights computed from the process so far. This
#' is a bettor splitting their wealth between several strategies before each
#' round, and rebalancing as they go.
#'
#' The factors must all be for the same null hypothesis given the same past,
#' and each must be a plain function of a batch of records (not a [batch()]).
#'
#' @param ... Two or more factors: functions mapping a batch of records to
#'   their factors, one per record
#' @param weights One non-negative weight per factor, summing to 1. Equal
#'   weights by default.
#'
#' @return A function mapping a batch of records to their mixed factors.
#'
#' @examples
#' # Two ways of betting against a fair coin
#' bold <- function(x) ifelse(x == 1, 1.8, 0.2)
#' timid <- function(x) ifelse(x == 1, 1.2, 0.8)
#'
#' # Fixed weights
#' ep <- product_process(mix_factors(bold, timid, weights = c(0.25, 0.75)))
#'
#' # Weights that follow the flips so far: the more heads, the bolder
#' following <- function(ep) {
#'   past <- outcomes(ep)
#'   share <- (sum(past) + 1) / (length(past) + 2)
#'   mix_factors(bold, timid, weights = c(share, 1 - share))
#' }
#' ep <- product_process(conditional = following)
#' set.seed(1)
#' update(ep, new_x = rbinom(50, 1, 0.7))
#' value(ep)
#'
#' @export
mix_factors <- function(..., weights = NULL) {
  factors <- list(...)
  if (length(factors) < 2L) {
    stop("Provide at least two factors.")
  }
  plain <- vapply(
    factors,
    function(f) is.function(f) && !S7::S7_inherits(f, batch),
    logical(1)
  )
  if (!all(plain)) {
    stop("Each factor must be a function of a batch of records.")
  }
  weights <- check_weights(weights, length(factors))
  keep <- weights > 0

  function(x) {
    values <- lapply(factors[keep], function(f) {
      out <- f(x)
      check_increments(out, n_records(x))
      out
    })
    as.numeric(do.call(cbind, values) %*% weights[keep])
  }
}
