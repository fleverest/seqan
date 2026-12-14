#' @include base_classes.R algebra.R product_process.R batched.R weight_rule.R
NULL

#' Rebalance between product processes
#'
#' @description
#' Blends several product processes by dividing the wealth between them before
#' each observation, with weights that may follow how the processes have done
#' so far.
#'
#' With components \eqn{A^{(1)}, \dots, A^{(J)}}, each a running product
#' starting at 1, and weights \eqn{w^{(j)}_{t-1}} that are non-negative, sum
#' to 1 and depend only on the first \eqn{t - 1} observations,
#' `B <- rebalanced(A1, A2, weights = w)` is
#' \deqn{B_0 = 1, \quad B_t = \prod_{i \le t} \sum_{j} w^{(j)}_{i-1} \frac{A^{(j)}_i}{A^{(j)}_{i-1}}}{B_0 = 1, B_t = the product over i <= t of the sum over j of w_j,(i-1) * A_j,i / A_j,(i-1)}
#'
#' In betting terms: before each observation, the wealth is divided between
#' the bets in the proportions \eqn{w_{t-1}}, and afterwards it is pooled
#' again. The ratio \eqn{A^{(j)}_i / A^{(j)}_{i-1}} is what component
#' \eqn{j} multiplied by at observation \eqn{i}: its factor.
#'
#' @details
#' `weights` can be given in four ways.
#'
#' - A function of the components' values as they stood before each
#'   observation. It is given a matrix with a row for each observation and a
#'   column for each component, holding \eqn{A^{(j)}_{t-1}} divided by the
#'   largest in its row, so that the largest entry of every row is 1. It
#'   returns non-negative weights in a matrix of the same shape. Because seqan
#'   supplies the values from before each observation, such weights cannot
#'   depend on the observation they are used for. Only the proportions between
#'   the components' values are passed on, which loses nothing for the rules
#'   below and keeps very large values from overflowing.
#' - One number for each component, for the same split every time: a
#'   *constant rebalanced portfolio*.
#' - A list of processes, one for each component, whose values are the
#'   weights. Each must be [predictable()], and `rebalanced()` refuses any
#'   that is not: [`lag()`][lag.process] what the weights are computed from.
#' - A [weight_rule()], for weights that depend on the whole history and not
#'   only on the components' current values. [f_weighted()] is one: the
#'   F-weighted (universal) portfolio.
#'
#' Weights are divided by their total at each observation, so they need not
#' sum to 1, but at least one must be positive.
#'
#' @section Exponential weights:
#' The usual functions of the components' values are powers,
#' \deqn{w^{(j)}_{t-1} \propto \bigl(A^{(j)}_{t-1}\bigr)^{\eta} = \exp\bigl(\eta \log A^{(j)}_{t-1}\bigr)}{w_j,(t-1) proportional to A_j,(t-1)^eta = exp(eta * log A_j,(t-1))}
#' written `weights = \(m) m^eta`. With the log of a component's value
#' read as minus its loss so far, these are the *exponential weights* of
#' prediction with expert advice, with learning rate \eqn{\eta} (Vovk 1990;
#' Littlestone and Warmuth 1994).
#'
#' - \eqn{\eta = 1}, `\(m) m`, never moves the wealth, and the result is
#'   [mean_process()] with equal weights: the Bayesian mixture, which is
#'   Vovk's aggregating algorithm for log loss. It is never less than
#'   \eqn{1/J} of the best component.
#' - \eqn{\eta > 1} moves wealth towards the components that have done well
#'   faster than they earned it. `\(m) m^2` is one such rule.
#' - As \eqn{\eta \to \infty} everything goes on the current leader,
#'   `\(m) m == 1` (components that are level share it, though after
#'   different histories two values are rarely level to the last digit).
#'
#' The guarantee against the best component holds for \eqn{\eta \le 1}.
#' Larger learning rates have none, though they can do well in practice. Ek,
#' Stark, Stuckey and Vukcevic (2023) study \eqn{\eta = 1}, \eqn{\eta = 2}
#' and the leader under the names Linear, Quadratic and Largest.
#'
#' `rebalanced()` with fixed numbers is different from all of these, because
#' the wealth is brought back to the same split before every observation.
#'
#' @section What it is valid for:
#' seqan only does the arithmetic. If, under some hypothesis, every factor of
#' every component has expectation at most 1 given the past, so that each
#' component is a test supermartingale built from e-variables, then the same
#' holds for the blend. It is therefore a test supermartingale for the
#' *intersection* of the components' null hypotheses: reaching `1 / alpha` is
#' evidence that not all of them hold. seqan cannot check that the components
#' are of this kind.
#'
#' This asks more of the components than [mean_process()] does. A mean of
#' e-processes is an e-process. Rebalancing is not valid for e-processes in
#' general, only for test supermartingales, because it uses each component's
#' factor at every observation and an e-process need not have factors that
#' are expected to be at most 1.
#'
#' The components must be [product_process()]es, because it is their factors
#' that are blended. Before any data every component is 1, so a rule gives
#' its first weights from a row of ones.
#'
#' @param ... Two or more [product_process()]es, or a single list of them.
#' @param weights How to divide between them before each observation: a
#'   function, one number for each component, a list of predictable
#'   processes, or a weight rule. See Details.
#'
#' @return A [product_process()].
#'
#' @seealso [f_weighted()], [weight_rule()], [mean_process()]
#'
#' @references
#' V. Vovk (1990). Aggregating strategies. In *Proceedings of the Third Annual
#' Workshop on Computational Learning Theory*, 371-383. Morgan Kaufmann.
#'
#' N. Littlestone and M. K. Warmuth (1994). The weighted majority algorithm.
#' *Information and Computation*, 108(2).
#'
#' A. Ek, P. B. Stark, P. J. Stuckey and D. Vukcevic (2023). Adaptively
#' weighted audits of instant-runoff voting elections: AWAIRE. In *Electronic
#' Voting, E-Vote-ID 2023*, LNCS 14230, 35-51.
#' \doi{10.1007/978-3-031-43756-4_3}
#'
#' @examples
#' # Two bets against a fair coin: on heads, and on tails
#' flips <- observations()
#' on_heads <- product_process(combine(\(x) ifelse(x == 1, 1.4, 0.6), flips))
#' on_tails <- product_process(combine(\(x) ifelse(x == 1, 0.6, 1.4), flips))
#'
#' # Move wealth towards whichever has done better, sharply
#' blend <- rebalanced(on_heads, on_tails, weights = \(m) m^2)
#'
#' set.seed(1)
#' update(flips, new_x = rbinom(60, 1, 0.7))
#' value(on_heads)
#' value(on_tails)
#' value(blend)
#'
#' # Weights in proportion to past values: the equally weighted mean
#' value(rebalanced(on_heads, on_tails, weights = \(m) m))
#' value(mean_process(on_heads, on_tails))
#'
#' # The same split before every flip, which is not the same thing
#' value(rebalanced(on_heads, on_tails, weights = c(0.5, 0.5)))
#'
#' # Weights as processes of your own, which must be predictable
#' before <- list(lag(on_heads), lag(on_tails))
#' value(rebalanced(on_heads, on_tails, weights = before))
#'
#' @export
rebalanced <- function(..., weights) {
  processes <- component_list(...)
  check_components(processes)
  for (component in processes) {
    if (!S7::S7_inherits(component, product_process)) {
      stop(
        "Every process must be a product_process(): it is their factors ",
        "that are blended.",
        call. = FALSE
      )
    }
  }
  n_parts <- length(processes)
  factors <- lapply(processes, function(component) component@factor)

  if (S7::S7_inherits(weights, weight_rule)) {
    blend <- blend_by_weight_rule(factors, weights, n_parts)
  } else if (is.list(weights) && !S7::S7_inherits(weights)) {
    blend <- blend_by_processes(factors, weights, n_parts)
  } else if (is.function(weights)) {
    blend <- blend_by_rule(processes, factors, weights, n_parts)
  } else if (is.numeric(weights)) {
    if (length(weights) != n_parts) {
      stop("`weights` must have one number for each process.", call. = FALSE)
    }
    fixed <- weights
    blend <- blend_by_rule(
      processes, factors,
      function(m) matrix(fixed, nrow(m), n_parts, byrow = TRUE),
      n_parts
    )
  } else {
    stop(
      "`weights` must be a function, one number for each process, a list ",
      "of processes, or a weight rule.",
      call. = FALSE
    )
  }

  out <- product_process(blend)
  out@description <- describe_components("Rebalanced product", processes)
  # For as_mermaid(): always one box, fed by the components
  out@state$unit <- list(
    label = "rebalanced()", sub = "wealth split at each observation",
    inputs = processes, always = TRUE
  )
  out
}

# The factors of the components for some observations, one column each.
factor_matrix <- function(columns, n) {
  for (column in columns) {
    check_factor_values(column)
  }
  matrix(as.numeric(unlist(columns)), nrow = n)
}

# Weights for some observations as proportions: one row for each observation.
weight_matrix <- function(weights, n, n_parts) {
  if (!is.numeric(weights) && !is.logical(weights)) {
    stop("Weights must be numbers.", call. = FALSE)
  }
  if (length(weights) != n * n_parts) {
    stop(
      sprintf(
        "Weights must have one value for each process (%d) at each observation (%d).",
        n_parts, n
      ),
      call. = FALSE
    )
  }
  weights <- matrix(as.numeric(weights), nrow = n, ncol = n_parts)
  if (anyNA(weights) || any(weights < 0) || any(is.infinite(weights))) {
    stop("Weights must be finite and non-negative.", call. = FALSE)
  }
  totals <- rowSums(weights)
  if (any(totals <= 0)) {
    stop("At least one weight must be positive at each observation.",
         call. = FALSE)
  }
  weights / totals
}

# The weighted sum of factors at each observation. A component with no weight
# takes no part, whatever its factor.
blend_factors <- function(weights, factors) {
  parts <- weights * factors
  parts[weights == 0] <- 0
  rowSums(parts)
}

# Log values before each observation, as proportions of the largest in each
# row. All zero, or some infinite, cannot be scaled: every component then
# counts the same, or only the infinite ones count.
proportions <- function(log_values) {
  top <- apply(log_values, 1L, max)
  scaled <- exp(log_values - top)
  none <- top == -Inf
  scaled[none, ] <- 1
  unbounded <- top == Inf
  scaled[unbounded, ] <- as.numeric(log_values[unbounded, , drop = FALSE] == Inf)
  scaled
}

blend_by_rule <- function(processes, factors, rule, n_parts) {
  # Carried: the log of each component after the last observation
  extend <- function(carry, new, from, to) {
    n <- to - from + 1L
    if (n < 1L) {
      return(list(values = numeric(0), carry = carry))
    }
    f <- factor_matrix(new[n_parts + seq_len(n_parts)], n)
    logs <- vapply(
      processes, function(component) {
        path_range(component, from, to, log = TRUE)
      },
      numeric(n)
    )
    dim(logs) <- c(n, n_parts)
    last <- if (is.null(carry)) rep(0, n_parts) else carry$last
    before <- rbind(last, logs, deparse.level = 0)[seq_len(n), , drop = FALSE]
    w <- weight_matrix(rule(proportions(before)), n, n_parts)
    list(values = blend_factors(w, f), carry = list(last = logs[n, ]))
  }
  derive(
    c(processes, factors),
    start = function(initials) 1,
    extend = extend,
    description = sprintf("Rebalanced blend of %d factors", n_parts)
  )
}

blend_by_weight_rule <- function(factors, rule, n_parts) {
  # A rule that cannot start with this many components says so now
  rule@start(n_parts)
  # Carried: the rule's state after the last observation
  extend <- function(carry, new, from, to) {
    n <- to - from + 1L
    if (n < 1L) {
      return(list(values = numeric(0), carry = carry))
    }
    f <- factor_matrix(new[seq_len(n_parts)], n)
    state <- if (is.null(carry)) rule@start(n_parts) else carry$state
    step <- run_weight_rule(rule, state, f)
    w <- weight_matrix(step$weights, n, n_parts)
    list(values = blend_factors(w, f), carry = list(state = step$state))
  }
  derive(
    factors,
    start = function(initials) 1,
    extend = extend,
    description = sprintf("Rebalanced blend of %d factors", n_parts)
  )
}

blend_by_processes <- function(factors, weights, n_parts) {
  if (length(weights) != n_parts) {
    stop("`weights` must have one process for each component.", call. = FALSE)
  }
  for (weight in weights) {
    check_process(weight, "weights")
    if (!predictable(weight)) {
      stop(
        "Every weight must be predictable, so that it cannot depend on the ",
        "observation it is used for. Use lag() on what it is computed from.",
        call. = FALSE
      )
    }
  }
  extend <- function(carry, new, from, to) {
    n <- to - from + 1L
    if (n < 1L) {
      return(list(values = numeric(0), carry = carry))
    }
    f <- factor_matrix(new[n_parts + seq_len(n_parts)], n)
    w <- weight_matrix(unlist(new[seq_len(n_parts)]), n, n_parts)
    list(values = blend_factors(w, f), carry = carry)
  }
  derive(
    c(weights, factors),
    start = function(initials) 1,
    extend = extend,
    description = sprintf("Rebalanced blend of %d factors", n_parts)
  )
}
