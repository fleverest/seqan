#' @include base_classes.R
NULL

#' Weight rules that remember
#'
#' @description
#' A weight rule tells [rebalanced()] how to divide wealth between its
#' components before each observation, when that depends on more than the
#' components' current values. The rule keeps a state of its own, and learns
#' from each observation only after its weights for that observation have been
#' taken.
#'
#' @details
#' With \eqn{J} components \eqn{A^{(1)}, \dots, A^{(J)}}, write
#' \eqn{R^{(j)}_t = A^{(j)}_t / A^{(j)}_{t-1}} for what component \eqn{j}
#' multiplied by at observation \eqn{t}. A rule is three functions.
#'
#' - `start(k)` gives the state before any data, for `k` components.
#' - `weights(state)` gives the \eqn{J} weights for the next observation,
#'   \eqn{w_{t-1}}. They must be non-negative with at least one positive, and
#'   are divided by their total.
#' - `update(state, factors)` gives the state after an observation at which
#'   the components multiplied by `factors`, the vector
#'   \eqn{(R^{(1)}_t, \dots, R^{(J)}_t)}.
#'
#' seqan calls `weights()` before it calls `update()` with the same
#' observation's factors, so a rule written this way cannot use an observation
#' to set its own weights. The functions are called once for each observation,
#' which is fast enough for thousands of observations, not millions.
#' [f_weighted()] is a ready-made rule that works on many observations at
#' once.
#'
#' @param start A function of the number of components, giving the starting
#'   state.
#' @param weights A function of the state, giving one weight for each
#'   component.
#' @param update A function of the state and of the components' factors at
#'   one observation, giving the new state.
#' @param label A short description, shown when the rule is printed.
#'
#' @return A weight rule, for the `weights` argument of [rebalanced()].
#'
#' @seealso [f_weighted()], [rebalanced()]
#'
#' @references
#' V. Vovk (1990). Aggregating strategies. In *Proceedings of the Third Annual
#' Workshop on Computational Learning Theory*, 371-383. Morgan Kaufmann.
#'
#' N. Littlestone and M. K. Warmuth (1994). The weighted majority algorithm.
#' *Information and Computation*, 108(2).
#'
#' @examples
#' # Exponential weights with learning rate eta: weights in proportion to
#' # each component's value so far, raised to the power eta. The state is
#' # the log of each component.
#' exponential_weights <- function(eta) {
#'   weight_rule(
#'     start = function(k) numeric(k),
#'     weights = function(state) exp(eta * (state - max(state))),
#'     update = function(state, factors) state + log(factors),
#'     label = paste("exponential weights, learning rate", eta)
#'   )
#' }
#'
#' flips <- observations()
#' on_heads <- product_process(combine(\(x) ifelse(x == 1, 1.4, 0.6), flips))
#' on_tails <- product_process(combine(\(x) ifelse(x == 1, 0.6, 1.4), flips))
#' blend <- rebalanced(on_heads, on_tails, weights = exponential_weights(2))
#'
#' set.seed(1)
#' update(flips, new_x = rbinom(60, 1, 0.7))
#' value(blend)
#'
#' # The same thing from the components' values alone
#' value(rebalanced(on_heads, on_tails, weights = \(m) m^2))
#'
#' @export
weight_rule <- S7::new_class("weight_rule",
  properties = list(
    start = S7::class_function,
    weights = S7::class_function,
    update = S7::class_function,
    label = S7::class_character,
    # Optionally, the same rule for many observations at once: a function of
    # the state and a matrix of factors, one row for each observation, giving
    # list(weights = <matrix of the same shape>, state = <new state>). Only
    # for rules written in the package, which are trusted to give each row
    # weights that use the rows before it and no others.
    chunk = S7::new_union(NULL, S7::class_function)
  ),
  constructor = function(start, weights, update, label = "custom rule") {
    for (arg in c("start", "weights", "update")) {
      if (!is.function(get(arg))) {
        stop(sprintf("`%s` must be a function.", arg), call. = FALSE)
      }
    }
    if (!is.character(label) || length(label) != 1L || is.na(label)) {
      stop("`label` must be a single string.", call. = FALSE)
    }
    S7::new_object(
      S7::S7_object(), start = start, weights = weights, update = update,
      label = label, chunk = NULL
    )
  }
)

S7::method(print, weight_rule) <- function(x, ...) {
  cat("Weight rule:", x@label, "\n")
  invisible(x)
}

# The weights a rule gives for some observations, and its state after them.
# `factors` has a row for each observation.
run_weight_rule <- function(rule, state, factors) {
  n <- nrow(factors)
  # A single observation is quicker through the rule's own functions
  if (!is.null(rule@chunk) && n > 1L) {
    return(rule@chunk(state, factors))
  }
  k <- ncol(factors)
  weights <- matrix(NA_real_, n, k)
  for (i in seq_len(n)) {
    w <- rule@weights(state)
    if (!(is.numeric(w) || is.logical(w)) || length(w) != k) {
      stop(
        sprintf(
          "The rule's `weights` must give one number for each process (%d).",
          k
        ),
        call. = FALSE
      )
    }
    weights[i, ] <- as.numeric(w)
    state <- rule@update(state, factors[i, ])
  }
  list(weights = weights, state = state)
}

#' The F-weighted portfolio
#'
#' @description
#' A weight rule for [rebalanced()] that follows a prior \eqn{F} over ways of
#' splitting wealth. It does as well as the prior-weighted average of every
#' constant split, without knowing in advance which split is best. With a
#' uniform or Dirichlet prior this is Cover's universal portfolio.
#'
#' @details
#' A *constant rebalanced portfolio* \eqn{b = (b^{(1)}, \dots, b^{(J)})}
#' brings the wealth back to the same split before every observation. With
#' components \eqn{A^{(1)}, \dots, A^{(J)}}, its wealth is
#' \deqn{S_t(b) = \prod_{i \le t} \sum_j b^{(j)} \frac{A^{(j)}_i}{A^{(j)}_{i-1}}}{S_t(b) = the product over i <= t of the sum over j of b_j * A_j,i / A_j,(i-1)}
#' The F-weighted portfolio uses, before observation \eqn{t}, the average of
#' the portfolios weighted by the prior and by how each has done so far,
#' \deqn{w_{t-1} = \frac{\int b \, S_{t-1}(b) \, dF(b)}{\int S_{t-1}(b) \, dF(b)}}{w_(t-1) = (integral of b * S_(t-1)(b) dF(b)) / (integral of S_(t-1)(b) dF(b))}
#' and its wealth is then the prior average of theirs,
#' \deqn{B_t = \int S_t(b) \, dF(b)}{B_t = integral of S_t(b) dF(b)}
#'
#' `f_weighted()` takes a prior on finitely many portfolios: the rows of
#' `portfolios`, with masses `prior`. The integrals are then sums, and the
#' result is exact for that prior. It is the same process as
#' [mean_process()] over one `rebalanced()` with constant weights for each
#' row, computed in one pass.
#'
#' **There is no closed form here for a continuous prior.** To use one,
#' choose the portfolios yourself, for example by drawing them from it (see
#' the examples). The result is exactly the F-weighted portfolio for the
#' prior that puts mass `prior` on the portfolios you chose, and only
#' approximately the one for the continuous prior you drew them from. More
#' draws bring the two closer, and the number needed grows quickly with the
#' number of components.
#'
#' Whatever the portfolios, the validity of the result is that of
#' [rebalanced()]: see there.
#'
#' @param portfolios A matrix with a row for each portfolio and a column for
#'   each component of the `rebalanced()` it is used in. Entries are
#'   non-negative and each row sums to 1.
#' @param prior The prior mass of each portfolio: one non-negative number for
#'   each row, divided by their total. Equal masses if not given.
#'
#' @return A weight rule, for the `weights` argument of [rebalanced()].
#'
#' @seealso [weight_rule()] to write other rules, and
#'   `vignette("f-weighted")` for a worked example.
#'
#' @references
#' T. M. Cover (1991). Universal portfolios. *Mathematical Finance*, 1(1),
#' 1-29.
#'
#' T. M. Cover and E. Ordentlich (1996). Universal portfolios with side
#' information. *IEEE Transactions on Information Theory*, 42(2), 348-363.
#' \doi{10.1109/18.485708}
#'
#' F. Orabona and K.-S. Jun (2024). Tight concentrations and confidence
#' sequences from the regret of universal portfolio. *IEEE Transactions on
#' Information Theory*, 70(1), 436-455.
#'
#' @examples
#' flips <- observations()
#' on_heads <- product_process(combine(\(x) ifelse(x == 1, 1.4, 0.6), flips))
#' on_tails <- product_process(combine(\(x) ifelse(x == 1, 0.6, 1.4), flips))
#'
#' # A prior on eleven splits between the two bets
#' share <- seq(0, 1, by = 0.1)
#' splits <- cbind(share, 1 - share)
#' blend <- rebalanced(on_heads, on_tails, weights = f_weighted(splits))
#'
#' set.seed(1)
#' update(flips, new_x = rbinom(60, 1, 0.7))
#' value(blend)
#'
#' # The same number, as the average of the eleven constant splits
#' constant <- lapply(share, function(s) {
#'   rebalanced(on_heads, on_tails, weights = c(s, 1 - s))
#' })
#' value(mean_process(constant))
#'
#' # Portfolios drawn from a Dirichlet(1/2, 1/2) prior: normalised gamma
#' # variables. This approximates the continuous prior; it is exact only for
#' # the 500 portfolios drawn.
#' draws <- matrix(rgamma(500 * 2, shape = 1 / 2), ncol = 2)
#' draws <- draws / rowSums(draws)
#' value(rebalanced(on_heads, on_tails, weights = f_weighted(draws)))
#'
#' @export
f_weighted <- function(portfolios, prior = NULL) {
  if (!is.matrix(portfolios) || !is.numeric(portfolios)) {
    stop(
      "`portfolios` must be a numeric matrix, with a row for each portfolio.",
      call. = FALSE
    )
  }
  if (nrow(portfolios) < 1L || ncol(portfolios) < 2L) {
    stop(
      "`portfolios` must have at least one row, and a column for each of ",
      "two or more processes.",
      call. = FALSE
    )
  }
  if (anyNA(portfolios) || any(portfolios < 0)) {
    stop("`portfolios` must be non-negative, with no missing values.",
         call. = FALSE)
  }
  if (any(abs(rowSums(portfolios) - 1) > 1e-8)) {
    stop("Each row of `portfolios` must sum to 1.", call. = FALSE)
  }
  n_portfolios <- nrow(portfolios)
  if (is.null(prior)) {
    prior <- rep(1, n_portfolios)
  }
  if (!is.numeric(prior) || length(prior) != n_portfolios || anyNA(prior) ||
        any(prior < 0) || any(is.infinite(prior)) || sum(prior) <= 0) {
    stop(
      "`prior` must be one non-negative number for each row of ",
      "`portfolios`, with at least one positive.",
      call. = FALSE
    )
  }
  portfolios <- unname(portfolios)
  log_prior <- log(prior / sum(prior))

  # The state is the log wealth of each portfolio
  start <- function(k) {
    if (k != ncol(portfolios)) {
      stop(
        sprintf(
          "`portfolios` has %d columns, but there are %d processes.",
          ncol(portfolios), k
        ),
        call. = FALSE
      )
    }
    numeric(n_portfolios)
  }
  # Posterior mass of each portfolio, one row of masses for each row of log
  # wealths. If every portfolio with prior mass is ruined the wealth is zero
  # whatever is done next, and the prior is used.
  posterior <- function(log_wealth) {
    scores <- sweep(log_wealth, 2L, log_prior, `+`)
    top <- scores[cbind(seq_len(nrow(scores)), max.col(scores, "first"))]
    scores[top == -Inf, ] <- rep(log_prior, each = sum(top == -Inf))
    top[top == -Inf] <- max(log_prior)
    mass <- exp(scores - top)
    mass / rowSums(mass)
  }
  rule <- weight_rule(
    start = start,
    weights = function(state) {
      drop(posterior(matrix(state, nrow = 1L)) %*% portfolios)
    },
    update = function(state, factors) {
      state + log(drop(portfolios %*% factors))
    },
    label = sprintf("F-weighted portfolio, prior on %d portfolios",
                    n_portfolios)
  )
  # Many observations at once. Row i of `before` holds the portfolios' log
  # wealths after observation i - 1, so the weights for observation i do not
  # use its factors.
  several <- function(state, factors) {
    n <- nrow(factors)
    gains <- log(mix_factors(factors, portfolios))
    # apply() drops the row when there is only one observation
    after <- sweep(matrix(apply(gains, 2L, cumsum), nrow = n), 2L, state, `+`)
    before <- rbind(state, after, deparse.level = 0)[seq_len(n), , drop = FALSE]
    list(weights = posterior(before) %*% portfolios, state = after[n, ])
  }
  # In blocks, so that the working matrices (a row for each observation and
  # a column for each portfolio) stay small however much data arrives
  rows_at_once <- max(1L, 200000L %/% n_portfolios)
  rule@chunk <- function(state, factors) {
    n <- nrow(factors)
    weights <- matrix(0, n, ncol(portfolios))
    for (from in seq(1L, n, by = rows_at_once)) {
      rows <- from:min(n, from + rows_at_once - 1L)
      block <- several(state, factors[rows, , drop = FALSE])
      weights[rows, ] <- block$weights
      state <- block$state
    }
    list(weights = weights, state = state)
  }
  rule
}

# What each portfolio multiplies by at each observation: a row for each
# observation and a column for each portfolio.
mix_factors <- function(factors, portfolios) {
  out <- matrix(0, nrow(factors), nrow(portfolios))
  for (j in seq_len(ncol(factors))) {
    held <- portfolios[, j] > 0
    out[, held] <- out[, held] + outer(factors[, j], portfolios[held, j])
  }
  out
}
