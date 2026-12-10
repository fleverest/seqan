#' @include boundary_test.R
NULL

#' Sequential Probability Ratio Test (SPRT)
#'
#' @description
#' Implements Wald's Sequential Probability Ratio Test for testing between
#' two simple hypotheses. The test continues until sufficient evidence is
#' collected to accept one hypothesis or the other.
#'
#' @details
#' The SPRT tests H0: θ = θ0 vs H1: θ = θ1 by computing the log-likelihood
#' ratio statistic:
#'   
#'   LLR = sum(log(f1(x_i) / f0(x_i)))
#'   
#' where f0 and f1 are the likelihood functions under H0 and H1.
#' 
#' Decision rules:
#' - If LLR >= log(B), reject H0 (accept H1)
#' - If LLR <= log(A), accept H0 (reject H1)  
#' - Otherwise, continue sampling
#' 
#' Where A = β/(1-α) and B = (1-β)/α for Type I error α and Type II error β.
#'
#' @param log_likelihood_ratio_fn Function that computes log(f1(x)/f0(x)) for
#'   each record of a batch. It is called once per batch, so it must be
#'   vectorised: given n records it returns n values.
#' @param alpha Nominal Type I error rate (probability of rejecting H0 when true)
#' @param beta Nominal Type II error rate (probability of accepting H0 when H1 is true)
#' @param stream Optional [Stream] to fetch data from; `NULL` to feed data
#'   directly with `update(sprt, new_x = data)`
#'
#' @details
#' The decision boundaries log(A) and log(B) are stored in the
#' `lower_threshold` and `upper_threshold` properties.
#'
#' @examples
#' # Test if coin is fair (p=0.5) vs biased (p=0.7)
#' # For Bernoulli data, LLR = log((p1/p0)^x * ((1-p1)/(1-p0))^(1-x))
#' llr_fn <- function(x) {
#'   p0 <- 0.5
#'   p1 <- 0.7
#'   x * log(p1/p0) + (1-x) * log((1-p1)/(1-p0))
#' }
#' 
#' sprt <- SPRT(log_likelihood_ratio_fn = llr_fn, alpha = 0.05, beta = 0.05)
#' 
#' # Simulate data and test
#' set.seed(123)
#' data <- rbinom(100, 1, 0.7)  # True p = 0.7
#' update(sprt, new_x = data)
#' value(sprt)  # Current LLR
#' decision(sprt)  # Check decision
#' is_stopped(sprt)  # Check if decision made
#' stopping_time(sprt)  # Check when decision was made
#' 
#' @export
SPRT <- S7::new_class("SPRT",
  parent = BoundaryTest,
  properties = list(
    log_likelihood_ratio_fn = S7::class_function,
    alpha = S7::class_numeric,
    beta = S7::class_numeric
  ),
  constructor = function(log_likelihood_ratio_fn,
                         alpha = 0.05,
                         beta = 0.05,
                         stream = NULL) {
    # Validate error rates
    if (alpha <= 0 || alpha >= 1) {
      stop("alpha must be between 0 and 1")
    }
    if (beta <= 0 || beta >= 1) {
      stop("beta must be between 0 and 1")
    }

    S7::new_object(
      S7::S7_object(),
      log_likelihood_ratio_fn = log_likelihood_ratio_fn,
      alpha = alpha,
      beta = beta,
      # A = beta / (1 - alpha), B = (1 - beta) / alpha
      lower_threshold = log(beta / (1 - alpha)),
      upper_threshold = log((1 - beta) / alpha),
      stream = stream,
      description = "Sequential Probability Ratio Test",
      state = boundary_state()
    )
  }
)

S7::method(log_increments, SPRT) <- function(test, new_x, ...) {
  test@log_likelihood_ratio_fn(new_x)
}

#' @rdname update.Stat
#' @usage NULL
S7::method(update, SPRT) <- function(object, new_x = NULL, ...) {
  was_stopped <- is_stopped(object)
  if (was_stopped) {
    message("SPRT has already stopped. Use reset() to restart.")
  }

  update_boundary_test(object, new_x)

  if (!was_stopped && is_stopped(object)) {
    message("SPRT stopping condition met.")
  }

  invisible(object)
}

S7::method(print, SPRT) <- function(x, ...) {
  cat("Sequential Probability Ratio Test\n")
  cat("Current LLR:", round(x@state$log_value, 4), "\n")
  cat("Decision boundaries: [", round(x@lower_threshold, 4), ",",
      round(x@upper_threshold, 4), "]\n")
  cat("Error rates: \u03b1 =", x@alpha, ", \u03b2 =", x@beta, "\n")
  print_boundary_test(x)
  invisible(x)
}
