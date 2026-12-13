#' @include sequential_test.R product_process.R
NULL

#' Sequential Probability Ratio Test (SPRT)
#'
#' @description
#' Wald's Sequential Probability Ratio Test for testing between two simple
#' hypotheses. The test continues until there is enough evidence to accept
#' one hypothesis or the other.
#'
#' @details
#' The SPRT tests H0: θ = θ0 vs H1: θ = θ1 by following the likelihood ratio
#'
#'   LR = prod(f1(x_i) / f0(x_i))
#'
#' where f0 and f1 are the likelihood functions under H0 and H1.
#'
#' Decision rules:
#' - If LR >= B, reject H0 (accept H1)
#' - If LR <= A, accept H0 (reject H1)
#' - Otherwise, continue sampling
#'
#' Where A = β/(1-α) and B = (1-β)/α for Type I error α and Type II error β.
#'
#' `sprt()` is a shorthand. It returns the [sequential_test()] that watches the
#' [product_process()] of the likelihood ratios, with
#' `reject = above(log(B), log = TRUE)` and
#' `accept = below(log(A), log = TRUE)`.
#'
#' `value(test)` is the likelihood ratio, and `value(test, log = TRUE)` the
#' log-likelihood ratio.
#'
#' @param log_likelihood_ratio_fn Function that computes log(f1(x)/f0(x)) for
#'   each record of a batch. It is called once per batch, so it must be
#'   vectorised: given n records it returns n values.
#' @param alpha Nominal Type I error rate (probability of rejecting H0 when true)
#' @param beta Nominal Type II error rate (probability of accepting H0 when H1 is true)
#' @param stream Optional [stream] to fetch data from; `NULL` to feed data
#'   directly with `update(test, new_x = data)`
#'
#' @return A [sequential_test()].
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
#' test <- sprt(log_likelihood_ratio_fn = llr_fn, alpha = 0.05, beta = 0.05)
#'
#' # Simulate data and test
#' set.seed(123)
#' data <- rbinom(100, 1, 0.7)  # True p = 0.7
#' update(test, new_x = data)
#' value(test, log = TRUE)  # Current LLR
#' decision(test)  # Check decision
#' is_stopped(test)  # Check if decision made
#' stopping_time(test)  # Check when decision was made
#'
#' @export
sprt <- function(log_likelihood_ratio_fn,
                 alpha = 0.05,
                 beta = 0.05,
                 stream = NULL) {
  if (!is.function(log_likelihood_ratio_fn)) {
    stop("`log_likelihood_ratio_fn` must be a function.")
  }
  # Validate error rates
  if (alpha <= 0 || alpha >= 1) {
    stop("alpha must be between 0 and 1")
  }
  if (beta <= 0 || beta >= 1) {
    stop("beta must be between 0 and 1")
  }

  likelihood_ratio <- product_process(
    log_scale_factor(log_likelihood_ratio_fn),
    stream = stream
  )
  likelihood_ratio@description <- "Likelihood ratio"

  sequential_test(
    likelihood_ratio,
    # A = beta / (1 - alpha), B = (1 - beta) / alpha, compared on the log
    # scale, where the log-likelihood ratios are added up
    reject = above(log((1 - beta) / alpha), log = TRUE),
    accept = below(log(beta / (1 - alpha)), log = TRUE)
  )
}
