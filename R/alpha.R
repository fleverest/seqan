#' @include base_classes.R algebra.R summaries.R product_process.R
NULL

#' The ALPHA martingale
#'
#' @description
#' ALPHA (Stark, 2023) tests whether the mean of a population of values in
#' \eqn{[0, u]} is at most \eqn{\mu}, from a random sample drawn without
#' replacement (or with, for `N = Inf`). `alpha_mart()` gives its test
#' martingale as a [product_process()], built from the processes described in
#' `vignette("building-test-processes")`. Rejecting when it reaches
#' `1 / alpha` is a test at level `alpha`:
#' `sequential_test(alpha_mart(...), reject = above(1 / alpha))`.
#'
#' In the notation of `vignette("notation")`, with \eqn{A} the process of
#' sampled values `x`, three quantities are kept as they stood before each
#' draw: the sum \eqn{S_{t-1}} of the earlier draws, the mean of the values
#' not yet drawn if the population mean were \eqn{\mu},
#' \deqn{m_{t-1} = \frac{N \mu - S_{t-1}}{N - (t - 1)}}{m_(t-1) = (N * mu - S_(t-1)) / (N - (t - 1))}
#' and an estimate \eqn{\eta_{t-1}} of the population mean, from `estim_mean`.
#' The martingale is `M`, with \eqn{M_0 = 1} and
#' \deqn{M_t = \prod_{i \le t} \left[ \frac{A_i}{m_{i-1}} \cdot \frac{\eta_{i-1} - m_{i-1}}{u - m_{i-1}} + \frac{u - \eta_{i-1}}{u - m_{i-1}} \right]}{M_t = the product over i <= t of (A_i / m_(i-1)) * (eta_(i-1) - m_(i-1)) / (u - m_(i-1)) + (u - eta_(i-1)) / (u - m_(i-1))}
#'
#' @details
#' The factor for a draw is 1 once the null has become certain
#' (\eqn{m_{t-1} \ge u}), which leaves the martingale where it is, and
#' infinite once it has become impossible (\eqn{m_{t-1} < 0}).
#'
#' `estim_mean` is called with the lagged summaries as whole vectors, one
#' entry per draw: the sum of the earlier draws, how many there were, their
#' variance, and \eqn{m_{t-1}}; then `mu`, `u` and anything given in `...`.
#' It must return one estimate per draw, each between \eqn{m_{t-1}} and
#' \eqn{u}: an estimate below \eqn{m_{t-1}} would bet against the alternative
#' and the test would lose its guarantee. [shrink_trunc()] is the default.
#'
#' The draws must be in random order. seqan cannot check that, nor that the
#' values lie in \eqn{[0, u]}.
#'
#' This follows the reference implementation in SHANGRLA
#' (<https://github.com/pbstark/SHANGRLA>), against which it is tested. Where
#' SHANGRLA reports p-values, use [p_value()] on the result.
#'
#' @param x The [process] of sampled values, such as [observations()] or a
#'   [combine()] of it. By default the data themselves.
#' @param N The size of the population. `Inf`, the default, for sampling with
#'   replacement.
#' @param mu The mean of the population under the null hypothesis, which is
#'   that the mean is at most `mu`.
#' @param u The upper bound on the values.
#' @param estim_mean A function estimating the population mean before each
#'   draw. See Details.
#' @param ... Further arguments for `estim_mean`, such as `eta0` for
#'   [shrink_trunc()].
#'
#' @return A [product_process()].
#'
#' @references
#' P. B. Stark (2023). ALPHA: Audit that learns from previously hand-audited
#' ballots. *Annals of Applied Statistics* 17(1), 641-679.
#' \doi{10.1214/22-AOAS1646}
#'
#' @examples
#' # A population of 1,000 values with mean 0.56. H0: its mean is at most 1/2.
#' set.seed(11)
#' population <- sample(rep(c(1, 0), c(560, 440)))
#'
#' mart <- alpha_mart(N = 1000, eta0 = 0.56)
#' test <- sequential_test(mart, reject = above(1 / 0.05))
#' update(test, new_x = population[1:200])
#' decision(test)
#' stopping_time(test)
#'
#' # Scores computed from the data: an assorter for a two-candidate contest
#' ballots <- observations()
#' scores <- combine(\(b) (1 + (b == "a") - (b == "b")) / 2, ballots)
#' mart <- alpha_mart(scores, N = 500, eta0 = 0.6)
#' set.seed(1)
#' update(mart, new_x = sample(rep(c("a", "b", "c"), c(250, 150, 100)))[1:120])
#' value(mart)
#'
#' @export
alpha_mart <- function(x = observations(), N = Inf, mu = 1 / 2, u = 1,
                       estim_mean = shrink_trunc, ...) {
  check_process(x, "x")
  check_population(N, mu)
  if (!is.numeric(u) || length(u) != 1L || is.na(u) || u <= 0) {
    stop("`u` must be a single positive number.", call. = FALSE)
  }
  if (!is.function(estim_mean)) {
    stop("`estim_mean` must be a function.", call. = FALSE)
  }
  extra <- list(...)

  total <- stats::lag(running_sum(x))
  seen <- stats::lag(counter(x))
  var <- stats::lag(running_variance(x))
  m <- stats::lag(remaining_mean(x, pop_size = N, pop_mean = mu))

  eta <- combine(
    function(total, seen, var, m) {
      do.call(
        estim_mean, c(list(total, seen, var, m, mu = mu, u = u), extra)
      )
    },
    total, seen, var, m,
    vectorised = TRUE
  )
  term <- combine(
    function(x, m, eta) alpha_term(x, m, eta, u = u),
    x, m, eta,
    vectorised = TRUE
  )
  mart <- product_process(term)
  mart@description <- "ALPHA martingale"
  mart
}

# The factor of ALPHA for each draw: the draw, the mean of what is left if the
# null is true, and the estimate of the population mean.
alpha_term <- function(x, m, eta, u = 1) {
  term <- ifelse(x == 0, 0, x / m) * (eta - m) / (u - m) + (u - eta) / (u - m)
  term[m >= u] <- 1    # the null is now certain: nothing to gain
  term[m < 0] <- Inf   # the null is now impossible
  term
}

#' The shrink-trunc estimator of a population mean
#'
#' @description
#' Stark's "shrink-trunc" estimator, the default `estim_mean` of
#' [alpha_mart()]. Before each draw it takes the mean of the earlier draws,
#' shrinks it towards a starting guess `eta0` as though `d` earlier draws had
#' come out at `eta0`, optionally shrinks that towards `u`, and truncates the
#' result to lie between \eqn{m_{t-1}} and \eqn{u}.
#'
#' With \eqn{S_{t-1}} the sum and \eqn{V_{t-1}} the variance of the first
#' \eqn{t - 1} draws:
#' \deqn{\sigma_{t-1} = \max\{\sqrt{V_{t-1}}, \mathrm{minsd}\} \text{ for } t \ge 3, \text{ and } 1 \text{ otherwise}}{sigma_(t-1) = max(sqrt(V_(t-1)), minsd) for t >= 3, and 1 otherwise}
#' \deqn{\hat\eta_{t-1} = \left( \frac{d \eta_0 + S_{t-1}}{d + t - 1} + \frac{f u}{\sigma_{t-1}} \right) \Big/ \left( 1 + \frac{f}{\sigma_{t-1}} \right)}{etahat_(t-1) = ((d * eta0 + S_(t-1)) / (d + t - 1) + f * u / sigma_(t-1)) / (1 + f / sigma_(t-1))}
#' \deqn{e_{t-1} = \frac{c}{\sqrt{d + t - 1}}, \qquad \eta_{t-1} = \min\{\max\{\hat\eta_{t-1}, m_{t-1} + e_{t-1}\}, u - e_{t-1}\}}{e_(t-1) = c / sqrt(d + t - 1), eta_(t-1) = min(max(etahat_(t-1), m_(t-1) + e_(t-1)), u - e_(t-1))}
#'
#' @details
#' The arguments and their defaults follow `shrink_trunc` in SHANGRLA
#' (<https://github.com/pbstark/SHANGRLA>). It is written for whole vectors,
#' with one entry per draw.
#'
#' @param total The sum of the earlier draws, \eqn{S_{t-1}}.
#' @param seen How many earlier draws there were, \eqn{t - 1}.
#' @param var The variance of the earlier draws, \eqn{V_{t-1}}, as given by
#'   [running_variance()]. Used only when `f` is not 0.
#' @param m The mean of the values not yet drawn if the null were true,
#'   \eqn{m_{t-1}}.
#' @param eta0 The starting guess at the population mean, between `mu` and
#'   `u`. By default just below `u`.
#' @param mu The population mean under the null.
#' @param u The upper bound on the values.
#' @param c Scale of the margin kept between the estimate and both
#'   \eqn{m_{t-1}} and `u`, which narrows as draws accumulate.
#' @param d The weight of `eta0`, as a number of draws.
#' @param f The weight of `u`, relative to the standard deviation of the
#'   draws. 0 for no shrinkage towards `u`.
#' @param minsd The smallest standard deviation to divide by.
#'
#' @return The estimates, one per draw.
#'
#' @examples
#' # Before the fourth draw, having seen 1, 0 and 1, from a population of 100
#' # whose mean the null says is 1/2
#' m <- (100 * 0.5 - 2) / (100 - 3)
#' shrink_trunc(total = 2, seen = 3, var = 2 / 9, m = m, eta0 = 0.6)
#'
#' # With a weaker starting guess the draws count for more
#' shrink_trunc(total = 2, seen = 3, var = 2 / 9, m = m, eta0 = 0.6, d = 10)
#'
#' @export
shrink_trunc <- function(total, seen, var, m,
                         eta0 = u * (1 - .Machine$double.eps), mu = 1 / 2,
                         u = 1, c = (eta0 - mu) / 2 - .Machine$double.eps,
                         d = 100, f = 0, minsd = 1e-6) {
  eps <- .Machine$double.eps
  if (u - c < mu + c) c <- (u - c) / 2             # keep the bounds consistent
  sd <- ifelse(seen < 2, 1, pmax(sqrt(var), minsd))
  eta <- ((d * eta0 + total) / (d + seen) + u * f / sd) / (1 + f / sd)
  tol <- c / sqrt(d + seen)
  pmin(pmax(eta, m * (1 + eps) + tol), u * (1 - eps) - tol)
}

#' An anytime-valid p-value from an e-process
#'
#' @description
#' The process \eqn{P} of p-values of an e-process \eqn{M}: one over the
#' largest value \eqn{M} has taken so far, and at most 1.
#' \deqn{P_t = \min\left\{1, \frac{1}{\max_{i \le t} M_i}\right\}}{P_t = min(1, 1 / max(M_1, ..., M_t))}
#'
#' When \eqn{M} is an e-process under the null hypothesis, \eqn{P_t} is a
#' valid p-value at every \eqn{t} at once: the chance that it ever falls to
#' `alpha` or below is at most `alpha`. Rejecting when it does is the same
#' test as rejecting when \eqn{M} reaches `1 / alpha`.
#'
#' @details
#' seqan only does the arithmetic: whether these are p-values depends on
#' whether `process` is an e-process. Before any data the p-value is 1.
#'
#' @param process A [process], such as a [product_process()].
#' @return A [process].
#'
#' @examples
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#' ep <- product_process(lr)
#' p <- p_value(ep)
#'
#' set.seed(1)
#' update(ep, new_x = rbinom(40, 1, 0.7))
#' round(value(p, Inf), 3)
#' stopping_time(below(0.05), p)
#' stopping_time(above(1 / 0.05), ep)
#'
#' @export
p_value <- function(process) {
  check_process(process)
  peak <- running(process, function(peak, m) max(peak, m), start = 0)
  p <- combine(function(peak) pmin(1, 1 / peak), peak, vectorised = TRUE)
  p@description <- paste0("p-value of (", process@description, ")")
  p
}
