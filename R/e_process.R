#' @include threshold_test.R
NULL

#' E-process
#'
#' @description
#' A sequential test built from e-variables. Each record contributes an
#' e-value, the e-process is their running product, and the null hypothesis is
#' rejected the first time the product reaches `1 / alpha`. By Ville's
#' inequality this has Type I error at most `alpha`, however long sampling
#' continues.
#'
#' @details
#' Give exactly one of `e_variable` and `conditional`:
#'
#' - `e_variable` uses the same e-variable for every record. This is valid when
#'   it is an e-variable for each record given the records before it, as it is
#'   for independent and identically distributed records.
#' - `conditional` chooses the e-variable for each record from the records
#'   before it. It is called before every record with the past outcomes, and
#'   must return an e-variable that is valid for the next record conditionally
#'   on them. Use it when the alternative is learned from the past, when the
#'   null for the next record depends on the past (e.g. sampling without
#'   replacement), or both.
#'
#' seqan cannot check that what it is given really is an e-variable: the
#' guarantee is only as good as that assumption.
#'
#' The product is accumulated on the log scale. If an e-variable is an S7
#' object with a function-valued `log_f` property (as the random variables of
#' the ripr package are), that is used to get log e-values directly; otherwise
#' the log of its e-values is taken.
#'
#' An e-process can reject the null hypothesis but never accept it, so its
#' [decision()] is `"continue"` or `"reject_H0"`. After rejection the decision
#' and stopping time are frozen, but further data still update the e-process.
#' An infinite e-value (an outcome that is impossible under the null) makes the
#' e-process infinite from then on.
#'
#' `value()` returns the e-process itself; use `value(ep, log = TRUE)` for its
#' logarithm.
#'
#' @param e_variable A function mapping a batch of records to their e-values,
#'   one per record. A batch is a vector, or a matrix or data frame with one
#'   record per row.
#' @param alpha Type I error rate. The null hypothesis is rejected when the
#'   e-process reaches `1 / alpha`.
#' @param conditional A function mapping the past records to an e-variable (a
#'   function as for `e_variable`) for the next record. Before the first record
#'   the past is empty.
#' @param stream Optional [Stream] to fetch data from; `NULL` to feed data
#'   directly with `update(ep, new_x = data)`
#'
#' @examples
#' # A fixed e-variable (i.i.d. data).
#' # H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable.
#' lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
#'
#' ep <- e_process(lr, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' decision(ep)
#' stopping_time(ep)
#'
#' # Choosing the alternative from the past (i.i.d. data).
#' # H0: a coin is fair. The alternative for the next flip is the smoothed
#' # proportion of heads seen so far.
#' plug_in <- function(past) {
#'   p_hat <- (sum(past) + 1) / (length(past) + 2)
#'   function(x) ifelse(x == 1, p_hat, 1 - p_hat) / 0.5
#' }
#'
#' ep <- e_process(conditional = plug_in, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = rbinom(200, 1, 0.7))
#' decision(ep)
#' stopping_time(ep)
#'
#' # A null that changes with the past (sampling without replacement).
#' # An urn holds 100 balls. H0: exactly 50 are red; the alternative says 60.
#' # Each draw removes a ball, so both hypotheses give the next draw a
#' # probability that depends on what has already been drawn.
#' urn <- function(past, n_balls = 100, red_null = 50, red_alt = 60) {
#'   # Chance the next ball is red, if the urn started with `red` red balls
#'   p_red <- function(red) {
#'     min(max(red - sum(past), 0) / (n_balls - length(past)), 1)
#'   }
#'   p_null <- p_red(red_null)
#'   p_alt <- p_red(red_alt)
#'   function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
#' }
#'
#' ep <- e_process(conditional = urn, alpha = 0.05)
#' set.seed(1)
#' update(ep, new_x = sample(rep(c(1, 0), c(60, 40))))
#' decision(ep)
#' stopping_time(ep)
#' # Drawing a 51st red ball is impossible under the null, so the e-process
#' # ends up infinite
#' value(ep)
#'
#' @export
e_process <- S7::new_class("e_process",
  parent = ThresholdTest,
  properties = list(
    e_variable = S7::new_union(NULL, S7::class_function),
    conditional = S7::new_union(NULL, S7::class_function),
    alpha = S7::class_numeric
  ),
  constructor = function(e_variable = NULL,
                         alpha = 0.05,
                         conditional = NULL,
                         stream = NULL) {
    if (is.null(e_variable) == is.null(conditional)) {
      stop("Provide exactly one of `e_variable` and `conditional`.")
    }
    if (!is.function(if (is.null(e_variable)) conditional else e_variable)) {
      stop("`e_variable` and `conditional` must be functions.")
    }
    if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
          alpha <= 0 || alpha >= 1) {
      stop("alpha must be between 0 and 1")
    }

    S7::new_object(
      S7::S7_object(),
      e_variable = e_variable,
      conditional = conditional,
      alpha = alpha,
      lower_threshold = -Inf,
      upper_threshold = log(1 / alpha),
      stream = stream,
      description = "E-process",
      state = threshold_state()
    )
  }
)

# A function giving log e-values for a batch of records, from an e-variable:
# its own log form if it offers one, otherwise the log of its e-values.
log_e_variable <- function(e_variable) {
  if (!is.function(e_variable)) {
    stop("An e-variable must be a function of a batch of records.",
         call. = FALSE)
  }
  if (S7::S7_inherits(e_variable) && S7::prop_exists(e_variable, "log_f")) {
    log_f <- S7::prop(e_variable, "log_f")
    if (is.function(log_f)) {
      return(log_f)
    }
  }
  function(x) {
    e_values <- e_variable(x)
    if (is.numeric(e_values) && any(e_values < 0, na.rm = TRUE)) {
      stop("E-values must be non-negative.", call. = FALSE)
    }
    log(e_values)
  }
}

S7::method(log_increments, e_process) <- function(test, new_x, ...) {
  n_new <- n_records(new_x)

  if (is.null(test@conditional)) {
    increments <- log_e_variable(test@e_variable)(new_x)
    check_increments(increments, n_new, what = "e-value")
    return(increments)
  }

  # One e-variable per record, each chosen from the records before it
  state <- test@state
  outcomes <- bind_records(state$outcomes, new_x)
  n_past <- n_records(outcomes) - n_new
  increments <- numeric(n_new)
  for (i in seq_len(n_new)) {
    past <- take_records(outcomes, seq_len(n_past + i - 1L))
    record <- take_records(outcomes, n_past + i)
    increment <- log_e_variable(test@conditional(past))(record)
    check_increments(increment, 1L, what = "e-value")
    increments[i] <- increment
  }
  state$outcomes <- outcomes

  increments
}

S7::method(value, e_process) <- function(stat, n = 1L, log = FALSE, ...) {
  log_values <- tail(stat@state$history, n = n)
  if (log) log_values else exp(log_values)
}

S7::method(print, e_process) <- function(x, ...) {
  cat("E-process\n")
  cat("Current e-value:", format(exp(x@state$log_value), digits = 4), "\n")
  cat("Rejection threshold:", format(1 / x@alpha, digits = 4),
      "(alpha =", x@alpha, ")\n")
  print_threshold_test(x)
  invisible(x)
}
