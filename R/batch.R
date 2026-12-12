#' An e-variable for a batch of observations
#'
#' @description
#' Marks an e-variable as applying to several observations at once: it takes a
#' batch of `size` observations and returns a single e-value for all of them.
#' Used with [e_process()], which holds observations back until a batch is
#' complete.
#'
#' @param e_variable A function mapping a batch of `size` observations (a
#'   vector, or a matrix or data frame with one observation per row) to one
#'   e-value.
#' @param size The number of observations in the batch.
#' @param data Anything worth keeping about this batch, such as a fitted model
#'   to warm-start the next one. It is stored in the e-process's batch log,
#'   where a `conditional` function can read it back with [last_batch()].
#' @return A `batch` object.
#'
#' @examples
#' # An e-variable for ten coin flips at a time: the likelihood ratio of the
#' # number of heads, for p = 0.7 against a fair coin.
#' heads_in_ten <- function(x) {
#'   dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
#' }
#'
#' ep <- e_process(batch(heads_in_ten, size = 10))
#' set.seed(1)
#' update(ep, new_x = rbinom(25, 1, 0.7))
#'
#' n_pending(ep)   # five flips are waiting for the third batch
#' value(ep, Inf)  # one entry per flip, changing only when a batch completes
#' batches(ep)
#'
#' @export
batch <- S7::new_class("batch",
  properties = list(
    e_variable = S7::class_function,
    size = S7::class_integer,
    data = S7::class_any
  ),
  constructor = function(e_variable, size, data = NULL) {
    if (!is.function(e_variable)) {
      stop("`e_variable` must be a function of a batch of observations.")
    }
    if (!is.numeric(size) || length(size) != 1L || is.na(size) ||
          size < 1 || size != trunc(size)) {
      stop("`size` must be a positive whole number.")
    }
    S7::new_object(
      S7::S7_object(),
      e_variable = e_variable,
      size = as.integer(size),
      data = data
    )
  }
)

S7::method(print, batch) <- function(x, ...) {
  cat("E-variable for a batch of", x@size, "observations\n")
  invisible(x)
}
