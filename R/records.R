# Records are the observations a procedure consumes one at a time: the elements
# of a vector, or the rows of a matrix or data frame.

is_tabular <- function(x) is.matrix(x) || is.data.frame(x)

n_records <- function(x) NROW(x)

take_records <- function(x, idx) {
  if (is_tabular(x)) x[idx, , drop = FALSE] else x[idx]
}

bind_records <- function(x, y) {
  if (is.null(x)) {
    return(y)
  }
  if (is_tabular(x) != is_tabular(y)) {
    stop("New data must have the same shape as the data seen so far.")
  }
  if (is_tabular(x)) rbind(x, y) else c(x, y)
}
