#' @include base_classes.R stopping_rule.R sequential_test.R
NULL

#' Plot the path of a process or a test
#'
#' @description
#' `plot()` draws the values of a process so far as a line, against the number
#' of observations. For a [sequential_test()] it draws the test's process, with
#' a dashed line at each threshold of its stopping rules.
#'
#' @details
#' Thresholds are drawn for rules made with [above()] and [below()], and for
#' combinations of them with `|` and `&`. Other rules, such as [after()] or one
#' written by hand, add nothing to the plot. The vertical axis is extended
#' where needed so that every threshold is in view.
#'
#' Only processes of single numbers can be plotted, not ones whose values are
#' rows of a table.
#'
#' Further arguments are passed to [graphics::plot.default()], so that
#' `log = "y"` gives a logarithmic axis, which suits a running product, and
#' `col`, `main`, `ylim` and the like work as usual.
#'
#' @param x A [process] or a [sequential_test()].
#' @param ... Passed to [graphics::plot.default()].
#' @return `x`, invisibly.
#'
#' @examples
#' flip <- observations()
#' stake <- function(flip) ifelse(flip == 1, 1.4, 0.6)
#' wealth <- product_process(combine(stake, flip))
#' test <- sequential_test(wealth, reject = above(20))
#'
#' set.seed(1)
#' update(test, new_x = rbinom(50, 1, 0.7))
#'
#' plot(running_mean(flip))
#' plot(test, log = "y")
#'
#' @name plot.process
#' @importFrom graphics plot
#' @usage NULL
NULL

plot_path <- function(x, thresholds = numeric(), ...) {
  values <- value(x, Inf)
  if (!is.atomic(values) || !is.null(dim(values)) ||
        !(is.numeric(values) || is.logical(values))) {
    stop("Only a process of single numbers can be plotted.", call. = FALSE)
  }
  if (length(values) == 0L) {
    stop("There is nothing to plot: the process has no observations yet.",
         call. = FALSE)
  }
  values <- as.numeric(values)
  in_view <- c(values, thresholds)
  defaults <- list(
    type = "l", xlab = "Observations", ylab = "Value", las = 1,
    ylim = range(in_view[is.finite(in_view)])
  )
  given <- list(...)
  args <- c(
    list(x = seq_along(values), y = values), given,
    defaults[setdiff(names(defaults), names(given))]
  )
  do.call(graphics::plot.default, args)
  if (length(thresholds) > 0L) {
    graphics::abline(h = thresholds, lty = 2, col = "grey40")
  }
}

#' @rdname plot.process
#' @usage \S3method{plot}{process}(x, ...)
S7::method(plot, process) <- function(x, ...) {
  plot_path(x, ...)
  invisible(x)
}

#' @rdname plot.process
#' @usage \S3method{plot}{sequential_test}(x, ...)
S7::method(plot, sequential_test) <- function(x, ...) {
  rules <- list(x@reject, x@accept)
  thresholds <- unlist(lapply(rules, function(rule) {
    if (is.null(rule)) numeric() else rule@thresholds
  }))
  plot_path(x@process, thresholds = unique(thresholds), ...)
  invisible(x)
}
