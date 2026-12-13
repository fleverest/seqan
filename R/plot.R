#' @include base_classes.R algebra.R summaries.R product_process.R batched.R
#' @include stopped.R sequential_test.R
NULL

#' Draw how a process is built
#'
#' @description
#' Draws a process as a diagram of the processes it was built from: the data
#' at the top, the process itself at the bottom, and an arrow from each
#' process to the ones that use it.
#'
#' @details
#' Boxes are coloured by what the process does: holds data or a lagged copy,
#' accumulates over observations, combines several processes at each
#' observation, or stops and decides. A process that is [predictable()] has a
#' heavy outline.
#'
#' A ready-made construction such as [alpha_mart()] is drawn as a single box
#' when it is part of something larger. `expand = TRUE` draws its insides too.
#'
#' @param x A [process] or a [sequential_test()].
#' @param expand Whether to draw the insides of ready-made constructions.
#' @param cex Size of the text, relative to what fits.
#' @param ... Unused.
#' @return `x`, invisibly.
#'
#' @examples
#' flip <- observations()
#' p_hat <- (1 + running_sum(flip)) / (2 + counter(flip))
#' bet <- combine(\(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p)), flip, lag(p_hat))
#' plot(sequential_test(product_process(bet), reject = above(20)))
#'
#' @name plot.process
#' @importFrom graphics plot
#' @usage NULL
NULL

plot_colours <- list(
  data       = list(fill = "#EFEFEF", line = "#5E5E5E", text = "#2C2C2C"),
  accumulate = list(fill = "#E1F5EE", line = "#0F6E56", text = "#085041"),
  combine    = list(fill = "#EEEDFE", line = "#534AB7", text = "#3C3489"),
  decide     = list(fill = "#FBEEDC", line = "#A8641B", text = "#6E400E")
)

# The summaries of a process, by their description: label and explanation
summary_labels <- list(
  "Running sum" = c("running_sum()", "sum so far"),
  "Running mean" = c("running_mean()", "mean so far"),
  "Running variance" = c("running_variance()", "variance so far"),
  "Running maximum" = c("running_max()", "largest so far"),
  "Running minimum" = c("running_min()", "smallest so far"),
  "Data point counter" = c("counter()", "how many so far"),
  "Mean of the unsampled part of a finite population" =
    c("remaining_mean()", "mean of what is left"),
  "Running summary" = c("running()", "a summary so far")
)

# How one process is drawn: its label, a line of explanation, its kind, and
# the processes drawn above it.
plot_node <- function(x, expand, root) {
  node <- function(label, sub, kind, inputs = list()) {
    list(label = label, sub = sub, kind = kind, inputs = inputs)
  }
  if (S7::S7_inherits(x, sequential_test)) {
    rules <- c(
      if (!is.null(x@reject)) paste("reject when", x@reject@label),
      if (!is.null(x@accept)) paste("accept when", x@accept@label)
    )
    return(node("sequential_test()", paste(rules, collapse = "; "), "decide",
                list(x@process)))
  }
  unit <- x@state$unit
  if (!is.null(unit) && !expand && !root) {
    return(node(unit$label, x@description, "accumulate", unit$inputs))
  }
  if (S7::S7_inherits(x, observations)) {
    return(node("observations()", "the data", "data"))
  }
  if (S7::S7_inherits(x, stopped)) {
    return(node("stopped()", paste("frozen when", x@stopping_time@label),
                "decide", list(x@process)))
  }
  if (S7::S7_inherits(x, min_process)) {
    return(node("min_process()", "the smallest at each observation", "combine",
                x@processes))
  }
  if (S7::S7_inherits(x, mean_process)) {
    return(node("mean_process()", "a weighted mean at each observation",
                "combine", x@processes))
  }
  if (S7::S7_inherits(x, batched)) {
    return(node("batched()", "a factor for each batch", "accumulate",
                list(x@x)))
  }
  if (S7::S7_inherits(x, product_process)) {
    return(node("product_process()", "running product", "accumulate",
                list(x@factor)))
  }
  if (S7::S7_inherits(x, derived_process)) {
    if (identical(x@predictable, "always") &&
          grepl(", lagged$", x@description)) {
      return(node("lag()", "before each observation", "data", x@inputs))
    }
    if (x@description %in% names(summary_labels)) {
      known <- summary_labels[[x@description]]
      return(node(known[1L], known[2L], "accumulate", x@inputs))
    }
    label <- x@state$plot_label
    return(node(if (is.null(label)) "combine()" else label,
                "at each observation", "combine", x@inputs))
  }
  # A process fed data directly
  node(tolower_first(x@description), "fed data directly", "data")
}

tolower_first <- function(text) {
  paste0(tolower(substr(text, 1L, 1L)), substr(text, 2L, nchar(text)))
}

# The graph of a process: its nodes, each with the indices of its inputs.
plot_graph <- function(x, expand) {
  nodes <- list()
  states <- list()
  visit <- function(x, root = FALSE) {
    state <- if (S7::S7_inherits(x, process)) x@state else NULL
    if (!is.null(state)) {
      for (i in seq_along(states)) {
        if (identical(states[[i]], state)) {
          return(i)
        }
      }
    }
    index <- length(nodes) + 1L
    nodes[[index]] <<- list()
    states[[index]] <<- state
    found <- plot_node(x, expand, root)
    found$predictable <- S7::S7_inherits(x, process) && predictable(x)
    found$inputs <- vapply(found$inputs, visit, integer(1))
    nodes[[index]] <<- found
    index
  }
  visit(x, root = TRUE)
  nodes
}

# Layers from the data down, with a pass-through point wherever an arrow
# crosses a layer, ordered within each layer to keep arrows short.
plot_layout <- function(nodes) {
  depth <- integer(length(nodes))
  for (i in rev(seq_along(nodes))) {
    # Nodes are numbered from the root, so inputs come later
    inputs <- nodes[[i]]$inputs
    depth[i] <- if (length(inputs) == 0L) 0L else NA_integer_
  }
  repeat {
    waiting <- which(is.na(depth))
    if (length(waiting) == 0L) break
    for (i in waiting) {
      below <- depth[nodes[[i]]$inputs]
      if (!anyNA(below)) depth[i] <- max(below) + 1L
    }
  }
  # Each arrow as a chain of points, one per layer it passes
  points <- data.frame(node = seq_along(nodes), layer = depth)
  arrows <- list()
  for (to in seq_along(nodes)) {
    for (from in nodes[[to]]$inputs) {
      chain <- from
      if (depth[to] - depth[from] > 1L) {
        for (layer in (depth[from] + 1L):(depth[to] - 1L)) {
          points[nrow(points) + 1L, ] <- list(NA_integer_, layer)
          chain <- c(chain, nrow(points))
        }
      }
      arrows[[length(arrows) + 1L]] <- c(chain, to)
    }
  }
  # Order within layers by the average position of neighbours
  position <- stats::ave(seq_len(nrow(points)), points$layer, FUN = seq_along)
  neighbours <- function(direction) {
    out <- vector("list", nrow(points))
    for (chain in arrows) {
      for (k in seq_len(length(chain) - 1L)) {
        upper <- chain[k]
        lower <- chain[k + 1L]
        if (direction == "up") {
          out[[lower]] <- c(out[[lower]], upper)
        } else {
          out[[upper]] <- c(out[[upper]], lower)
        }
      }
    }
    out
  }
  above <- neighbours("up")
  below <- neighbours("down")
  layers <- sort(unique(points$layer))
  for (sweep in 1:6) {
    down <- sweep %% 2L == 1L
    for (layer in if (down) layers else rev(layers)) {
      here <- which(points$layer == layer)
      near <- if (down) above[here] else below[here]
      centre <- vapply(seq_along(here), function(k) {
        if (length(near[[k]]) == 0L) position[here[k]] else mean(position[near[[k]]])
      }, numeric(1))
      position[here[order(centre, position[here])]] <- seq_along(here)
    }
  }
  points$position <- position
  list(points = points, arrows = arrows)
}

draw_process <- function(x, expand = FALSE, cex = 1, ...) {
  nodes <- plot_graph(x, expand)
  layout <- plot_layout(nodes)
  points <- layout$points
  n_layers <- max(points$layer) + 1L

  op <- graphics::par(mar = c(1.6, 0.3, 0.3, 0.3), xpd = NA)
  on.exit(graphics::par(op))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))

  # Box widths from their text, and a text size at which every layer fits
  is_box <- !is.na(points$node)
  label <- sub <- character(nrow(points))
  label[is_box] <- vapply(nodes, function(n) n$label, "")
  sub[is_box] <- vapply(nodes, function(n) n$sub, "")
  width_at <- function(size) {
    w <- pmax(
      graphics::strwidth(label, cex = size, family = "mono", font = 2),
      graphics::strwidth(sub, cex = 0.9 * size)
    ) + graphics::strwidth("MM", cex = size)
    w[!is_box] <- graphics::strwidth("M", cex = size)
    w
  }
  gap_at <- function(size) graphics::strwidth("M", cex = size)
  needed <- function(size) {
    w <- width_at(size)
    max(tapply(w, points$layer, sum) +
          (tapply(w, points$layer, length) - 1) * gap_at(size))
  }
  size <- 1
  while (needed(size) > 1 && size > 0.3) size <- size * 0.95
  layer_height <- 1 / n_layers
  line <- graphics::strheight("M", cex = size)
  size <- size * min(1, 0.5 * layer_height / (3.2 * line))
  size <- size * cex
  width <- width_at(size)
  height <- 3.2 * graphics::strheight("M", cex = size)

  # Spread each layer across the page, in order
  px <- numeric(nrow(points))
  for (layer in unique(points$layer)) {
    here <- which(points$layer == layer)
    here <- here[order(points$position[here])]
    slack <- (1 - sum(width[here])) / (length(here) + 1)
    px[here] <- cumsum(width[here]) - width[here] / 2 + slack * seq_along(here)
  }
  py <- 1 - (points$layer + 0.5) * layer_height

  for (chain in layout$arrows) {
    k <- length(chain)
    xs <- px[chain]
    ys <- py[chain]
    ys[1L] <- ys[1L] - height / 2
    ys[k] <- ys[k] + height / 2
    if (k > 2L) {
      graphics::lines(xs[-k], ys[-k], col = "#5E5E5E", lwd = 1.2)
    }
    graphics::arrows(
      xs[k - 1L], ys[k - 1L], xs[k], ys[k],
      length = 0.07, col = "#5E5E5E", lwd = 1.2
    )
  }
  for (i in which(is_box)) {
    node <- nodes[[points$node[i]]]
    colour <- plot_colours[[node$kind]]
    graphics::rect(
      px[i] - width[i] / 2, py[i] - height / 2,
      px[i] + width[i] / 2, py[i] + height / 2,
      col = colour$fill, border = colour$line,
      lwd = if (node$predictable) 2.6 else 1
    )
    graphics::text(
      px[i], py[i] + height * 0.2, node$label,
      cex = size, family = "mono", font = 2, col = colour$text
    )
    graphics::text(
      px[i], py[i] - height * 0.22, node$sub, cex = 0.9 * size,
      col = colour$line
    )
  }
  graphics::legend(
    "bottom", horiz = TRUE, bty = "n", inset = -0.035, cex = 0.8,
    legend = c("Data and lag", "Accumulates", "Combines", "Stops or decides",
               "Predictable"),
    pch = c(22, 22, 22, 22, 22), pt.cex = 1.6,
    pt.bg = c(plot_colours$data$fill, plot_colours$accumulate$fill,
              plot_colours$combine$fill, plot_colours$decide$fill, "white"),
    col = c(plot_colours$data$line, plot_colours$accumulate$line,
            plot_colours$combine$line, plot_colours$decide$line, "black"),
    pt.lwd = c(1, 1, 1, 1, 2.6)
  )
  invisible(x)
}

#' @rdname plot.process
S7::method(plot, process) <- function(x, expand = FALSE, cex = 1, ...) {
  draw_process(x, expand = expand, cex = cex)
}

#' @rdname plot.process
S7::method(plot, sequential_test) <- function(x, expand = FALSE, cex = 1, ...) {
  draw_process(x, expand = expand, cex = cex)
}
