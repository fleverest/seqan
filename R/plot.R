#' @include base_classes.R algebra.R summaries.R product_process.R batched.R
#' @include stopped.R sequential_test.R
NULL

#' Draw how a process is built
#'
#' @description
#' `plot()` draws a process as a diagram of the processes it was built from:
#' the data at the top, the process itself at the bottom, and an arrow from
#' each process to the ones that use it. `as_mermaid()` gives the same
#' diagram as Mermaid source, for documents that render it themselves.
#'
#' @details
#' Boxes are coloured by what the process does: holds data or a lagged copy,
#' accumulates over observations, combines several processes at each
#' observation, or stops and decides. A process that is [predictable()] has a
#' heavy outline, so it is easy to see that everything a bet uses, apart from
#' the observation itself, comes from the past.
#'
#' A ready-made construction such as [alpha_mart()] is drawn as a single box
#' when it is part of something larger. `expand = TRUE` draws its insides too.
#'
#' The diagram is drawn with grid graphics, so in a Quarto or R Markdown
#' document a chunk that calls `plot()` gives a vector figure in HTML and in
#' PDF alike. For Quarto's own diagram rendering, write the result of
#' `as_mermaid()` to a file and name it in a `{mermaid}` cell with the `file`
#' option.
#'
#' @param x A [process] or a [sequential_test()].
#' @param expand Whether to draw the insides of ready-made constructions.
#' @param cex Size of the text, relative to what fits.
#' @param ... Unused.
#' @return `plot()` returns `x`, invisibly. `as_mermaid()` returns the diagram
#'   source as a single string, which prints as text.
#'
#' @examples
#' flip <- observations()
#' p_hat <- (1 + running_sum(flip)) / (2 + counter(flip))
#' stake <- function(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p))
#' test <- sequential_test(
#'   product_process(combine(stake, flip, lag(p_hat))), reject = above(20)
#' )
#' plot(test)
#' as_mermaid(test)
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
  if (!is.null(unit) && (isTRUE(unit$always) || (!expand && !root))) {
    return(node(unit$label, unit$sub, "accumulate", unit$inputs))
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
  draw <- x@state$draw
  inputs <- if (S7::S7_inherits(x, derived_process)) x@inputs else list()
  if (!is.null(draw)) {
    return(node(draw$label, draw$sub, draw$kind, inputs))
  }
  if (length(inputs) > 0L) {
    return(node("process", x@description, "combine", inputs))
  }
  # A process fed data directly
  node(
    sub("^(.)", "\\L\\1", x@description, perl = TRUE), "fed data directly",
    "data"
  )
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

# Sizes on the page, as fractions of it, for text of a given size.
text_width <- function(text, cex, mono = FALSE) {
  gp <- if (mono) {
    grid::gpar(cex = cex, fontfamily = "mono", fontface = "bold")
  } else {
    grid::gpar(cex = cex)
  }
  vapply(text, function(one) {
    grid::convertWidth(
      grid::grobWidth(grid::textGrob(one, gp = gp)), "npc", valueOnly = TRUE
    )
  }, numeric(1), USE.NAMES = FALSE)
}

line_height <- function(cex) {
  grid::convertHeight(
    grid::unit(1, "lines"), "npc", valueOnly = TRUE
  ) * cex
}

# Where each point of the layout goes: layers down the page, and within a
# layer as close as possible to the points it is joined to.
place_points <- function(points, arrows, width, gap) {
  layers <- sort(unique(points$layer))
  x <- numeric(nrow(points))
  spread <- function(here, wanted) {
    # In order, no closer than the boxes allow, then centred on what was wanted
    placed <- wanted
    for (k in seq_along(here)[-1L]) {
      least <- placed[k - 1L] + (width[here[k - 1L]] + width[here[k]]) / 2 + gap
      placed[k] <- max(placed[k], least)
    }
    placed <- placed - mean(placed - wanted)
    # Keep the layer on the page
    left <- placed[1L] - width[here[1L]] / 2
    right <- placed[length(here)] + width[here[length(here)]] / 2
    if (right - left >= 1) {
      placed <- (placed - left) / (right - left)
    } else if (left < 0) {
      placed <- placed - left
    } else if (right > 1) {
      placed <- placed - (right - 1)
    }
    placed
  }
  for (layer in layers) {
    here <- which(points$layer == layer)
    here <- here[order(points$position[here])]
    total <- sum(width[here]) + gap * (length(here) - 1L)
    start <- (1 - total) / 2
    x[here] <- start + cumsum(width[here]) - width[here] / 2 +
      gap * (seq_along(here) - 1L)
  }
  joined <- vector("list", nrow(points))
  for (chain in arrows) {
    for (k in seq_len(length(chain) - 1L)) {
      joined[[chain[k]]] <- c(joined[[chain[k]]], chain[k + 1L])
      joined[[chain[k + 1L]]] <- c(joined[[chain[k + 1L]]], chain[k])
    }
  }
  for (pass in 1:12) {
    for (layer in if (pass %% 2L == 1L) layers else rev(layers)) {
      here <- which(points$layer == layer)
      here <- here[order(points$position[here])]
      wanted <- vapply(here, function(i) {
        if (length(joined[[i]]) == 0L) x[i] else mean(x[joined[[i]]])
      }, numeric(1))
      # Keep the order the layout chose
      wanted <- cummax(wanted)
      x[here] <- spread(here, wanted)
    }
  }
  x
}

draw_process <- function(x, expand = FALSE, cex = 1, ...) {
  nodes <- plot_graph(x, expand)
  layout <- plot_layout(nodes)
  points <- layout$points
  n_layers <- max(points$layer) + 1L
  is_box <- !is.na(points$node)
  label <- sub <- character(nrow(points))
  label[is_box] <- vapply(nodes, function(n) n$label, "")
  sub[is_box] <- vapply(nodes, function(n) n$sub, "")

  grid::grid.newpage()
  legend_room <- 0.07
  grid::pushViewport(grid::viewport(
    x = 0.5, y = legend_room + (1 - legend_room) / 2,
    width = 0.96, height = (1 - legend_room) * 0.96
  ))
  on.exit(grid::popViewport())

  # Text as large as lets the widest layer, and every layer's height, fit
  width_at <- function(size) {
    w <- pmax(
      text_width(label, size, mono = TRUE), text_width(sub, 0.85 * size)
    ) + 1.6 * line_height(size) * grid_aspect()
    # Room for an arrow passing through the layer
    w[!is_box] <- 2.5 * line_height(size) * grid_aspect()
    w
  }
  gap_at <- function(size) 1.2 * line_height(size) * grid_aspect()
  needed <- function(size) {
    w <- width_at(size)
    max(tapply(w, points$layer, sum) +
          (tapply(w, points$layer, length) - 1) * gap_at(size))
  }
  size <- 1
  while (needed(size) > 1 && size > 0.3) size <- size * 0.95
  layer_height <- 1 / n_layers
  size <- size * min(1, 0.48 * layer_height / (2.9 * line_height(size)))
  size <- size * cex
  width <- width_at(size)
  height <- 2.9 * line_height(size)
  gap <- gap_at(size)

  px <- place_points(points, layout$arrows, width, gap)
  py <- 1 - (points$layer + 0.5) * layer_height

  # Arrows first, so that boxes sit on top of them. Each arrives at its own
  # place along the top of its box, in the order its sources lie.
  arrives <- split(seq_along(layout$arrows),
                   vapply(layout$arrows, function(chain) chain[length(chain)], 1L))
  entry <- numeric(length(layout$arrows))
  for (into in arrives) {
    target <- layout$arrows[[into[1L]]]
    target <- target[length(target)]
    from_x <- vapply(layout$arrows[into], function(chain) {
      px[chain[length(chain) - 1L]]
    }, numeric(1))
    slots <- (rank(from_x, ties.method = "first") - (length(into) + 1) / 2) /
      (length(into) + 1)
    entry[into] <- px[target] + slots * width[target] * 0.8
  }
  ink <- "#5E5E5E"
  for (a in seq_along(layout$arrows)) {
    chain <- layout$arrows[[a]]
    k <- length(chain)
    xs <- px[chain]
    xs[k] <- entry[a]
    ys <- py[chain]
    ys[1L] <- ys[1L] - height / 2
    ys[k] <- ys[k] + height / 2
    # A smooth curve across each gap between layers, leaving and arriving
    # vertically, and a straight run down through any layer passed on the way
    pen <- grid::gpar(col = ink, lwd = 1.1, fill = ink)
    head <- grid::arrow(
      length = grid::unit(0.09, "inches"), type = "closed", angle = 22
    )
    from_x <- xs[1L]
    from_y <- ys[1L]
    for (step in seq_len(k - 1L)) {
      final <- step == k - 1L
      to_x <- xs[step + 1L]
      to_y <- if (final) ys[k] else ys[step + 1L] + height / 2
      mid <- (from_y + to_y) / 2
      grid::grid.bezier(
        c(from_x, from_x, to_x, to_x), c(from_y, mid, mid, to_y),
        gp = pen, arrow = if (final) head
      )
      if (!final) {
        grid::grid.lines(
          c(to_x, to_x), c(to_y, to_y - height), gp = pen
        )
        from_x <- to_x
        from_y <- to_y - height
      }
    }
  }
  for (i in which(is_box)) {
    node <- nodes[[points$node[i]]]
    colour <- plot_colours[[node$kind]]
    grid::grid.roundrect(
      px[i], py[i], width[i], height,
      r = grid::unit(0.22, "snpc"),
      gp = grid::gpar(
        fill = colour$fill, col = colour$line,
        lwd = if (node$predictable) 3 else 1
      )
    )
    grid::grid.text(
      node$label, px[i], py[i] + height * 0.19,
      gp = grid::gpar(cex = size, fontfamily = "mono", fontface = "bold",
                      col = colour$text)
    )
    grid::grid.text(
      node$sub, px[i], py[i] - height * 0.21,
      gp = grid::gpar(cex = 0.85 * size, col = colour$line)
    )
  }

  # Legend, in the room left below the diagram
  grid::popViewport()
  on.exit()
  kinds <- c(data = "Data and lag", accumulate = "Accumulates",
             combine = "Combines", decide = "Stops or decides")
  entries <- c(kinds, predictable = "Predictable")
  at <- seq(0.14, 0.86, length.out = length(entries))
  for (e in seq_along(entries)) {
    kind <- names(entries)[e]
    colour <- if (kind == "predictable") {
      list(fill = "white", line = "#2C2C2C")
    } else {
      plot_colours[[kind]]
    }
    grid::grid.roundrect(
      at[e] - 0.065, legend_room / 2, 0.022, 0.026,
      r = grid::unit(0.25, "snpc"),
      gp = grid::gpar(fill = colour$fill, col = colour$line,
                      lwd = if (kind == "predictable") 3 else 1)
    )
    grid::grid.text(
      entries[[e]], at[e] - 0.048, legend_room / 2, just = "left",
      gp = grid::gpar(cex = 0.75, col = "#2C2C2C")
    )
  }
  invisible(x)
}

# Height over width of the drawing area, to turn a height into a width.
grid_aspect <- function() {
  wide <- grid::convertWidth(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  tall <- grid::convertHeight(grid::unit(1, "npc"), "inches", valueOnly = TRUE)
  tall / wide
}

#' @rdname plot.process
S7::method(plot, process) <- function(x, expand = FALSE, cex = 1, ...) {
  draw_process(x, expand = expand, cex = cex)
}

#' @rdname plot.process
S7::method(plot, sequential_test) <- function(x, expand = FALSE, cex = 1, ...) {
  draw_process(x, expand = expand, cex = cex)
}

#' @rdname plot.process
#' @usage as_mermaid(x, expand = FALSE)
#' @export
as_mermaid <- function(x, expand = FALSE) {
  if (!S7::S7_inherits(x, process) && !S7::S7_inherits(x, sequential_test)) {
    stop("`x` must be a process or a sequential_test().", call. = FALSE)
  }
  nodes <- plot_graph(x, expand)
  quote_text <- function(text) gsub("\"", "#quot;", text, fixed = TRUE)
  boxes <- vapply(seq_along(nodes), function(i) {
    node <- nodes[[i]]
    sprintf(
      "  n%d[\"<b>%s</b><br/>%s\"]:::%s%s",
      i, quote_text(node$label), quote_text(node$sub), node$kind,
      if (node$predictable) "Predictable" else ""
    )
  }, "")
  links <- unlist(lapply(seq_along(nodes), function(i) {
    sprintf("  n%d --> n%d", nodes[[i]]$inputs, i)
  }))
  classes <- unlist(lapply(names(plot_colours), function(kind) {
    colour <- plot_colours[[kind]]
    style <- sprintf("fill:%s,stroke:%s,color:%s", colour$fill, colour$line,
                     colour$text)
    c(
      sprintf("  classDef %s %s,stroke-width:1px", kind, style),
      sprintf("  classDef %sPredictable %s,stroke-width:3px", kind, style)
    )
  }))
  # Data first, as in the drawing
  out <- paste(c("flowchart TD", rev(boxes), rev(links), classes),
               collapse = "\n")
  structure(out, class = "seqan_mermaid")
}

#' @export
print.seqan_mermaid <- function(x, ...) {
  cat(unclass(x), "\n", sep = "")
  invisible(x)
}
