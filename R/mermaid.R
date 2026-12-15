#' @include base_classes.R algebra.R summaries.R product_process.R batched.R
#' @include stopped.R sequential_test.R
NULL

#' A diagram of how a process is built
#'
#' @description
#' `as_mermaid()` describes a process as a diagram of the processes it was
#' built from: the data at the top, the process itself at the bottom, and an
#' arrow from each process to the ones that use it. The result is
#' [Mermaid](https://mermaid.js.org) source, to be drawn by anything that
#' renders Mermaid.
#'
#' @details
#' Boxes are coloured by what the process does: holds data or a lagged copy
#' (grey), accumulates over observations (green), combines several processes
#' at each observation (purple), or stops and decides (amber). A process that
#' is [predictable()] has a heavy outline, so it is easy to see that
#' everything a bet uses, apart from the observation itself, comes from the
#' past.
#'
#' A ready-made construction such as [alpha_mart()] is drawn as a single box
#' when it is part of something larger. `expand = TRUE` draws its insides too.
#'
#' The source uses only long-standing Mermaid syntax, so that older renderers
#' such as `DiagrammeR::mermaid()` can draw it as well as current ones.
#'
#' @section Showing the diagram:
#' Printing the result shows the source, which can be pasted into anything
#' that renders Mermaid, such as a GitHub comment or a Quarto `{mermaid}`
#' cell. To write it to a file, use `writeLines(as_mermaid(x), "x.mmd")`.
#'
#' In an R Markdown HTML document, load Mermaid once and put the source in a
#' `<pre class="mermaid">` element from a chunk with `results = "asis"`; this
#' is how `vignette("building-test-processes")` does it.
#'
#' @param x A [process] or a [sequential_test()].
#' @param expand Whether to draw the insides of ready-made constructions.
#' @return The diagram source as a single string of class `seqan_mermaid`,
#'   which prints as text.
#'
#' @examples
#' flip <- observations()
#' p_hat <- (1 + running_sum(flip)) / (2 + counter(flip))
#' stake <- function(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p))
#' test <- sequential_test(
#'   product_process(combine(stake, flip, lag(p_hat))), reject = above(20)
#' )
#' as_mermaid(test)
#'
#' @export
as_mermaid <- function(x, expand = FALSE) {
  if (!S7::S7_inherits(x, process) && !S7::S7_inherits(x, sequential_test)) {
    stop("`x` must be a process or a sequential_test().", call. = FALSE)
  }
  nodes <- diagram_graph(x, expand)
  # Mermaid's own escape for what would end a label, and no-break spaces so
  # that a line of a label is never wrapped
  plain <- function(text) {
    text <- gsub("\"", "#quot;", text, fixed = TRUE)
    gsub(" ", "&nbsp;", text, fixed = TRUE)
  }
  boxes <- vapply(seq_along(nodes), function(i) {
    node <- nodes[[i]]
    sprintf("  n%d[\"<b>%s</b><br/>%s\"]", i, plain(node$label),
            plain(node$sub))
  }, "")
  links <- unlist(lapply(seq_along(nodes), function(i) {
    sprintf("  n%d --> n%d", nodes[[i]]$inputs, i)
  }))
  styles <- unlist(lapply(names(diagram_colours), function(kind) {
    colour <- diagram_colours[[kind]]
    style <- sprintf("fill:%s,stroke:%s,color:%s", colour$fill, colour$line,
                     colour$text)
    c(
      sprintf("  classDef %s %s,stroke-width:1px", kind, style),
      sprintf("  classDef %sPredictable %s,stroke-width:3px", kind, style)
    )
  }))
  classes <- vapply(seq_along(nodes), function(i) {
    node <- nodes[[i]]
    sprintf("  class n%d %s%s", i, node$kind,
            if (node$predictable) "Predictable" else "")
  }, "")
  # Data first, so that it is drawn at the top
  out <- paste(c("graph TD", rev(boxes), rev(links), styles, rev(classes)),
               collapse = "\n")
  structure(out, class = "seqan_mermaid")
}

# An S3 method registered on base's print by name. S7 leaves an object called
# `print` in this namespace for its own methods, so a plain S3method(print, ...)
# would be registered against that and never found.
#' @exportS3Method base::print
print.seqan_mermaid <- function(x, ...) {
  cat(unclass(x), "\n", sep = "")
  invisible(x)
}

diagram_colours <- list(
  data       = list(fill = "#EFEFEF", line = "#5E5E5E", text = "#2C2C2C"),
  accumulate = list(fill = "#E1F5EE", line = "#0F6E56", text = "#085041"),
  combine    = list(fill = "#EEEDFE", line = "#534AB7", text = "#3C3489"),
  decide     = list(fill = "#FBEEDC", line = "#A8641B", text = "#6E400E")
)

# How one process is drawn: its label, a line of explanation, its kind, and
# the processes drawn above it.
diagram_node <- function(x, expand, root) {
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
    return(node("mean_process()", "the mean at each observation",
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
diagram_graph <- function(x, expand) {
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
    found <- diagram_node(x, expand, root)
    found$predictable <- S7::S7_inherits(x, process) && predictable(x)
    found$inputs <- vapply(found$inputs, visit, integer(1))
    nodes[[index]] <<- found
    index
  }
  visit(x, root = TRUE)
  nodes
}
