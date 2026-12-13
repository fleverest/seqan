# `from` must be a single positive index.
check_from <- function(from) {
  if (length(from) != 1L || is.na(from) || from < 1L) {
    stop(sprintf("'from' must be a positive index, got %s", format(from)))
  }
  invisible(from)
}

# `n` must be a single positive count.
check_n <- function(n) {
  if (length(n) != 1L || is.na(n) || n < 1L) {
    stop(sprintf("'n' must be positive, got %s", format(n)))
  }
  invisible(n)
}


#' Source data from a vector or table in an environment.
#'
#' @description
#' The data are looked up afresh on every access, so records appended after
#' the source was created are seen by the source.
#'
#' A record is one element of a vector, or one row of a matrix or data frame.
#'
#' @param x The data: a variable (`x`), its name as a string (`"x"`), or an
#'   expression (`my_list$data`), evaluating to a vector, or to a matrix or
#'   data frame with one record per row.
#' @param env The environment in which `x` is evaluated. Enclosing
#'   environments are searched too.
#' @return A vector_source object.
#'
#' @examples
#'
#' x <- c(1, 2, 3, 4, 5)
#' src <- vector_source(x)
#'
#' # Returns c(1, 2, 3)
#' get_n(src, from = 1, n = 3)
#' # Returns c(4, 5)
#' get_rest(src, from = 4)
#'
#' # The rows of a matrix are its records
#' counts <- rbind(c(3, 1), c(2, 2), c(0, 4))
#' rows <- vector_source(counts)
#' get_length(rows)
#' get_n(rows, from = 2, n = 1)
#'
#' @export
vector_source <- S7::new_class("vector_source",
  parent = data_source,
  properties = list(
    expr = S7::class_language,
    env = S7::class_environment
  ),
  constructor = function(x, env = parent.frame()) {
    force(env)
    expr <- substitute(x)
    if (is.character(expr)) {
      # A variable name given as a string: vector_source("our_data")
      expr <- as.name(expr)
    }
    if (!is.language(expr)) {
      stop("`x` must be a variable or an expression, not a literal value.")
    }
    label <- paste(deparse(expr), collapse = " ")

    data <- tryCatch(
      eval(expr, env),
      error = function(e) {
        stop(
          sprintf(
            "Could not evaluate '%s' in the specified environment: %s",
            label, conditionMessage(e)
          ),
          call. = FALSE
        )
      }
    )
    if (!is.atomic(data) && !is.list(data)) {
      stop(sprintf("'%s' is not a vector", label), call. = FALSE)
    }

    S7::new_object(
      S7::S7_object(),
      description = sprintf("Vector '%s'", label),
      expr = expr,
      env = env
    )
  }
)

# The current contents of the vector behind a vector_source.
vector_data <- function(source) {
  eval(source@expr, source@env)
}

S7::method(get_n, vector_source) <- function(source, from, n, ...) {
  check_from(from)
  check_n(n)
  data <- vector_data(source)
  # Don't go past the end; no records, but of the same type and shape as the
  # data, if `from` is already past it
  to <- min(from + n - 1, n_records(data))
  take_records(data, if (from > to) integer(0) else from:to)
}

S7::method(get_rest, vector_source) <- function(source, from, ...) {
  check_from(from)
  data <- vector_data(source)
  # No records, but of the same type and shape as the data, once `from` is
  # past the end
  n_total <- n_records(data)
  take_records(data, if (from > n_total) integer(0) else from:n_total)
}

S7::method(get_length, vector_source) <- function(source, ...) {
  n_records(vector_data(source))
}


#' Source lines of data from a text file
#'
#' @description
#' Reads numeric data from a text file, one value per line. Only the lines
#' requested are parsed, rather than the entire file each time. A blank or
#' non-numeric line is read as `NA`.
#'
#' @param filepath Character path to the file
#'
#' @export
text_file_source <- S7::new_class("text_file_source",
  parent = data_source,
  properties = list(
    filepath = S7::class_character
  ),
  constructor = function(filepath) {
    # Validate file exists
    if (!file.exists(filepath)) {
      stop(sprintf("File does not exist: %s", filepath))
    }

    S7::new_object(
      S7::S7_object(),
      description = sprintf("File '%s'", basename(filepath)),
      filepath = filepath
    )
  }
)

# Read lines `from`, `from + 1`, ... of a file as numbers, one per line;
# `n_lines = -1` reads to the end. `numeric(0)` when `from` is past the end.
read_numeric_lines <- function(filepath, from, n_lines = -1L) {
  lines <- scan(
    filepath,
    what = character(),
    sep = "\n",
    skip = from - 1L,
    nlines = n_lines,
    blank.lines.skip = FALSE,
    quiet = TRUE
  )
  suppressWarnings(as.numeric(lines))
}

# Count the lines of a file by scanning it for newlines one chunk at a time, so
# memory use doesn't grow with the file. A final line with no trailing newline
# still counts.
count_lines <- function(filepath, chunk_size = 2^20) {
  con <- file(filepath, "rb")
  on.exit(close(con))

  newline <- as.raw(10L)
  n_lines <- 0
  last_byte <- newline
  repeat {
    chunk <- readBin(con, what = "raw", n = chunk_size)
    if (length(chunk) == 0L) {
      break
    }
    n_lines <- n_lines + sum(chunk == newline)
    last_byte <- chunk[length(chunk)]
  }
  n_lines + (last_byte != newline)
}

S7::method(get_length, text_file_source) <- function(source, ...) {
  count_lines(source@filepath)
}

S7::method(get_n, text_file_source) <- function(source, from, n, ...) {
  check_from(from)
  check_n(n)
  read_numeric_lines(source@filepath, from, n_lines = n)
}

S7::method(get_rest, text_file_source) <- function(source, from, ...) {
  check_from(from)
  read_numeric_lines(source@filepath, from)
}
