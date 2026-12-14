test_that("as_mermaid() gives one box per process and one arrow per input", {
  x <- observations()
  total <- running_sum(x)
  bet <- combine(function(x, s) 1 + x * s, x, lag(total))
  out <- as_mermaid(product_process(bet))

  expect_s3_class(out, "seqan_mermaid")
  lines <- strsplit(unclass(out), "\n", fixed = TRUE)[[1]]
  expect_identical(lines[1], "graph TD")
  # observations, running_sum, lag, combine, product_process
  expect_length(grep("^  n[0-9]+\\[", lines), 5L)
  # x -> sum, sum -> lag, x -> combine, lag -> combine, combine -> product
  expect_length(grep("-->", lines, fixed = TRUE), 5L)
  expect_length(grep("^  class n", lines), 5L)
})

test_that("a process used twice is drawn once", {
  x <- observations()
  out <- as_mermaid(min_process(running_sum(x), running_mean(x)))
  expect_length(gregexpr("observations()", out, fixed = TRUE)[[1]], 1L)
})

test_that("predictable processes are marked", {
  x <- observations()
  lines <- strsplit(unclass(as_mermaid(lag(running_sum(x)))), "\n")[[1]]
  box <- function(label) sub("\\[.*", "", trimws(grep(label, lines, value = TRUE)))
  class_of <- function(label) {
    sub(".* ", "", grep(paste0("class ", box(label), " "), lines, value = TRUE))
  }
  expect_identical(class_of("lag()"), "dataPredictable")
  expect_identical(class_of("running_sum()"), "accumulate")
  expect_identical(class_of("observations()"), "data")
})

test_that("functions given by name are named in the diagram", {
  stake <- function(x, p) ifelse(x == 1, 2 * p, 2 * (1 - p))
  x <- observations()
  expect_match(as_mermaid(combine(stake, x, lag(running_mean(x)))),
               "combine(stake,&nbsp;...)", fixed = TRUE)
})

test_that("ready-made constructions are one box unless expanded or alone", {
  x <- observations()
  test <- sequential_test(alpha_mart(x, N = 100, eta0 = 0.6), reject = above(20))
  count <- function(out) length(gregexpr("\\]\n", out)[[1]])

  expect_match(as_mermaid(test), "alpha_mart()", fixed = TRUE)
  expect_no_match(as_mermaid(test), "remaining_mean()", fixed = TRUE)
  expect_match(as_mermaid(test, expand = TRUE), "remaining_mean()", fixed = TRUE)
  expect_match(as_mermaid(alpha_mart(x, N = 100, eta0 = 0.6)),
               "remaining_mean()", fixed = TRUE)
  expect_gt(count(as_mermaid(test, expand = TRUE)), count(as_mermaid(test)))
})

test_that("a sequential test shows its rules", {
  x <- observations()
  out <- as_mermaid(sequential_test(running_sum(x), reject = above(3)))
  expect_match(out, "sequential_test()", fixed = TRUE)
  expect_match(out, "reject&nbsp;when", fixed = TRUE)
})

test_that("the source is plain ASCII and prints as text", {
  x <- observations()
  out <- as_mermaid(sequential_test(running_sum(x), reject = above(3)))
  expect_false(grepl("[^\\x01-\\x7F]", unclass(out), perl = TRUE))
  expect_output(print(out), "^graph TD")
})

test_that("as_mermaid() rejects other objects", {
  expect_error(as_mermaid(1), "must be a process")
})
