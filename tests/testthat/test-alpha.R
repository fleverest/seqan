# Reference p-values from SHANGRLA's own NonnegMean.alpha_mart() with
# NonnegMean.shrink_trunc (github.com/pbstark/SHANGRLA at commit efd3293),
# run on the draws stored alongside them. See fixtures/shangrla-alpha.csv.
shangrla <- utils::read.csv(test_path("fixtures", "shangrla-alpha.csv"))

# The arguments each case was run with there, in seqan's names
shangrla_cases <- list(
  binary       = list(N = 1000, mu = 0.5, eta0 = 0.56),
  three_valued = list(N = 600,  mu = 0.5, eta0 = 0.58),
  towards_u    = list(N = 600,  mu = 0.5, eta0 = 0.58, f = 0.1),
  weak_prior   = list(N = 1000, mu = 0.5, eta0 = 0.7, d = 10, c = 0.02),
  replacement  = list(N = Inf,  mu = 0.5, eta0 = 0.6),
  other_null   = list(N = 1000, mu = 0.4, eta0 = 0.45),
  near_null    = list(N = 1000, mu = 0.5, eta0 = 0.51)
)

test_that("alpha_mart() reproduces SHANGRLA's p-values", {
  expect_setequal(unique(shangrla$case), names(shangrla_cases))
  for (case in names(shangrla_cases)) {
    reference <- shangrla[shangrla$case == case, ]
    mart <- do.call(alpha_mart, shangrla_cases[[case]])
    # In two instalments, as data would arrive
    half <- nrow(reference) %/% 2
    update(mart, new_x = reference$x[seq_len(half)])
    update(mart, new_x = reference$x[-seq_len(half)])

    # SHANGRLA reports min(1, 1 / M_t) after each draw
    expect_equal(
      pmin(1, 1 / value(mart, Inf)), reference$p,
      tolerance = 1e-9, info = case
    )
  }
})

test_that("p_value() is one over the running maximum, capped at 1", {
  ep <- product_process(function(x) x)
  p <- p_value(ep)
  expect_identical(value(p), 1)
  update(ep, new_x = c(0.5, 4, 0.5, 10, 0.1))
  expect_equal(value(ep, Inf), c(0.5, 2, 1, 10, 1))
  expect_equal(value(p, Inf), c(1, 0.5, 0.5, 0.1, 0.1))
  expect_identical(
    stopping_time(below(0.1), p), stopping_time(above(10), ep)
  )
  expect_error(p_value(1), "must be a process")
})

test_that("p_value() of ALPHA matches SHANGRLA's overall p-value", {
  reference <- shangrla[shangrla$case == "binary", ]
  mart <- do.call(alpha_mart, shangrla_cases$binary)
  p <- p_value(mart)
  for (chunk in split(reference$x, rep(1:8, each = 50))) {
    update(mart, new_x = chunk)
  }
  # Their overall p-value is the smallest of the history
  expect_equal(value(p), min(reference$p), tolerance = 1e-9)
  expect_equal(value(p, Inf), cummin(reference$p), tolerance = 1e-9)
})

test_that("shrink_trunc() shrinks towards eta0, then truncates", {
  # No draws yet: the starting guess
  expect_equal(shrink_trunc(0, 0, NaN, m = 0.5, eta0 = 0.6), 0.6)
  # Many draws at 1: pulled up, but never to u
  high <- shrink_trunc(1000, 1000, 0, m = 0.4, eta0 = 0.6)
  expect_gt(high, 0.9)
  expect_lt(high, 1)
  # A run of zeros: never below m
  low <- shrink_trunc(0, 50, 0, m = 0.55, eta0 = 0.6)
  expect_gt(low, 0.55)
  # Vectorised over draws
  expect_length(
    shrink_trunc(c(0, 1, 1), 0:2, c(NaN, 0, 0.25), m = rep(0.5, 3), eta0 = 0.6),
    3
  )
})

test_that("alpha_mart() takes scores from another process and a custom estimator", {
  ballots <- observations()
  scores <- combine(\(b) (1 + (b == 1) - (b == 2)) / 2, ballots)
  fixed <- function(total, seen, var, m, eta, mu, u) {
    pmin(pmax(rep(eta, length(m)), m + 1e-6), u - 1e-6)
  }
  mart <- alpha_mart(scores, N = 200, estim_mean = fixed, eta = 0.6)
  set.seed(4)
  drawn <- sample(rep(1:3, c(100, 60, 40)))[1:80]
  update(mart, new_x = drawn)

  x <- (1 + (drawn == 1) - (drawn == 2)) / 2
  m <- (200 * 0.5 - cumsum(c(0, x[-80]))) / (200 - 0:79)
  expect_equal(
    value(mart, Inf),
    cumprod(x / m * (0.6 - m) / (1 - m) + (1 - 0.6) / (1 - m))
  )
  expect_true(predictable(mart@factor@inputs[[3]]))
})

test_that("alpha_mart() checks its arguments", {
  expect_error(alpha_mart(1), "must be a process")
  expect_error(alpha_mart(N = 0), "pop_size")
  expect_error(alpha_mart(u = -1), "positive")
  expect_error(alpha_mart(estim_mean = 1), "must be a function")
})
