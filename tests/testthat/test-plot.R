with_device <- function(code) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  force(code)
}

test_that("plot() draws a process and returns it invisibly", {
  x <- observations()
  total <- running_sum(x)
  update(total, new_x = c(1, 2, 3))
  with_device({
    expect_invisible(out <- plot(total))
    expect_identical(out, total)
    # The horizontal axis runs past observations 1 to 3 on both sides
    usr <- graphics::par("usr")
    expect_true(usr[1] < 1 && usr[2] > 3)
  })
})

test_that("plot() of a test keeps its thresholds in view", {
  x <- observations()
  test <- sequential_test(
    running_sum(x), reject = above(100), accept = below(-50)
  )
  update(test, new_x = c(1, 2, 3))
  with_device({
    expect_invisible(plot(test))
    limits <- graphics::par("usr")[3:4]
    expect_lte(limits[1], -50)
    expect_gte(limits[2], 100)
  })
})

test_that("further arguments reach the plot", {
  x <- observations()
  test <- sequential_test(
    product_process(combine(function(x) 1 + x, x)), reject = above(20)
  )
  update(test, new_x = c(1, 0, 1))
  with_device({
    plot(test, log = "y", ylim = c(0.5, 40), col = "blue")
    expect_true(graphics::par("ylog"))
    expect_equal(10^graphics::par("usr")[3:4], c(0.5, 40), tolerance = 0.2)
  })
})

test_that("rules record the thresholds a plot can show", {
  expect_identical(above(20)@thresholds, 20)
  expect_identical(below(0.05)@thresholds, 0.05)
  expect_equal(above(log(20), log = TRUE)@thresholds, 20)
  expect_identical((above(20) | below(0.05))@thresholds, c(20, 0.05))
  expect_identical((above(20) & below(0.05))@thresholds, c(20, 0.05))
  expect_identical(after(5)@thresholds, numeric())
  expect_identical(stopping_rule(function(path) FALSE)@thresholds, numeric())
})

test_that("plot() refuses what it cannot draw", {
  expect_error(plot(running_sum(observations())), "no observations yet")
  rows <- observations()
  update(rows, new_x = data.frame(a = 1:2, b = 3:4))
  expect_error(plot(rows), "single numbers")
})
