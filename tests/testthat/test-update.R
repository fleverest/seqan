test_that("seqan does not mask stats::update", {
  expect_false("update" %in% getNamespaceExports("seqan"))

  fit <- lm(dist ~ speed, data = cars)
  refit <- update(fit, . ~ 1)
  expect_equal(length(coef(refit)), 1)
})

test_that("update returns the stat invisibly", {
  counter <- Counter()
  expect_invisible(update(counter, new_x = 1:2))
  expect_identical(update(counter, new_x = 1:2), counter)
})
