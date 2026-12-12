test_that("seqan does not mask stats::update", {
  expect_false("update" %in% getNamespaceExports("seqan"))

  fit <- lm(dist ~ speed, data = cars)
  refit <- update(fit, . ~ 1)
  expect_equal(length(coef(refit)), 1)
})

test_that("update returns the process invisibly", {
  n_seen <- counter()
  expect_invisible(update(n_seen, new_x = 1:2))
  expect_identical(update(n_seen, new_x = 1:2), n_seen)
})
