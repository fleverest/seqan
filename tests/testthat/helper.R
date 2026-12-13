# The level-alpha test of an e-process: reject when it reaches 1 / alpha
level <- function(ep, alpha = 0.05) {
  sequential_test(ep, reject = above(1 / alpha))
}
