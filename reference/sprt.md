# Sequential Probability Ratio Test (SPRT)

Wald's Sequential Probability Ratio Test for testing between two simple
hypotheses. The test continues until there is enough evidence to accept
one hypothesis or the other.

## Usage

``` r
sprt(log_likelihood_ratio_fn, alpha = 0.05, beta = 0.05, stream = NULL)
```

## Arguments

- log_likelihood_ratio_fn:

  Function that computes log(f1(x)/f0(x)) for each record of a batch. It
  is called once per batch, so it must be vectorised: given n records it
  returns n values.

- alpha:

  Nominal Type I error rate (probability of rejecting H0 when true)

- beta:

  Nominal Type II error rate (probability of accepting H0 when H1 is
  true)

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from; `NULL` to feed data directly with
  `update(test, new_x = data)`

## Value

A
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md).

## Details

The SPRT tests \\H_0: \theta = \theta_0\\ vs \\H_1: \theta = \theta_1\\
by following the likelihood ratio \$\$M_t = \prod\_{i \le t}
\frac{f_1(X_i)}{f_0(X_i)}\$\$

where \\f_0\\ and \\f_1\\ are the likelihood functions under \\H_0\\ and
\\H_1\\, and \\M_0 = 1\\.

Decision rules:

- If \\M_t \ge b\\, reject H0 (accept H1)

- If \\M_t \le a\\, accept H0 (reject H1)

- Otherwise, continue sampling

Where \$\$a = \frac{\beta}{1 - \alpha}, \quad b = \frac{1 -
\beta}{\alpha}\$\$ for Type I error \\\alpha\\ and Type II error
\\\beta\\.

`sprt()` is a shorthand. It returns the
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
that watches the
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
of the likelihood ratios, with `reject = above(log(b), log = TRUE)` and
`accept = below(log(a), log = TRUE)`.

`value(test)` is the likelihood ratio, and `value(test, log = TRUE)` the
log-likelihood ratio.

## Examples

``` r
# Test if coin is fair (p=0.5) vs biased (p=0.7)
# For Bernoulli data, LLR = log((p1/p0)^x * ((1-p1)/(1-p0))^(1-x))
llr_fn <- function(x) {
  p0 <- 0.5
  p1 <- 0.7
  x * log(p1/p0) + (1-x) * log((1-p1)/(1-p0))
}

test <- sprt(log_likelihood_ratio_fn = llr_fn, alpha = 0.05, beta = 0.05)

# Simulate data and test
set.seed(123)
data <- rbinom(100, 1, 0.7)  # True p = 0.7
update(test, new_x = data)
value(test, log = TRUE)  # Current LLR
#> [1] 9.075586
decision(test)  # Check decision
#> [1] "reject_H0"
is_stopped(test)  # Check if decision made
#> [1] TRUE
stopping_time(test)  # Check when decision was made
#> [1] 45
```
