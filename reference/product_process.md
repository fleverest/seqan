# Product process

The running product of a process of factors. `M <- product_process(A)`
is \$\$M_0 = 1, \quad M_t = \prod\_{i \le t} A_i\$\$

Its main use is as an e-process. When every factor is an e-variable
given what came before it, the product is an e-process (a test
supermartingale). By Ville's inequality, rejecting the null hypothesis
the first time it reaches `1 / alpha` then has Type I error at most
`alpha`, however long sampling continues:
`sequential_test(ep, reject = above(1 / alpha))`.

## Usage

``` r
product_process(factor, stream = NULL)
```

## Arguments

- factor:

  A [process](https://fleverest.github.io/seqan/reference/process.md)
  whose value after each observation is the factor for that observation.
  Or, as a shorthand, a function mapping records to their factors, one
  per record, or a
  [`batch()`](https://fleverest.github.io/seqan/reference/batch.md); see
  Details.

- stream:

  With a function or
  [`batch()`](https://fleverest.github.io/seqan/reference/batch.md) as
  `factor`: optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from; `NULL` to feed data directly with
  `update(ep, new_x = data)`.

## Details

seqan only computes the product. It cannot check that the factors it is
given are e-variables, so whether a product process is an e-process, and
whether a test built on it has the guarantee above, is up to you.

The factors can come from any process:

- a
  [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  of other processes, when each factor is a formula in quantities that
  are cheap to keep up to date, such as a running mean of the earlier
  observations.
  [`vignette("building-test-processes")`](https://fleverest.github.io/seqan/articles/building-test-processes.md)
  builds the ALPHA martingale this way.

- a
  [`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
  process, when a factor needs a whole batch of observations, or is
  chosen from what came before by a `conditional` function.

As a shorthand, `factor` may be a function giving one factor per record,
or a [`batch()`](https://fleverest.github.io/seqan/reference/batch.md).
`product_process(f)` is then
`product_process(batched(observations(), f))`: the factor is applied to
the data directly, \$\$M_t = \prod\_{i \le t} f(X_i)\$\$ and `stream`
says where the data are fetched from.

Factors must be non-negative. The product is accumulated on the log
scale, and a
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
process hands over the logs of its factors directly, so nothing is lost
for factors too large or small to represent.

A product process knows nothing about tests or error rates, and never
stops: it can always be given more data.
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
passes the data to the observations underneath the factor process. The
first infinite value the product takes is absorbing, so an infinite
factor (for an e-variable, an outcome that is impossible under the null)
makes the product infinite from then on, and a zero factor makes it zero
from then on.

[`value()`](https://fleverest.github.io/seqan/reference/value.md)
returns the product; use `value(ep, log = TRUE)` for its logarithm. The
product starts at 1, so that is its value before any data.
`value(ep, n)` gives the values after each of the last `n` observations,
so `value(ep, Inf)` is the whole path, which is empty before any data.

## Examples

``` r
# A fixed e-variable (i.i.d. data).
# H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable,
# so the product is an e-process, and rejecting at 1 / alpha is a level
# alpha test.
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

ep <- product_process(lr)
test <- sequential_test(ep, reject = above(1 / 0.05))
set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))
value(ep)
#> [1] 2576597
decision(test)
#> [1] "reject_H0"
stopping_time(test)
#> [1] 32

# The same, with the factor written as a process
flips <- observations()
ep <- product_process(combine(lr, flips, vectorised = TRUE))
set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))
value(ep)
#> [1] 2576597

# A factor built from other processes.
# The plug-in bet: before each flip, guess the chance of heads from the
# flips so far, and bet accordingly against a fair coin.
flips <- observations()
guess <- combine(
  \(heads, t) (heads + 1) / (t + 2),
  running_sum(flips), counter(flips)
)
bet <- combine(
  \(flip, p) ifelse(flip == 1, p, 1 - p) / 0.5,
  flips, lag(guess)
)
ep <- product_process(bet)
set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))
stopping_time(above(1 / 0.05), ep)
#> [1] 58

# A factor for a batch of observations: see batched()
heads_in_ten <- function(x) {
  dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
}
ep <- product_process(batched(observations(), heads_in_ten, size = 10))
set.seed(1)
update(ep, new_x = rbinom(25, 1, 0.7))
round(value(ep, Inf), 3)
#>  [1] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 2.277 2.277 2.277
#> [13] 2.277 2.277 2.277 2.277 2.277 2.277 2.277 2.222 2.222 2.222 2.222 2.222
#> [25] 2.222
```
