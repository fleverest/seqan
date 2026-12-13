# Get a stopping time

The observation at which a
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
reached its decision, at which a
[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
process stopped, or at which a
[stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md)
first fires on a process.

## Usage

``` r
stopping_time(x, ...)
```

## Arguments

- x:

  A
  [`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md),
  a
  [`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
  process or a
  [stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md)

- ...:

  For a stopping rule, the
  [process](https://fleverest.github.io/seqan/reference/process.md) to
  apply it to: `stopping_time(tau, process)`. Nothing otherwise.

## Value

Integer giving the number of observations processed at the stopping
time, or `NA` if it has not been reached yet

## Examples

``` r
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
ep <- product_process(lr)
set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))

stopping_time(above(20), ep)
#> [1] 32
stopping_time(sequential_test(ep, reject = above(20)))
#> [1] 32
stopping_time(stopped(ep, stopping_time = above(20)))
#> [1] 32
```
