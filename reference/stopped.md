# Stop a process at a stopping time

The process that follows `process` up to a stopping time and stays at
the value it had there from then on.
`B <- stopped(A, stopping_time = tau)` is \$\$B_t = A\_{t \wedge
\tau}\$\$

## Usage

``` r
stopped(process, stopping_time)
```

## Arguments

- process:

  A [process](https://fleverest.github.io/seqan/reference/process.md)

- stopping_time:

  A
  [stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md)
  giving the stopping time, such as `above(20)`

## Value

A process.

## Details

A stopped e-process is still an e-process, whatever the stopping time.
This is what lets stopped e-processes be combined: for instance, the
minimum of several e-processes each stopped when it first reaches
`1 / alpha` (see
[`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md))
reaches `1 / alpha` once every one of them has done so at some point,
not only when all are above it at once.

The stopped process is a view of `process`, not a copy. Updating either
one updates both, and the original keeps moving after the stopping time.
[`n_obs()`](https://fleverest.github.io/seqan/reference/n_obs.md) counts
every observation, including those after the stopping time. Arguments
such as `log = TRUE` are understood by
[`value()`](https://fleverest.github.io/seqan/reference/value.md)
whenever they are by `process`.
[`stopping_time()`](https://fleverest.github.io/seqan/reference/stopping_time.md)
of a stopped process is the observation at which it stopped, or `NA` if
it has not yet.

## Examples

``` r
# H0: a coin is fair, against heads having probability 0.7
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
ep <- product_process(lr)
frozen <- stopped(ep, stopping_time = above(20))

set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))

stopping_time(frozen)
#> [1] 32
value(ep)      # still moving
#> [1] 2576597
value(frozen)  # the value at the stopping time
#> [1] 23.13695
```
