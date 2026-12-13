# A process as it stood before each observation

`lag(x)` is the process `x` one observation behind: its value after each
observation is the value `x` had before it. Its first value is the
starting value of `x`. With `k`, it is `k` observations behind, as
`lag(x, k = 2)`. In the notation of
[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md),
`B <- lag(A, k)` is \$\$B_t = A\_{t-k}\$\$ where \\A\_{t-k}\\ is the
starting value \\A_0\\ while \\t \le k\\. Some processes have no
starting value (a running mean, or the observations themselves), and
their lag then begins with `NA` or `NaN`. `default` gives the value to
use in place of \\A_0\\.

`lagged()` is the same thing as an ordinary function, for use where
another package's `lag()` is in the way.

This is what makes a quantity usable in a test. A bet on the next
observation may depend on anything seen before it, but not on the
observation itself: `lag(running_mean(x))` is the mean of the
observations *before* the current one, and so is a fair thing to base
that bet on.

## Usage

``` r
lagged(x, k = 1L, default = NULL)
```

## Arguments

- x:

  A [process](https://fleverest.github.io/seqan/reference/process.md).

- k:

  How many observations to lag by.

- default:

  The value to use before `x` has any: a single value, or `NULL` for the
  starting value of `x`.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Details

`lag()` here is a method for the
[`stats::lag()`](https://rdrr.io/r/stats/lag.html) generic, so that
seqan does not mask it. If dplyr is attached, its own `lag()` takes
precedence: use `lagged()`, or call
[`stats::lag()`](https://rdrr.io/r/stats/lag.html) explicitly.

## See also

[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
and
[`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
the other operations for building processes.

## Examples

``` r
x <- observations()
total <- running_sum(x)
update(x, new_x = c(1, 0, 1, 1))

value(total, Inf)
#> [1] 1 1 2 3
value(lag(total), Inf)
#> [1] 0 1 1 2
value(lag(total, k = 2), Inf)
#> [1] 0 0 1 1

# A running mean has no value before any data
average <- running_mean(x)
value(lag(average), Inf)
#> [1]       NaN 1.0000000 0.5000000 0.6666667
value(lag(average, default = 0.5), Inf)
#> [1] 0.5000000 1.0000000 0.5000000 0.6666667
value(lagged(average, default = 0.5), Inf)
#> [1] 0.5000000 1.0000000 0.5000000 0.6666667
```
