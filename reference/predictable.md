# Is a process predictable?

A process \\A\\ is predictable when \\A_t\\ depends only on the earlier
observations \\X_1, \dots, X\_{t-1}\\, and not on \\X_t\\: its value at
each observation is known before that observation is seen. Anything a
bet on the next observation uses, other than the observation itself,
must be predictable.

`predictable()` works this out from how a process was built:

- [`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)
  of any process is predictable.

- [`counter()`](https://fleverest.github.io/seqan/reference/counter.md)
  is predictable, because it does not depend on the data.

- [`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
  and any process that is fed data directly, is not. Nor is a
  [`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
  process, which scores what it is given with a function.

- [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
  [`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
  the running summaries,
  [`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md),
  [`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md),
  [`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md),
  [`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  and
  [`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  are predictable when every process they are built from is.

## Usage

``` r
predictable(process, ...)
```

## Arguments

- process:

  A [process](https://fleverest.github.io/seqan/reference/process.md).

- ...:

  Unused.

## Value

`TRUE` or `FALSE`.

## Details

`TRUE` means the process is predictable by construction. `FALSE` means
only that this could not be shown: a process may be predictable for
reasons the structure does not reveal.

The check looks at processes, not inside functions. It takes a function
given to
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
or
[`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
to use only the values it is handed. A function that reads the data from
elsewhere, or one used with `vectorised = TRUE` that makes a value
depend on later ones (`rev`, say), is not predictable whatever this
says.

A factor is never predictable, since it depends on the current
observation. Check the quantities that go into it, not the factor
itself.

## Examples

``` r
x <- observations()
predictable(x)
#> [1] FALSE
predictable(running_mean(x))
#> [1] FALSE
predictable(lag(running_mean(x)))
#> [1] TRUE

# A guess at the mean built from lagged summaries is predictable
guess <- combine(
  \(total, seen) (1 + total) / (2 + seen),
  lag(running_sum(x)), lag(counter(x))
)
predictable(guess)
#> [1] TRUE

# The bet made from it is not: it also uses the observation
bet <- combine(\(x, p) ifelse(x == 1, p, 1 - p) / 0.5, x, guess)
predictable(bet)
#> [1] FALSE
```
