# Mean of the unsampled part of a finite population

A process for sampling without replacement from a population of known
size. Given the mean of the whole population, it tracks the mean of the
part that has not been sampled yet: what is left of the population
total, divided by how many members are left.
`B <- remaining_mean(A, pop_size = N, pop_mean = mu)` is \$\$B_t =
\frac{N \mu - \sum\_{i \le t} A_i}{N - t}\$\$

## Usage

``` r
remaining_mean(x = NULL, pop_size, pop_mean, stream = NULL)
```

## Arguments

- x:

  What to summarise: a
  [process](https://fleverest.github.io/seqan/reference/process.md), or
  a [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from. `NULL` (the default) to feed data directly with
  `update(process, new_x = data)`.

- pop_size:

  The number of values in the population. `Inf` for sampling with
  replacement, where what is left always has mean `pop_mean`.

- pop_mean:

  The mean of the whole population, known or hypothesised.

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from, as an alternative to giving it as `x`.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Details

The usual use is with a *hypothesised* population mean. If the null
hypothesis says the population of `pop_size` values has mean `pop_mean`,
then after each draw this process gives the mean the null implies for
the values still to be drawn, which is the null mean for the next
observation.

Before any data its value is `pop_mean`, \\B_0 = \mu\\. Once the whole
population has been sampled nothing is left, and the value is `NaN`.
Feeding it more observations than the population holds is an error.

If the observations are not really draws from a population with that
mean, the value can fall outside the range of the data, or below zero.

## Examples

``` r
# An urn of 10 balls, half of them red under the null. Draw without
# replacement, scoring a red ball as 1.
still_red <- remaining_mean(pop_size = 10, pop_mean = 0.5)
value(still_red)  # before any draw
#> [1] 0.5

update(still_red, new_x = c(1, 1, 0, 1))
value(still_red, Inf)  # share of red among the balls left, under the null
#> [1] 0.4444444 0.3750000 0.4285714 0.3333333
```
