# Running sum, mean and variance

Processes that track the sum, the mean and the variance of the values
seen so far.

- `running_sum()`: the sum of the values so far. `S <- running_sum(A)`
  is \$\$S_t = \sum\_{i \le t} A_i\$\$

- `running_mean()`: their mean. `B <- running_mean(A)` is \$\$B_t =
  \frac{1}{t} \sum\_{i \le t} A_i\$\$

- `running_variance()`: their variance. With \\B\\ the running mean,
  `V <- running_variance(A)` is \$\$V_t = \frac{1}{t} \sum\_{i \le t}
  (A_i - B_t)^2\$\$

Each summarises either the data it is fed, directly or from a
[stream](https://fleverest.github.io/seqan/reference/stream.md), or
another
[process](https://fleverest.github.io/seqan/reference/process.md), such
as
[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
or scores made from them with
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md).

## Usage

``` r
running_sum(x = NULL, stream = NULL)

running_mean(x = NULL, stream = NULL)

running_variance(x = NULL, stream = NULL)
```

## Arguments

- x:

  What to summarise: a
  [process](https://fleverest.github.io/seqan/reference/process.md), or
  a [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from. `NULL` (the default) to feed data directly with
  `update(process, new_x = data)`.

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from, as an alternative to giving it as `x`.

## Details

Both are computed with Welford's online algorithm, which stays accurate
where the textbook "mean of squares minus square of the mean" loses
precision.

The variance is the *population* variance, which divides by the number
of observations `n`. This differs from
[`stats::var()`](https://rdrr.io/r/stats/cor.html), which divides by
`n - 1`; multiply by `n / (n - 1)` to convert. It is zero after a single
observation.

Before any data the mean and the variance are `NaN`, as
`mean(numeric(0))` is, and the sum is 0: \\S_0 = 0\\, while \\B_0\\ and
\\V_0\\ are undefined.

Observations must be numeric and are taken one element at a time.
Missing values are an error.

Fed with data, the mean and variance keep only their running totals, not
the observations. A summary of another process is worked out from that
process's values whenever it is asked for.

## Examples

``` r
average <- running_mean()
spread <- running_variance()

readings <- c(20.1, 19.8, 20.4, 21.0)
update(average, new_x = readings)
update(spread, new_x = readings)

value(average)       # the mean so far
#> [1] 20.325
value(average, Inf)  # the mean after each reading
#> [1] 20.100 19.950 20.100 20.325
value(spread)
#> [1] 0.196875

# More readings arrive
update(average, new_x = c(20.7, 19.9))
value(average)
#> [1] 20.31667

# Watch a growing vector through a stream
x <- c(1.5, 2.5, 1.7)
average <- running_mean(stream(vector_source(x)))
update(average)
x <- c(x, 1.0, 1.2)
update(average)
value(average, Inf)
#> [1] 1.500 2.000 1.900 1.675 1.580

# Summarise another process: the mean of scores made from the observations
ballots <- observations()
for_a <- combine(\(ballot) as.numeric(ballot == "a"), ballots)
share <- running_mean(for_a)
update(share, new_x = c("a", "b", "a", "a"))
value(share, Inf)
#> [1] 1.0000000 0.5000000 0.6666667 0.7500000
```
