# Process Abstract Base Class

Abstract base class for sequential statistics: processes whose value is
updated as data arrive, such as a count, a running mean or a running
product.

In the notation of
[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md),
a process \\A\\ is a sequence \\A_1, A_2, \dots\\ in which \\A_t\\
depends only on the first \\t\\ observations \\X_1, \dots, X_t\\.
`value(A)` is \\A_t\\ for the current \\t\\, `n_obs(A)` is \\t\\, and
`value(A, Inf)` is the path \\A_1, \dots, A_t\\. Before any data,
`value(A)` is the starting value \\A_0\\, where there is one.

## Usage

``` r
process(
  stream = NULL,
  description = character(0),
  state = new.env(parent = emptyenv())
)
```

## Arguments

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from, `NULL` if data are fed directly

- description:

  A short description of the process

- state:

  Environment holding the process's mutable state

## Details

A process can be fed in two ways:

1.  Directly: call `update(process, new_x = data)`

2.  From a stream: give the process a
    [stream](https://fleverest.github.io/seqan/reference/stream.md) and
    call `update(process)`

Concrete implementations must provide methods for:

- `update(process, ...)`: Update internal state with new data

- `reset(process)`: Reset to initial state

- `value(process, n)`: The current value, or the values after each of
  the last `n` observations

- `n_obs(process)`: The number of observations seen

A process on its own never stops. Pair it with a
[stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md)
to freeze it at a stopping time
([`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md))
or to test a hypothesis
([`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)).
