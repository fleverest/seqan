# Data Stream Class

Class for data streams. A stream manages the flow of data from a
data_source to a process, maintaining state about position and
optionally transforming records.

## Usage

``` r
stream(source, current_idx = 1L, transform_records = identity)
```

## Arguments

- source:

  A
  [data_source](https://fleverest.github.io/seqan/reference/data_source.md)
  object

- current_idx:

  Position of the first record to fetch, 1-indexed

- transform_records:

  Function applied to each batch of fetched records

## Details

A stream:

- Wraps a data_source and tracks the current position

- Optionally transforms records via a transformation function, which is
  given each batch of fetched records (a vector, or a matrix or data
  frame with one record per row) and returns what the process should
  receive

- Provides a stateful interface for fetching unseen data

Concrete implementations must provide methods for:

- `fetch(stream)`: Fetch new records, transform, and update position
  state

- `reset(stream)`: Reset stream state to initial position

## Examples

``` r

x <- c(0, 1, 0, 0, 1, 1)
src <- vector_source(x)
s <- stream(source = src, transform_records = function(x) x + 1)
fetch(s) # Returns c(1, 2, 1, 1, 2, 2)
#> [1] 1 2 1 1 2 2
fetch(s) # Returns numeric(0) since no new data
#> numeric(0)
x <- c(x, 0, 1)
fetch(s) # Returns c(1, 2)
#> [1] 1 2
```
