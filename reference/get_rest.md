# Get remaining records from source

Get remaining records from source

## Usage

``` r
get_rest(source, from, ...)
```

## Arguments

- source:

  A data_source object

- from:

  Starting position, 1-indexed

- ...:

  Additional arguments passed to methods

## Value

The remaining records: a vector, or a matrix or data frame with one
record per row. Empty if `from` is past the end of the source.
