# Data Source Abstract Base Class

Abstract base class for data sources. A data_source provides a unified
interface for accessing data from various backends (R objects,
databases, files, APIs). Sources are a stateless interface - they don't
track position, that's the stream's job.

## Usage

``` r
data_source(description = character(0))
```

## Arguments

- description:

  A short description of the data source

## Details

Concrete implementations must provide methods for:

- `get_n(source, n, from)`: Get n records starting from position 'from'

- `get_rest(source, from)`: Get all remaining records from position
  'from'

- `get_length(source)`: Get current total length of data source
