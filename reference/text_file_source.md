# Source lines of data from a text file

Reads numeric data from a text file, one value per line. Only the lines
requested are parsed, rather than the entire file each time. A blank or
non-numeric line is read as `NA`.

## Usage

``` r
text_file_source(filepath)
```

## Arguments

- filepath:

  Character path to the file
