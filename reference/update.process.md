# Update a process with new data

Processes are updated with methods for the
[`stats::update()`](https://rdrr.io/r/stats/update.html) generic, so
that seqan does not mask it.

Updating a process built from other processes
([`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md),
[`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md),
[`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md))
or a
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
passes the data on to the processes underneath, each of which receives
it once.

## Arguments

- object:

  A process or a
  [`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)

- new_x:

  New data to feed directly. If `NULL` (the default), unseen data are
  fetched from the process's stream.

- ...:

  Additional arguments (unused)

## Value

The object (invisibly), with its state updated
