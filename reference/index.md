# Package index

## Processes of data

Processes that receive observations, and summaries of them.

- [`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  [`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  [`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  [`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  : Build processes from other processes
- [`counter()`](https://fleverest.github.io/seqan/reference/counter.md)
  : Counter
- [`running_sum()`](https://fleverest.github.io/seqan/reference/running_summaries.md)
  [`running_mean()`](https://fleverest.github.io/seqan/reference/running_summaries.md)
  [`running_variance()`](https://fleverest.github.io/seqan/reference/running_summaries.md)
  : Running sum, mean and variance
- [`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md)
  : Mean of the unsampled part of a finite population

## Building processes from others

Lagging, combining and arithmetic.

- [`lagged()`](https://fleverest.github.io/seqan/reference/lag.process.md)
  : A process as it stood before each observation
- [`process_arithmetic`](https://fleverest.github.io/seqan/reference/process_arithmetic.md)
  [`Ops.process`](https://fleverest.github.io/seqan/reference/process_arithmetic.md)
  : Arithmetic on processes
- [`predictable()`](https://fleverest.github.io/seqan/reference/predictable.md)
  : Is a process predictable?

## Products and batches

Running products of factors, such as e-processes.

- [`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
  : Product process
- [`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
  : Score a process in batches
- [`batch()`](https://fleverest.github.io/seqan/reference/batch.md) : A
  factor for a batch of observations
- [`outcomes()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  [`evidence()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  [`n_pending()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  [`batches()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  [`last_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  [`next_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  : Inspect a batched process

## Stopping and testing

- [`stopping_rule()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
  [`above()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
  [`below()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
  [`after()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
  : Stopping rules
- [`stopping_time()`](https://fleverest.github.io/seqan/reference/stopping_time.md)
  : Get a stopping time
- [`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
  : Stop a process at a stopping time
- [`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
  : Sequential test
- [`decision()`](https://fleverest.github.io/seqan/reference/decision.md)
  : Get the current test decision
- [`is_stopped()`](https://fleverest.github.io/seqan/reference/is_stopped.md)
  : Check if a test has stopped
- [`sprt()`](https://fleverest.github.io/seqan/reference/sprt.md) :
  Sequential Probability Ratio Test (SPRT)

## Working with a process

- [`process()`](https://fleverest.github.io/seqan/reference/process.md)
  : Process Abstract Base Class
- [`update.process`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::observations-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::derived_process-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::batched-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::product_process-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::sequential_test-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::stopped-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::counter-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::running_mean-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::running_variance-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  [`update,seqan::remaining_mean-method`](https://fleverest.github.io/seqan/reference/update.process.md)
  : Update a process with new data
- [`value()`](https://fleverest.github.io/seqan/reference/value.md) :
  Get the value(s) of a process
- [`n_obs()`](https://fleverest.github.io/seqan/reference/n_obs.md) :
  The number of data points processed so far
- [`reset()`](https://fleverest.github.io/seqan/reference/reset.md) :
  Reset object to initial state

## Sources and streams

- [`data_source()`](https://fleverest.github.io/seqan/reference/data_source.md)
  : Data Source Abstract Base Class
- [`vector_source()`](https://fleverest.github.io/seqan/reference/vector_source.md)
  : Source data from a vector or table in an environment.
- [`text_file_source()`](https://fleverest.github.io/seqan/reference/text_file_source.md)
  : Source lines of data from a text file
- [`stream()`](https://fleverest.github.io/seqan/reference/stream.md) :
  Data Stream Class
- [`fetch()`](https://fleverest.github.io/seqan/reference/fetch.md) :
  Fetch new data from stream
- [`get_length()`](https://fleverest.github.io/seqan/reference/get_length.md)
  : Get current length of source
- [`get_n()`](https://fleverest.github.io/seqan/reference/get_n.md) :
  Get n records from source
- [`get_rest()`](https://fleverest.github.io/seqan/reference/get_rest.md)
  : Get remaining records from source
