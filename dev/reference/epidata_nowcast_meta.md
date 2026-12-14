# Nowcast model registry

Describe the nowcaster configurations ("artifacts") behind the nowcasts
returned by
[`epidata_nowcast_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/nowcast_queries.md)
and
[`epidata_nowcast_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/nowcast_queries.md).

- `epidata_nowcast_meta` returns one row per artifact, aggregated over
  all its training runs.

- `epidata_nowcast_runs` returns one row per training run.

## Usage

``` r
epidata_nowcast_meta(
  source,
  ...,
  nowcaster = "recommended",
  signals = NULL,
  artifact_id = "recommended",
  fetch_args = fetch_args_list()
)

epidata_nowcast_runs(
  source,
  ...,
  nowcaster = "recommended",
  artifact_id = "recommended",
  columns = NULL,
  fetch_args = fetch_args_list()
)
```

## Arguments

- source:

  string. The nowcast source, one of `"nhsn"`, `"nssp"`,
  `"claims_inpatient"`, or `"claims_outpatient"`.

- ...:

  Named filters on keys in the artifact `params`, such as
  `training_days = c(189, 365)`. Each key accepts one or more values
  (matched as OR).

- nowcaster:

  string. Nowcaster name (e.g. `"autodelphirf"`). `"recommended"`
  (default) does not filter on the nowcaster.

- signals:

  character vector or `NULL`. Signals to return. `NULL` (default)
  returns all signals of the source.

- artifact_id:

  character vector. `"recommended"` (default) returns the recommended
  artifact of each nowcaster and signal. `"all"` (or `""`) returns every
  artifact. Otherwise, one or more 16-character hex artifact IDs.

- fetch_args:

  [`fetch_args_list()`](https://cmu-delphi.github.io/epidatr/dev/reference/fetch_args_list.md).
  Additional arguments to pass to
  [`fetch()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_call.md).
  See
  [`fetch_args_list()`](https://cmu-delphi.github.io/epidatr/dev/reference/fetch_args_list.md)
  for details.

- columns:

  character vector or `NULL`. Columns to return. `NULL` (default)
  returns `nowcaster`, `source`, `signal`, `artifact_id`, `created_at`,
  `obsolete_at`, `train_data_start`, and `train_data_end`. `run_id`,
  `params` (a JSON string), and `data_hash` are also available.

## Value

A
[`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html).
For `epidata_nowcast_meta`, `params` is a list-column of the nowcaster
parameters of each artifact.

## See also

[nowcast_queries](https://cmu-delphi.github.io/epidatr/dev/reference/nowcast_queries.md)

## Examples

``` r
if (FALSE) { # \dontrun{
epidata_nowcast_meta("nhsn")
epidata_nowcast_runs("nhsn", artifact_id = "all")
} # }
```
