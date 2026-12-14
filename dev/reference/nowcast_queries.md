# Nowcast snapshot and archive queries

Fetch Delphi's nowcasts of signals that are still being revised, from
the cast-API (v5). Each row is one output (such as a quantile) of one
nowcast, made on `report_time` for `reference_time`, with `horizon` the
offset between them.

- `epidata_nowcast_snapshot` returns only the latest nowcast run as of
  `snapshot_date`.

- `epidata_nowcast_archive` returns every nowcast run, filtered by
  `report_time`.

Each nowcaster configuration has an `artifact_id`. Use
[`epidata_nowcast_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_nowcast_meta.md)
to find the available signals and artifacts.

## Usage

``` r
epidata_nowcast_snapshot(
  source,
  signals,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  snapshot_date = NULL,
  columns = NULL,
  fetch_args = fetch_args_list()
)

epidata_nowcast_archive(
  source,
  signals,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  report_time = "*",
  columns = NULL,
  fetch_args = fetch_args_list()
)
```

## Arguments

- source:

  string. The nowcast source, one of `"nhsn"`, `"nssp"`,
  `"claims_inpatient"`, or `"claims_outpatient"`.

- signals:

  character vector. One or more signals to query; comma-joined strings
  are also accepted.

- geo_type:

  string or `NULL`. One geography type (e.g. `"state"`). `NULL`
  (default) returns all geography types.

- geo_values:

  Optional. Geographies to return, as a character vector, a list, or
  comma-joined strings (e.g., `"ca,fl"`). `NULL` (default) or `"*"`
  returns all geographies for the `geo_type`.

- reference_time:

  [`timeset`](https://cmu-delphi.github.io/epidatr/dev/reference/timeset.md).
  Reference time to return (filters on the `reference_time` column).
  Supports individual dates,
  [`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md),
  or filter expressions like `">=2024-01-01"`,
  `"2024-01-01:2024-03-31"`, `"2024-01-01:"`, and `":2024-03-31"`.
  Several values match as OR, up to 128 distinct values; for more,
  request one
  [`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md)
  and filter the result. `NULL` (default) or `"*"` returns all reference
  times.

- horizon:

  integer vector or `NULL`. Horizons to return, in days or weeks to
  match the signal (e.g. `c(0, -1, -2)`). `NULL` (default) returns all
  horizons.

- artifact_id:

  character vector. Which nowcaster configurations to return.
  `"recommended"` (default) returns the recommended artifact of each
  signal and geo type across all nowcasters. To use another nowcaster,
  look up its artifact IDs with
  [`epidata_nowcast_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_nowcast_meta.md).
  `"all"` returns every artifact. Otherwise, one or more 16-character
  hex artifact IDs.

- snapshot_date:

  Date, `POSIXt`, UTC timestamp string (e.g. `"2025-10-16T13:45:00Z"`),
  or `NULL`. The snapshot returns the version of the data that was
  current at the end of that UTC day. The time of day is ignored, so
  `"2025-10-16T10:00:00Z"` and `"2025-10-16"` return the same release.
  `NULL` returns the latest available version.

- columns:

  character vector or `NULL`. Columns to return. `NULL` (default)
  returns all columns.

- fetch_args:

  [`fetch_args_list()`](https://cmu-delphi.github.io/epidatr/dev/reference/fetch_args_list.md).
  Additional arguments to pass to
  [`fetch()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_call.md).
  See
  [`fetch_args_list()`](https://cmu-delphi.github.io/epidatr/dev/reference/fetch_args_list.md)
  for details.

- report_time:

  String or
  [`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md).
  A filter on the `report_time` column. Accepts comparison operators
  (e.g., `"<2025-10-16"`, `">=2025-10-16"`, or
  `"<=2025-10-16T13:45:00Z"` for a UTC timestamp bound) or an
  [`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md)
  for an inclusive date range. The server reads a timestamp bound as its
  UTC date, so `"<=2025-10-16T13:45:00Z"` means `"<=2025-10-16"`. Bare
  dates and the `"="` operator are not accepted: use `snapshot_date` for
  point-in-time data. Internally maps to the `report_time_query` API
  parameter.

## Value

A [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
in long format, with columns `artifact_id`, `nowcaster`, `report_time`,
`reference_time`, `horizon`, `geo_type`, `geo_value`, `signal`,
`output_type`, `output_type_id`, and `value`.

## Caching

The API picks the `"recommended"` artifacts from its current
recommendations, not from the recommendations as of the requested
version. So a cached call with `artifact_id = "recommended"` stores the
recommendations it used, and a later read makes one
[`epidata_nowcast_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_nowcast_meta.md)
request to check that they are the same before it uses the cache.

## See also

[`epidata_nowcast_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_nowcast_meta.md),
[`epidata_nowcast_runs()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_nowcast_meta.md),
[`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md)

## Examples

``` r
if (FALSE) { # \dontrun{
epidata_nowcast_snapshot(
  source = "nhsn",
  signals = "confirmed_admissions_flu_ew",
  geo_type = "state",
  geo_values = "pa",
  horizon = c(0, -1)
)
} # }
```
