# V5 API snapshot and archive queries

- `epidata_snapshot` fetches a snapshot of signals as they appeared at a
  specific date (or the latest available if `snapshot_date` is omitted).

- `epidata_archive` fetches the full version history of signals across
  all available issues.

- `epidata` is a wrapper that routes to one of the above based on which
  versioning argument is supplied.

For a source's signals, geo types, and extra key columns, see its API
docs, e.g. NWSS:
<https://cmu-delphi.github.io/delphi-epidata/api/v5-signals/nwss.html>.

## Usage

``` r
epidata_snapshot(
  source,
  signals,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  snapshot_date = NULL,
  as_of = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
)

epidata_archive(
  source,
  signals,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  report_time = "*",
  issues = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
)

epidata(
  source,
  signals,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  snapshot_date = NULL,
  as_of = lifecycle::deprecated(),
  report_time = NULL,
  issues = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
)
```

## Arguments

- source:

  string. The Epidata API source identifier to query (e.g., `"nssp"`,
  `"nhsn"`). Use
  [`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md)
  to discover available sources.

- signals:

  character vector. One or more signals to query for the given source;
  comma-joined strings (e.g., `"sig1,sig2"`) are also accepted. Use
  [`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md)
  to discover available signals. All signals are sent comma-joined in a
  single request per geo type (the V5 API only accepts one geo type per
  request) and the results are combined.

- geo_type:

  character vector. One or more geography types to query (e.g.,
  `"state"`, `"nation"`, `"county"`); comma-joined strings are also
  accepted. Use
  [`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md)
  to discover available geo types for a given source and signal.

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

- time_values:

  **\[deprecated\]** Use `reference_time` instead.

- ...:

  Named filters on extra key columns beyond `geo_value`, such as
  `pcr_target = "sars-cov-2"` or `sample_index = c("a", "b")`. Each key
  accepts one or more values (matched as OR) and is sent server-side via
  the `extra_keys` API parameter to shrink the download. Passing more
  than 10 values for a key warns.

- fill_method:

  string. Optional filter to an imputation method. The API provides
  alternatives of the same signal differing in how nulls were handled
  during geographic aggregation: `"source"` means no imputation or
  aggregation (raw source data), `"ave"` fills nulls with the average of
  neighboring values, and `"zero"` fills nulls with zero. `NULL`
  (default) returns all fill methods.

- snapshot_date:

  Date, `POSIXt`, UTC timestamp string (e.g. `"2025-10-16T13:45:00Z"`),
  or `NULL`. The snapshot returns the version of the data that was
  current at the end of that UTC day. The time of day is ignored, so
  `"2025-10-16T10:00:00Z"` and `"2025-10-16"` return the same release.
  `NULL` returns the latest available version.

- as_of:

  **\[deprecated\]** Use `snapshot_date` instead.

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

- issues:

  **\[deprecated\]** Use `report_time` instead.

## Value

A [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
with one row per observation: one location at one time (and, for
versioned data, one issue). The columns are the fields the endpoint
returns; the API documentation linked at the top of the page describes
what each one contains. The `fetch_args` argument controls the parsing,
e.g. `fields` restricts the columns.

## Data Versioning

`epidata` supports two mutually exclusive versioning arguments. Pass
`snapshot_date` to retrieve data as it appeared on a specific date, or
`report_time` to query the archive by when data was reported. If neither
is supplied, `epidata` returns the latest available snapshot.

## Empty results

An invalid `geo_type` or `signals` value for the given `source` raises
an error (class `epidatr__epidata__invalid_geo_type` or
`epidatr__epidata__invalid_signals` respectively), looked up via
[`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md).
Otherwise, an empty result warns rather than failing silently: a warning
of class `epidatr__empty_signals` if only some of the requested signals
returned no data, or `epidatr__empty_result` if the whole query came
back empty. Pass `fetch_args_list(return_empty = TRUE)` to suppress
these errors and warnings and get an empty tibble back instead.

## See also

[`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md),
[`epirange()`](https://cmu-delphi.github.io/epidatr/dev/reference/epirange.md),
[`vignette("signal-discovery")`](https://cmu-delphi.github.io/epidatr/dev/articles/signal-discovery.md)
