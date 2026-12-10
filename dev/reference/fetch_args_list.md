# Set custom API request parameters

Used to specify custom options when making API requests, such as to set
timeouts or change data formats. These options are used by
[`fetch()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_call.md)
when it makes calls to the Epidata API.

## Usage

``` r
fetch_args_list(
  ...,
  fields = NULL,
  disable_date_parsing = FALSE,
  disable_data_frame_parsing = FALSE,
  disable_missing_meta_warning = FALSE,
  return_empty = FALSE,
  timeout_seconds = 15 * 60,
  base_url = NULL,
  dry_run = FALSE,
  debug = lifecycle::deprecated(),
  format_type = lifecycle::deprecated(),
  refresh_cache = FALSE,
  reference_week_day = 1,
  limit = NULL,
  access_key = NULL
)
```

## Arguments

- ...:

  not used for values, forces later arguments to bind by name

- fields:

  a list of epidata fields to return, or `NULL` to return all fields
  (default). e.g. `c("time_value", "value")` to return only the
  `time_value` and `value` fields or `c("-direction")` to return
  everything except the direction field

- disable_date_parsing:

  disable automatic date parsing

- disable_data_frame_parsing:

  if `TRUE`, return the raw response instead of a parsed tibble. V4
  endpoints return a nested list. V5 endpoints still return a data
  frame, but with all columns as character.

- disable_missing_meta_warning:

  if `TRUE`, suppress the warning emitted when the response contains
  columns not declared as expected epidata fields. Useful for
  endpoints/signals that intentionally return extra, untyped columns.

- return_empty:

  boolean that allows returning an empty tibble if there is no data.
  Truncated responses and API errors still raise an error.

- timeout_seconds:

  the maximum amount of time (in seconds) to wait for a response from
  the API server

- base_url:

  base URL to use; by default `NULL`, which means the global base URL
  `"https://api.delphi.cmu.edu/epidata/"`

- dry_run:

  if `TRUE`, skip the call to the API and instead return the
  `epidata_call` object (useful for debugging)

- debug:

  **\[deprecated\]** No longer supported. Use `dry_run = TRUE` instead.

- format_type:

  **\[deprecated\]** Now managed internally.

- refresh_cache:

  if `TRUE`, ignore the cache, fetch the data from the API, and update
  the cache, if it is enabled

- reference_week_day:

  the day of the week to use as the reference day when parsing epiweeks
  to dates (happens if `disable_date_parsing` is `FALSE`) Defaults to 1
  Sunday (the first day of the week).

- limit:

  integer or `NULL`. cast-API only
  ([`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md),
  [`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md),
  [`epidata_aux()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_aux.md),
  [`epidata()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md)):
  maximum number of rows to return. `NULL` (default) or `-1` requests no
  limit. The underlying query has no stable sort order, so `limit` does
  not guarantee the same rows (or even the same count) across repeated
  calls; use it only to preview or debug a query, never as a substitute
  for filtering.

- access_key:

  string. cast-API only
  ([`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md),
  [`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md),
  [`epidata_aux()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_aux.md),
  [`epidata()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md)):
  access key of the format "cast\_..." used to access restricted sources
  and indicators.

## Value

A `fetch_args` object containing all the specified options
