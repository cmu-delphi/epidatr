# Shared request builder for the nowcast snapshot and archive routes.

Shared request builder for the nowcast snapshot and archive routes.

## Usage

``` r
nowcast_data_call(
  endpoint,
  version_params,
  source,
  signals,
  geo_type,
  geo_values,
  reference_time,
  horizon,
  artifact_id,
  columns,
  fetch_args
)
```

## Arguments

- version_params:

  the route-specific versioning param, as a named list.
