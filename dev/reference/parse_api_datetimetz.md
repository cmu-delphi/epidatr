# Parses a cast-API UTC timestamp string to a `POSIXct`

Accepts ISO 8601 (e.g. "2025-10-16T13:45:00Z") and the Postgres text
form (e.g. "2025-10-16 13:45:00.123456+00"), with or without fractional
seconds. Values with an offset other than UTC give `NA`.

## Usage

``` r
parse_api_datetimetz(value)
```
