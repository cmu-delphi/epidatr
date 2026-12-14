# Key of the recommended artifacts that a nowcast call resolves against.

For `artifact_id = "recommended"`, the API uses its current recommended
artifacts across all nowcasters, not the recommendations as of the
requested version. So a cached response is valid only while these
recommendations stay the same.

## Usage

``` r
nowcast_recommended_key(epidata_call, fetch_args)
```

## Value

A string, or `NULL` for calls that do not use the recommendations.
