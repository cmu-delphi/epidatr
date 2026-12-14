# Flatten the `nowcast/metadata/` models to one record per artifact and recommendation of it.

An artifact that is not recommended gives one record, with no `geo_type`
and `is_recommended` false.

## Usage

``` r
nowcast_meta_records(models)
```

## Arguments

- models:

  the parsed JSON list of models.

## Value

A list of records.
