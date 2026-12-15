# Finding data sources and signals of interest

The Epidata API includes numerous data streams – medical claims data,
cases and deaths, wastewater concentrations, and many others – covering
different geographic regions. This can make it a challenge to find the
data stream that you are most interested in.

Data streams fall into three categories: [V5 sources](#v5-sources),
[migrating endpoints](#migrating-endpoints), and [historical
endpoints](#historical-endpoints) (which include international sources
and private endpoints requiring authentication).

## V5 sources

The V5 API is the primary interface for active epidemiological
surveillance data.

### Online documentation and EpiPortal

The online documentation lists all Epidata API sources and signals
available through the [Delphi V5
API](https://cmu-delphi.github.io/delphi-epidata/api/v5_signals.html).
In the Epidata API, a source is Delphi’s standardized dataset identifier
(for example, `nssp` or `fluview_ilinet`), which is distinct from the
original data provider that supplies the underlying data (such as the
CDC).

For an interactive visual exploration, the [Delphi
EpiPortal](https://delphi.cmu.edu/epiportal/) lets you filter sources
and signals by disease, pathogen, geography, and date range, view live
preview charts, and copy query code.

### Exploring metadata with `epidata_meta()`

For sources on the V5 API (queried with
[`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md)
and
[`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md)),
[`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md)
is the primary metadata lookup.

Called with no arguments, it lists all active V5 sources:

``` r

meta <- epidata_meta()

names(meta)
#>  [1] "nssp"                         "nhsn"                        
#>  [3] "pophive"                      "nwss"                        
#>  [5] "claims_outpatient"            "claims_inpatient"            
#>  [7] "nickel_beta"                  "vha_respiratory_cases"       
#>  [9] "vha_respiratory_vaccinations" "sleepcycle"                  
#> [11] "nchs_mortality"               "rvdss"                       
#> [13] "fluview_ilinet"               "fluview_resp_lab_clinical"   
#> [15] "fluview_resp_lab_ph"          "flusurv"                     
#> [17] "nrevss"
```

Called with `source = ...`, it reports that source’s available signals,
supported geographic levels, reference date ranges, and version history:

``` r

nssp_meta <- epidata_meta(source = "nssp")

# all the fields available for this source
names(nssp_meta)
#> [1] "report_time_range"    "reference_time_range" "latest_update"       
#> [4] "signals"              "geo_types"            "key_columns"         
#> [7] "extra_key_columns"    "value_columns"        "column_types"

nssp_meta$signals # available signal names
#> [1] "pct_ed_visits_ari"                "pct_ed_visits_combined"          
#> [3] "pct_ed_visits_covid"              "pct_ed_visits_influenza"         
#> [5] "pct_ed_visits_rsv"                "smoothed_pct_ed_visits_combined" 
#> [7] "smoothed_pct_ed_visits_covid"     "smoothed_pct_ed_visits_influenza"
#> [9] "smoothed_pct_ed_visits_rsv"
nssp_meta$geo_types # supported geography levels
#> [1] "census_division" "census_region"   "county"          "hhs"            
#> [5] "hrr"             "hsa_nci"         "msa"             "nation"         
#> [9] "state"
nssp_meta$reference_time_range # earliest/latest reference_time available
#> $latest
#> [1] "2026-10-31"
#> 
#> $first
#> [1] "2022-10-01"
nssp_meta$report_time_range # earliest/latest report_time (publication date) available
#> $latest
#> [1] "2026-11-04T12:00:00Z"
#> 
#> $first
#> [1] "2024-04-18T12:00:00Z"
```

You can also convert the metadata into a tabular summary to search
across all sources using `dplyr`:

``` r

signals_df <- bind_rows(
  lapply(names(meta), function(src) {
    tibble(
      source = src,
      signals = meta[[src]]$signals,
      geo_types = paste(meta[[src]]$geo_types, collapse = ", ")
    )
  })
)

# Search for signals related to influenza
signals_df %>%
  filter(grepl("flu", signals, ignore.case = TRUE))
#> # A tibble: 133 × 3
#>   source signals                                               geo_types        
#>   <chr>  <chr>                                                 <chr>            
#> 1 nssp   pct_ed_visits_influenza                               census_division,…
#> 2 nssp   smoothed_pct_ed_visits_influenza                      census_division,…
#> 3 nhsn   abs_chg_hosprep_pct_confirmed_admissions_flu_adult_ew census_division,…
#> 4 nhsn   abs_chg_hosprep_pct_confirmed_admissions_flu_ew       census_division,…
#> # ℹ 129 more rows
```

### Example queries for V5 sources

The V5 API uses
[`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md)
to fetch data as of a given moment (latest by default) and
[`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md)
to fetch the full revision history. See
[`vignette("epidatr")`](https://cmu-delphi.github.io/epidatr/dev/articles/epidatr.md)
for a general introduction to the package and its functions, and
[`vignette("versioned-data")`](https://cmu-delphi.github.io/epidatr/dev/articles/versioned-data.md)
for details on versioning.

Here are examples across several major V5 surveillance streams:

``` r

# NSSP: Influenza emergency department visits, across multiple states
epidata_snapshot(
  source = "nssp",
  signals = "pct_ed_visits_influenza",
  geo_type = "state",
  geo_values = c("pa", "ca"),
  reference_time = epirange("2024-10-01", "2024-10-15")
)
#> # A tibble: 4 × 7
#>   signal       report_time         geo_type geo_value fill_method reference_time
#>   <chr>        <dttm>              <chr>    <chr>     <chr>       <date>        
#> 1 pct_ed_visi… 2024-11-08 12:00:00 state    pa        source      2024-10-05    
#> 2 pct_ed_visi… 2024-11-08 12:00:00 state    pa        source      2024-10-12    
#> 3 pct_ed_visi… 2024-11-08 12:00:00 state    ca        source      2024-10-05    
#> 4 pct_ed_visi… 2025-03-21 12:00:00 state    ca        source      2024-10-12    
#> # ℹ 1 more variable: value <dbl>

# NHSN: Confirmed hospital admissions, for multiple signals at once
epidata_snapshot(
  source = "nhsn",
  signals = c("confirmed_admissions_flu_ew", "confirmed_admissions_covid_ew"),
  geo_type = "state",
  geo_values = "pa",
  reference_time = epirange("2024-10-01", "2024-10-21")
)
#> # A tibble: 6 × 7
#>   signal report_time         geo_type geo_value fill_method reference_time value
#>   <chr>  <dttm>              <chr>    <chr>     <chr>       <date>         <dbl>
#> 1 confi… 2024-11-19 12:00:00 state    pa        source      2024-10-12        15
#> 2 confi… 2024-11-19 12:00:00 state    pa        source      2024-10-05        61
#> 3 confi… 2025-01-24 12:00:00 state    pa        source      2024-10-19         6
#> 4 confi… 2025-02-05 12:00:00 state    pa        source      2024-10-19        45
#> # ℹ 2 more rows

# POPHIVE: Outpatient COVID-19 emergency visits, for a single exact reference date
epidata_snapshot(
  source = "pophive",
  signals = "covid_pct_ed",
  geo_type = "state",
  geo_values = "pa",
  reference_time = "2024-10-05"
)
#> # A tibble: 7 × 8
#>   signal       report_time         geo_type geo_value fill_method reference_time
#>   <chr>        <dttm>              <chr>    <chr>     <chr>       <date>        
#> 1 covid_pct_ed 2026-10-09 12:00:00 state    pa        source      2024-10-05    
#> 2 covid_pct_ed 2026-10-23 12:00:00 state    pa        source      2024-10-05    
#> 3 covid_pct_ed 2026-10-23 12:00:00 state    pa        source      2024-10-05    
#> 4 covid_pct_ed 2026-10-23 12:00:00 state    pa        source      2024-10-05    
#> # ℹ 3 more rows
#> # ℹ 2 more variables: age_group <chr>, value <dbl>

# NWSS: Wastewater SARS-CoV-2 concentrations, for a set of specific dates rather than a range
epidata_snapshot(
  source = "nwss",
  signals = "covid_avg_conc",
  geo_type = "sewershed",
  geo_values = "128",
  reference_time = c("2024-12-03", "2024-12-10")
)
#> # A tibble: 2 × 10
#>   signal       report_time         geo_type geo_value fill_method reference_time
#>   <chr>        <dttm>              <chr>    <chr>     <chr>       <date>        
#> 1 covid_avg_c… 2026-06-26 12:00:00 sewersh… 128       source      2024-12-03    
#> 2 covid_avg_c… 2026-06-26 12:00:00 sewersh… 128       source      2024-12-10    
#> # ℹ 4 more variables: nwss_source <chr>, sample_index <chr>, pcr_target <chr>,
#> #   value <dbl>

# Archive: Revision history for a single reference date, using a comparison
# operator on report_time instead of an epirange()
epidata_archive(
  source = "nssp",
  signals = "pct_ed_visits_influenza",
  geo_type = "state",
  geo_values = "pa",
  reference_time = "2024-12-07",
  report_time = "<2024-12-15"
)
#> # A tibble: 1 × 7
#>   signal report_time         geo_type geo_value fill_method reference_time value
#>   <chr>  <dttm>              <chr>    <chr>     <chr>       <date>         <dbl>
#> 1 pct_e… 2024-12-13 12:00:00 state    pa        source      2024-12-07     0.550
```

## Migrating endpoints

Datasets that originated in the legacy API like
[`pub_covidcast()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_covidcast.md),
[`pub_covidcast_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_covidcast_meta.md),
[`pub_fluview()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_fluview.md),
[`pub_fluview_clinical()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_fluview_clinical.md),
[`pub_fluview_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_fluview_meta.md),
[`pub_flusurv()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_flusurv.md),
and
[`pub_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_meta.md)
are deprecated as of September 22, 2026, and no longer receive new data.
They continue to serve historical data ingested before that date. All
active surveillance datasets are now served by V5 endpoints.
[`covidcast_epidata()`](https://cmu-delphi.github.io/epidatr/dev/reference/covidcast_epidata.md),
which describes them, remains available to inspect metadata for these
frozen historical sources.

### Exploring legacy COVIDcast sources with `covidcast_epidata()`

For datasets still queried through the legacy V4
[`pub_covidcast()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_covidcast.md)
function,
[`covidcast_epidata()`](https://cmu-delphi.github.io/epidatr/dev/reference/covidcast_epidata.md)
describes all available COVIDcast API sources and signals:

``` r

covid_sources <- covidcast_epidata()
head(covid_sources$sources, n = 2)
#> $chng
#> [1] "Change Healthcare"
#> [1] "chng"
#> [1] "Change Healthcare is a healthcare technology company that aggregates medical claims data from many healthcare providers. This source includes aggregated counts of claims with confirmed COVID-19 or COVID-related symptoms. All claims data has been de-identified in accordance with HIPAA privacy regulations. "
#> # A tibble: 8 × 2
#>   signal                        short_description                               
#>   <chr>                         <chr>                                           
#> 1 smoothed_outpatient_cli       Estimated percentage of outpatient doctor visit…
#> 2 smoothed_adj_outpatient_cli   Estimated percentage of outpatient doctor visit…
#> 3 smoothed_outpatient_covid     COVID-Confirmed Doctor Visits                   
#> 4 smoothed_adj_outpatient_covid COVID-Confirmed Doctor Visits                   
#> # ℹ 4 more rows
#> 
#> $`covid-act-now`
#> [1] "Covid Act Now (CAN)"
#> [1] "covid-act-now"
#> [1] "COVID Act Now (CAN) tracks COVID-19 testing statistics, such as positivity rates and total tests performed. This source only includes CAN data from the CDC's COVID-19 Integrated County View."
#> # A tibble: 2 × 2
#>   signal                       short_description                                
#>   <chr>                        <chr>                                            
#> 1 pcr_specimen_positivity_rate Proportion of PCR specimens tested that have a p…
#> 2 pcr_specimen_total_tests     Total number of PCR specimens tested
```

Each source is included as an entry in the `covid_sources$sources` list,
associated with a `tibble` describing included signals.

If you use an editor that supports tab completion, such as RStudio, type
`covid_sources$source$` and wait for the tab completion popup. You will
be able to browse the list of data sources. Without tab completion, list
them directly:

``` r

names(covid_sources$sources)
#>  [1] "chng"                               "covid-act-now"                     
#>  [3] "doctor-visits"                      "fb-survey"                         
#>  [5] "google-symptoms"                    "hhs"                               
#>  [7] "hospital-admissions"                "indicator-combination-cases-deaths"
#>  [9] "jhu-csse"                           "safegraph-weekly"                  
#> [11] "usa-facts"                          "ght"                               
#> [13] "google-survey"                      "indicator-combination-nmf"         
#> [15] "safegraph-daily"                    "nchs-mortality"                    
#> [17] "dsew-cpr"                           "nssp"                              
#> [19] "nhsn"                               "beta_google_symptoms"              
#> [21] "beta_nssp"                          "beta_nssp_github"
```

You can also look at all the signals available across sources:

``` r

covid_sources$signals
#> # A tibble: 520 × 3
#>   source signal                        short_description                        
#>   <chr>  <chr>                         <chr>                                    
#> 1 chng   smoothed_outpatient_cli       Estimated percentage of outpatient docto…
#> 2 chng   smoothed_adj_outpatient_cli   Estimated percentage of outpatient docto…
#> 3 chng   smoothed_outpatient_covid     COVID-Confirmed Doctor Visits            
#> 4 chng   smoothed_adj_outpatient_covid COVID-Confirmed Doctor Visits            
#> # ℹ 516 more rows
```

If you use an editor that supports tab completion, type
`covid_sources$signals$` and wait for the tab completion popup. You will
be able to type the name of signals and have the autocomplete feature
select them from the list for you. In the tab-completion popup, signal
names are prefixed with the name of the data source for filtering
convenience.

Some signal names contain dashes, so you must enclose them in backticks
to access them by name:

``` r

covid_sources$signals$`fb-survey:smoothed_cli`
#> [1] "COVID-Like Symptoms (Unweighted 7-day average)"
#> [1] "fb-survey:smoothed_cli"
#> [1] "Estimated percentage of people with COVID-like illness "
```

### Example legacy query

The legacy V4 endpoint
[`pub_covidcast()`](https://cmu-delphi.github.io/epidatr/dev/reference/pub_covidcast.md)
is deprecated as of September 22, 2026, but remains accessible to query
historical data:

``` r

pub_covidcast(
  source = "fb-survey",
  signals = "smoothed_accept_covid_vaccine",
  geo_type = "state",
  time_type = "day",
  time_values = epirange(20201221, 20201225),
  geo_values = "pa"
)
#> Warning: `pub_covidcast()` uses the V4 Epidata API.
#> ℹ As of September 22, 2026, V4 no longer receives new data. It still serves the
#>   historical data it already has, but for current data you must use the V5
#>   endpoints (`epidata_snapshot()`, `epidata_archive()`, `epidata_meta()`) with
#>   an up-to-date epidatr (and epiprocess, if you use it).
#> ℹ See `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html>) for the
#>   endpoint, argument, and column mapping.
#> This warning is displayed once every 8 hours.
#> # A tibble: 5 × 15
#>   geo_value signal     source geo_type time_type time_value direction issue     
#>   <chr>     <chr>      <chr>  <fct>    <fct>     <date>         <dbl> <date>    
#> 1 pa        smoothed_… fb-su… state    day       2020-12-21        NA 2020-12-22
#> 2 pa        smoothed_… fb-su… state    day       2020-12-22        NA 2020-12-23
#> 3 pa        smoothed_… fb-su… state    day       2020-12-23        NA 2020-12-24
#> 4 pa        smoothed_… fb-su… state    day       2020-12-24        NA 2020-12-25
#> # ℹ 1 more row
#> # ℹ 7 more variables: lag <dbl>, missing_value <dbl>, missing_stderr <dbl>,
#> #   missing_sample_size <dbl>, value <dbl>, stderr <dbl>, sample_size <dbl>
```

See
[`vignette("migration-guide")`](https://cmu-delphi.github.io/epidatr/dev/articles/migration-guide.md)
for the argument mapping from V4 to V5.

## Historical endpoints

Some datasets are not moving to V5 because data collection has ended.
These endpoints remain available for historical reference using their
original `pub_*` and `pvt_*` functions. For more information on the
datasets that are and are not moving, please visit the [Endpoints kept
for historical
reference](https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference)
section of the migration guide and the [Delphi V5 Sources and
Signals](https://cmu-delphi.github.io/delphi-epidata/api/v5_signals.html)
documentation.

### Exploring package endpoints with `avail_endpoints()`

The
[`avail_endpoints()`](https://cmu-delphi.github.io/epidatr/dev/reference/avail_endpoints.md)
function lists all endpoint functions (i.e. functions that query
particular data sources within the API) in the package and provides
brief descriptions, explicitly noting which endpoints cover non-US
locations:

``` r

avail_endpoints()
```

| Endpoint | Description |
|:---|:---|
| v5_api_queries() | V5 API snapshot and archive queries |
| epidata_aux() | Fetch V5 auxiliary data |
| epidata_meta() | Get V5 API source metadata |
| pub_covid_hosp_facility() | COVID hospitalizations by facility |
| pub_covid_hosp_facility_lookup() | Helper for finding COVID hospitalization facilities |
| pub_covid_hosp_state_timeseries() | COVID hospitalizations by state |
| pub_covidcast() | Various COVID and flu signals via the COVIDcast endpoint |
| pub_covidcast_meta() | Metadata for the COVIDcast endpoint |
| pub_delphi() | Delphi’s ILINet outpatient doctor visits forecasts |
| pub_dengue_nowcast() | Delphi’s PAHO dengue nowcasts (North and South America) |
| pub_ecdc_ili() | ECDC ILI incidence (Europe) |
| pub_flusurv() | CDC FluSurv flu hospitalizations |
| pub_fluview() | CDC FluView ILINet outpatient doctor visits |
| pub_fluview_clinical() | CDC FluView flu tests from clinical labs |
| pub_fluview_meta() | Metadata for the FluView endpoint |
| pub_gft() | Google Flu Trends flu search volume |
| pub_kcdc_ili() | KCDC ILI incidence (Korea) |
| pub_meta() | Metadata for the Delphi Epidata API |
| pub_nidss_dengue() | NIDSS dengue cases (Taiwan) |
| pub_nidss_flu() | NIDSS flu doctor visits (Taiwan) |
| pub_nowcast() | Delphi’s ILI Nearby nowcasts |
| pub_paho_dengue() | PAHO dengue data (North and South America) |
| pub_wiki() | Wikipedia webpage counts by article |
| pvt_cdc() | CDC total and by topic webpage visits |
| pvt_dengue_sensors() | PAHO dengue digital surveillance sensors (North and South America) |
| pvt_ght() | Google Health Trends health topics search volume |
| pvt_meta_norostat() | Metadata for the NoroSTAT endpoint |
| pvt_norostat() | CDC NoroSTAT norovirus outbreaks |
| pvt_quidel() | Quidel COVID-19 and influenza testing data |
| pvt_sensors() | Influenza and dengue digital surveillance sensors |
| pvt_twitter() | HealthTweets total and influenza-related tweets |

[`v5_api_queries()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md)
groups
[`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md),
[`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md),
and
[`epidata()`](https://cmu-delphi.github.io/epidatr/dev/reference/v5_api_queries.md),
which share a single documentation page;
[`epidata_meta()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_meta.md)
and
[`epidata_aux()`](https://cmu-delphi.github.io/epidatr/dev/reference/epidata_aux.md)
each have their own page, so they get their own row.

### Examples

Some endpoints contain data within the United States only, some are
international, and some are private and require additional access to
query.

Domestic endpoints

``` r

# Google Flu Trends: Historical flu search volume
pub_gft(locations = "hhs1", epiweeks = epirange(201401, 201404))
#> `pub_gft()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 3
#>   location epiweek      num
#>   <chr>    <date>     <dbl>
#> 1 hhs1     2013-12-29  1918
#> 2 hhs1     2014-01-05  2114
#> 3 hhs1     2014-01-12  2294
#> 4 hhs1     2014-01-19  1896

# Wikipedia: Article page view counts
pub_wiki(
  articles = "influenza",
  time_type = "day",
  time_values = epirange(20200101, 20200105)
)
#> `pub_wiki()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 5 × 6
#>   article   date       count     total  hour value
#>   <chr>     <date>     <dbl>     <dbl> <dbl> <dbl>
#> 1 influenza 2020-01-01   676  82359844    -1  8.21
#> 2 influenza 2020-01-02  1171 105590677    -1 11.1 
#> 3 influenza 2020-01-03  1127 106237989    -1 10.6 
#> 4 influenza 2020-01-04   967  91328987    -1 10.6 
#> # ℹ 1 more row

# COVID-19 hospitalizations: State-level timeseries as of a historical date
pub_covid_hosp_state_timeseries(
  states = "pa",
  dates = epirange(20210101, 20210105)
)
#> `pub_covid_hosp_state_timeseries()` covers a data source that is no longer
#> updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 5 × 118
#>   state geocoded_state issue      date       critical_staffing_shortage_today_…¹
#>   <chr> <chr>          <date>     <date>     <lgl>                              
#> 1 PA    <NA>           2024-05-03 2021-01-01 TRUE                               
#> 2 PA    <NA>           2024-05-03 2021-01-02 TRUE                               
#> 3 PA    <NA>           2024-05-03 2021-01-03 TRUE                               
#> 4 PA    <NA>           2024-05-03 2021-01-04 TRUE                               
#> # ℹ 1 more row
#> # ℹ abbreviated name: ¹​critical_staffing_shortage_today_yes
#> # ℹ 113 more variables: critical_staffing_shortage_today_no <lgl>,
#> #   critical_staffing_shortage_today_not_reported <lgl>,
#> #   critical_staffing_shortage_anticipated_within_week_yes <lgl>,
#> #   critical_staffing_shortage_anticipated_within_week_no <lgl>,
#> #   critical_staffing_shortage_anticipated_within_week_not_reported <lgl>, …
```

International endpoints

``` r

# PAHO Dengue: Surveillance in the Americas
pub_paho_dengue(regions = "ca", epiweeks = epirange(202001, 202004))
#> `pub_paho_dengue()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 11
#>   release_date region serotype issue      epiweek      lag total_pop num_dengue
#>   <date>       <chr>  <chr>    <date>     <date>     <dbl>     <dbl>      <dbl>
#> 1 2020-08-07   CA     "  "     2020-08-02 2019-12-29    31         0          0
#> 2 2020-08-07   CA     "  "     2020-08-02 2020-01-05    30         0          0
#> 3 2020-08-07   CA     "  "     2020-08-02 2020-01-12    29         0          0
#> 4 2020-08-07   CA     "  "     2020-08-02 2020-01-19    28         0          0
#> # ℹ 3 more variables: num_severe <dbl>, num_deaths <dbl>, incidence_rate <dbl>

# ECDC ILI: Influenza-like illness in Europe
pub_ecdc_ili(regions = "austria", epiweeks = epirange(201901, 201904))
#> `pub_ecdc_ili()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 3 × 6
#>   release_date region  issue      epiweek      lag incidence_rate
#>   <date>       <chr>   <date>     <date>     <dbl>          <dbl>
#> 1 2020-03-26   Austria 2020-03-15 2019-01-06    62           787.
#> 2 2020-03-26   Austria 2020-03-15 2019-01-13    61           855.
#> 3 2020-03-26   Austria 2020-03-15 2019-01-20    60          1022.

# KCDC ILI: Influenza-like illness in South Korea
pub_kcdc_ili(regions = "ROK", epiweeks = epirange(201801, 201804))
#> `pub_kcdc_ili()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 6
#>   release_date region issue      epiweek      lag   ili
#>   <date>       <chr>  <date>     <date>     <dbl> <dbl>
#> 1 2020-11-03   ROK    2020-11-01 2017-12-31   148  71.8
#> 2 2020-11-03   ROK    2020-11-01 2018-01-07   147  72.1
#> 3 2020-11-03   ROK    2020-11-01 2018-01-14   146  69  
#> 4 2020-11-03   ROK    2020-11-01 2018-01-21   145  59.6

# Taiwan CDC NIDSS: Influenza outpatient visits
pub_nidss_flu(regions = "nationwide", epiweeks = epirange(201801, 201804))
#> `pub_nidss_flu()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 7
#>   release_date region     issue      epiweek      lag visits   ili
#>   <date>       <chr>      <date>     <date>     <dbl>  <dbl> <dbl>
#> 1 2018-03-12   Nationwide 2018-03-04 2017-12-31     9  84227  1.71
#> 2 2018-03-12   Nationwide 2018-03-04 2018-01-07     8  86865  1.71
#> 3 2018-03-12   Nationwide 2018-03-04 2018-01-14     7 111976  2.03
#> 4 2018-03-12   Nationwide 2018-03-04 2018-01-21     6 117080  2.15

# Taiwan CDC NIDSS: Dengue cases
pub_nidss_dengue(locations = "nationwide", epiweeks = epirange(201801, 201804))
#> `pub_nidss_dengue()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 3
#>   location   epiweek    count
#>   <chr>      <date>     <dbl>
#> 1 nationwide 2017-12-31     0
#> 2 nationwide 2018-01-07     2
#> 3 nationwide 2018-01-14     2
#> 4 nationwide 2018-01-21     0

# PAHO Dengue Nowcasts: Delphi nowcast estimates for the Americas
pub_dengue_nowcast(locations = "ca", epiweeks = epirange(201801, 201804))
#> `pub_dengue_nowcast()` covers a data source that is no longer updated.
#> ℹ Historical data remains available, but no new data is being ingested.
#> ℹ See the "Endpoints kept for historical reference" section of
#>   `vignette("migration-guide")` (or
#>   <https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference>)
#>   for details.
#> This message is displayed once per session.
#> # A tibble: 4 × 4
#>   location epiweek    value   std
#>   <chr>    <date>     <dbl> <dbl>
#> 1 ca       2017-12-31     0     1
#> 2 ca       2018-01-07     0     1
#> 3 ca       2018-01-14     0     1
#> 4 ca       2018-01-21     0     1
```

Some private endpoints require a dedicated secret key passed via the
`auth` argument (separate from the standard Epidata API key). Store
these in your `.Renviron` file or environment variables:

Private endpoints

``` r

# CDC Web Metrics: Website traffic for select topics
pvt_cdc(
  auth = Sys.getenv("SECRET_API_AUTH_CDC"),
  epiweeks = epirange(202003, 202304),
  locations = "ma"
)

# Digital Surveillance Sensors: Delphi sensor estimates
pvt_sensors(
  auth = Sys.getenv("SECRET_API_AUTH_SENSORS"),
  names = "delphi",
  locations = "nat",
  epiweeks = epirange(202001, 202010)
)

# Twitter / HealthTweets: Influenza and total tweet counts
pvt_twitter(
  auth = Sys.getenv("SECRET_API_AUTH_TWITTER"),
  locations = "hhs1",
  dates = epirange(20200101, 20200115)
)

# Google Health Trends: Search queries
pvt_ght(
  auth = Sys.getenv("SECRET_API_AUTH_GHT"),
  locations = "ca",
  query = "cough",
  dates = epirange(20200101, 20200115)
)

# CDC NoroSTAT: Norovirus outbreak data
pvt_norostat(
  auth = Sys.getenv("SECRET_API_AUTH_NOROSTAT"),
  location = "midatl",
  epiweeks = epirange(202001, 202010)
)

# PAHO Dengue Sensors: Digital dengue surveillance
pvt_dengue_sensors(
  auth = Sys.getenv("SECRET_API_AUTH_DENGUE_SENSORS"),
  locations = "ca",
  epiweeks = epirange(202001, 202010)
)
```
