# List all available Epidata API endpoints

Fetches a data frame of all Epidata API endpoints that can be accessed
using this package, with a brief description.

## Usage

``` r
avail_endpoints()
```

## Value

A [`tibble::tibble`](https://tibble.tidyverse.org/reference/tibble.html)
of endpoints, with two columns:

- Endpoint:

  Name of the function for accessing this API endpoint.

- Description:

  One-sentence description of the data available at the endpoint.

## Examples

``` r
avail_endpoints()
#> ℹ Data is available for the US only, unless otherwise specified
#> # A tibble: 33 × 2
#>    Endpoint                          Description                                
#>    <chr>                             <chr>                                      
#>  1 epidata_aux()                     Fetch V5 auxiliary data                    
#>  2 epidata_meta()                    Get V5 API source metadata                 
#>  3 epidata_nowcast_meta()            Nowcast model registry                     
#>  4 nowcast_queries()                 Nowcast snapshot and archive queries       
#>  5 pub_covid_hosp_facility()         COVID hospitalizations by facility         
#>  6 pub_covid_hosp_facility_lookup()  Helper for finding COVID hospitalization f…
#>  7 pub_covid_hosp_state_timeseries() COVID hospitalizations by state            
#>  8 pub_covidcast()                   Various COVID and flu signals via the COVI…
#>  9 pub_covidcast_meta()              Metadata for the COVIDcast endpoint        
#> 10 pub_delphi()                      Delphi's ILINet outpatient doctor visits f…
#> 11 pub_dengue_nowcast()              Delphi's PAHO dengue nowcasts (North and S…
#> 12 pub_ecdc_ili()                    ECDC ILI incidence (Europe)                
#> 13 pub_flusurv()                     CDC FluSurv flu hospitalizations           
#> 14 pub_fluview()                     CDC FluView ILINet outpatient doctor visits
#> 15 pub_fluview_clinical()            CDC FluView flu tests from clinical labs   
#> 16 pub_fluview_meta()                Metadata for the FluView endpoint          
#> 17 pub_gft()                         Google Flu Trends flu search volume        
#> 18 pub_kcdc_ili()                    KCDC ILI incidence (Korea)                 
#> 19 pub_meta()                        Metadata for the Delphi Epidata API        
#> 20 pub_nidss_dengue()                NIDSS dengue cases (Taiwan)                
#> 21 pub_nidss_flu()                   NIDSS flu doctor visits (Taiwan)           
#> 22 pub_nowcast()                     Delphi's ILI Nearby nowcasts               
#> 23 pub_paho_dengue()                 PAHO dengue data (North and South America) 
#> 24 pub_wiki()                        Wikipedia webpage counts by article        
#> 25 pvt_cdc()                         CDC total and by topic webpage visits      
#> 26 pvt_dengue_sensors()              PAHO dengue digital surveillance sensors (…
#> 27 pvt_ght()                         Google Health Trends health topics search …
#> 28 pvt_meta_norostat()               Metadata for the NoroSTAT endpoint         
#> 29 pvt_norostat()                    CDC NoroSTAT norovirus outbreaks           
#> 30 pvt_quidel()                      Quidel COVID-19 and influenza testing data 
#> 31 pvt_sensors()                     Influenza and dengue digital surveillance …
#> 32 pvt_twitter()                     HealthTweets total and influenza-related t…
#> 33 v5_api_queries()                  V5 API snapshot and archive queries        
```
