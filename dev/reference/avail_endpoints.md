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
#>  1 cast_api_queries()                cast-API snapshot and archive queries      
#>  2 epidata_aux()                     Fetch V5 auxiliary data                    
#>  3 epidata_meta()                    Get cast-API source metadata               
#>  4 epidata_nowcast_meta()            Nowcast model registry                     
#>  5 nowcast_queries()                 Nowcast snapshot and archive queries       
#>  6 pub_covid_hosp_facility()         COVID hospitalizations by facility         
#>  7 pub_covid_hosp_facility_lookup()  Helper for finding COVID hospitalization f…
#>  8 pub_covid_hosp_state_timeseries() COVID hospitalizations by state            
#>  9 pub_covidcast()                   Various COVID and flu signals via the COVI…
#> 10 pub_covidcast_meta()              Metadata for the COVIDcast endpoint        
#> 11 pub_delphi()                      Delphi's ILINet outpatient doctor visits f…
#> 12 pub_dengue_nowcast()              Delphi's PAHO dengue nowcasts (North and S…
#> 13 pub_ecdc_ili()                    ECDC ILI incidence (Europe)                
#> 14 pub_flusurv()                     CDC FluSurv flu hospitalizations           
#> 15 pub_fluview()                     CDC FluView ILINet outpatient doctor visits
#> 16 pub_fluview_clinical()            CDC FluView flu tests from clinical labs   
#> 17 pub_fluview_meta()                Metadata for the FluView endpoint          
#> 18 pub_gft()                         Google Flu Trends flu search volume        
#> 19 pub_kcdc_ili()                    KCDC ILI incidence (Korea)                 
#> 20 pub_meta()                        Metadata for the Delphi Epidata API        
#> 21 pub_nidss_dengue()                NIDSS dengue cases (Taiwan)                
#> 22 pub_nidss_flu()                   NIDSS flu doctor visits (Taiwan)           
#> 23 pub_nowcast()                     Delphi's ILI Nearby nowcasts               
#> 24 pub_paho_dengue()                 PAHO dengue data (North and South America) 
#> 25 pub_wiki()                        Wikipedia webpage counts by article        
#> 26 pvt_cdc()                         CDC total and by topic webpage visits      
#> 27 pvt_dengue_sensors()              PAHO dengue digital surveillance sensors (…
#> 28 pvt_ght()                         Google Health Trends health topics search …
#> 29 pvt_meta_norostat()               Metadata for the NoroSTAT endpoint         
#> 30 pvt_norostat()                    CDC NoroSTAT norovirus outbreaks           
#> 31 pvt_quidel()                      Quidel COVID-19 and influenza testing data 
#> 32 pvt_sensors()                     Influenza and dengue digital surveillance …
#> 33 pvt_twitter()                     HealthTweets total and influenza-related t…
```
