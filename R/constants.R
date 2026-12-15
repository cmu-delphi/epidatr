http_headers <- list("Accept-Encoding" = "gzip")
global_base_url <- "https://api.delphi.cmu.edu/epidata/"
cast_base_url <- "https://delphi.cmu.edu/epidata/v5/"
# The cast-API still takes `signal=` as the query parameter for indicators.
# Change this to "indicator" once the API accepts that name.
api_indicator_param <- "signal"
