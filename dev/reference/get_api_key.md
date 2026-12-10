# Get and set API and access keys

Get and set the API key used to make requests to the Epidata API.
Without a key, requests may be subject to rate limits and other
limitations. An access key is required to be able to access certain
non-public indicators.

## Usage

``` r
get_api_key()

save_api_key()

get_access_key()
```

## Value

For `get_api_key()`, returns the current API key as a string, or `""` if
none is set.

For `get_access_key()`, returns the current access key as a string, or
`""` if none is set as an environment variable.

## Details

We recommend you register for an API key. While most endpoints are
available without one, there are [limits on API usage for anonymous
users](https://cmu-delphi.github.io/delphi-epidata/api/api_keys.html),
including a rate limit (for V5, 60 requests/hour, plus 5 requests/minute
for
[`epidata_archive()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md)
and 3 requests/minute for
[`epidata_snapshot()`](https://cmu-delphi.github.io/epidatr/dev/reference/cast_api_queries.md);
see the [V5
documentation](https://cmu-delphi.github.io/delphi-epidata/api/v5.html#authentication-and-rate-limits)).
If you regularly request large amounts of data, please consider
[registering for an API
key](https://api.delphi.cmu.edu/epidata/admin/registration_form).

API keys are strings read from the environment variable
`DELPHI_EPIDATA_KEY`. We recommend setting your key with
`save_api_key()`, which will open your `.Renviron` file in a text
editor. You will need to write `DELPHI_EPIDATA_KEY=yourkeyhere` (without
quotes) in the file and save it. Once the `.Renviron` file has been
saved as instructed, it will be read automatically when you start future
R sessions (see [`?Startup`](https://rdrr.io/r/base/Startup.html) for
details on `.Renviron` files). Alternatively, you can modify the
environment variable at the command line before/while launching R, or
inside an R session with
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html), but these will
not persist across sessions.

The key is stored as plain text, so treat the `.Renviron` file like a
password: if it lives in a project directory, make sure it is excluded
from version control (e.g. by listing `.Renviron` in `.gitignore`). If
you would rather not keep the key in a file, you can read it from an
encrypted store such as the keyring package and pass it to
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html) in your
`.Rprofile`.

Once an API key is set, it is automatically used for all requests made
by functions in this package.

Access keys are keys (strings) needed to access non-publically
accessible data in Epidata v5. An access key can be passed to a request
via the `fetch_args_list` function, or read from the environment
variable `DELPHI_EPIDATA_ACCESS_KEY`.

You can modify the environment variable at the command line before/while
launching R, or inside an R session with
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html), but these will
not persist across sessions.

If an access key is provided as an environment variable, it is
automatically used for all requests made by functions in this package.

When using an access key, an API key (`DELPHI_EPIDATA_KEY`) is still
required to avoid rate limits.

## References

- [Delphi Epidata API Keys
  documentation](https://cmu-delphi.github.io/delphi-epidata/api/api_keys.html).

- [Delphi Epidata API registration
  form](https://api.delphi.cmu.edu/epidata/admin/registration_form).

&nbsp;

- [Delphi Epidata access key request
  form](https://docs.google.com/forms/d/e/1FAIpQLScqgT1fKZr5VWBfsaSp-DNaN03aV6EoZU4YljIzHJ1Wl_zmtg/viewform).
