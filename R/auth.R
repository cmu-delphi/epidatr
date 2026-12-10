#' Get and set API and access keys
#'
#' Get and set the API key used to make requests to the Epidata API. Without a
#' key, requests may be subject to rate limits and other limitations.
#' An access key is required to be able to access certain non-public indicators.
#'
#' We recommend you register for an API key. While most endpoints are available
#' without one, there are [limits on API usage for anonymous
#' users](https://cmu-delphi.github.io/delphi-epidata/api/api_keys.html),
#' including a rate limit (for V5, 60 requests/hour, plus 5 requests/minute for
#' [epidata_archive()] and 3 requests/minute for [epidata_snapshot()]; see the
#' [V5 documentation](https://cmu-delphi.github.io/delphi-epidata/api/v5.html#authentication-and-rate-limits)).
#' If you regularly request large amounts of data,
#' please consider [registering for an API
#' key](https://api.delphi.cmu.edu/epidata/admin/registration_form).
#'
#' API keys are strings read from the environment variable `DELPHI_EPIDATA_KEY`.
#' We recommend setting your key with `save_api_key()`, which will open your
#' `.Renviron` file in a text editor. You will need to write
#' `DELPHI_EPIDATA_KEY=yourkeyhere` (without quotes) in the file and save it.
#' Once the `.Renviron` file has been saved as instructed, it will be read
#' automatically when you start future R sessions
#' (see [`?Startup`][base::Startup] for details on `.Renviron` files).
#' Alternatively, you can modify the environment variable at the command line
#' before/while launching R, or inside an R session with [`Sys.setenv()`],
#' but these will not persist across sessions.
#'
#' The key is stored as plain text, so treat the `.Renviron` file like a
#' password: if it lives in a project directory, make sure it is excluded from
#' version control (e.g. by listing `.Renviron` in `.gitignore`). If you would
#' rather not keep the key in a file, you can read it from an encrypted store
#' such as the \pkg{keyring} package and pass it to [Sys.setenv()] in your
#' `.Rprofile`.
#'
#' Once an API key is set, it is automatically used for all requests made by
#' functions in this package.
#'
#' @return For `get_api_key()`, returns the current API key as a string, or
#'   `""` if none is set.
#'
#' @references
#' - [Delphi Epidata API Keys
#'   documentation](https://cmu-delphi.github.io/delphi-epidata/api/api_keys.html).
#' - [Delphi Epidata API registration
#'   form](https://api.delphi.cmu.edu/epidata/admin/registration_form).
#'
#' @export
get_api_key <- function() {
  key <- Sys.getenv("DELPHI_EPIDATA_KEY", unset = "")
  if (key != "") {
    return(key)
  }

  cli::cli_warn(
    c(
      "No API key found. Anonymous V5 access is limited to 60 requests/hour, with
       additional limits of 5 requests/minute on archive queries and 3 requests/minute
       on snapshot queries. Some endpoints also require a key.",
      "i" = "See {.help save_api_key} for details on obtaining and setting API keys."
    ),
    .frequency = "regularly",
    .frequency_id = "delphi.epidata.key"
  )
  return("")
}

#' @rdname get_api_key
#' @export
save_api_key <- function() {
  cli::cli_inform(
    c(
      "i" = "This function will open your {.code .Renviron} file in a text editor. You will need to
      write {.code DELPHI_EPIDATA_KEY=yourkeyhere} (without quotes) in the file and save it. If the editor
      does not open, you will need to edit the file manually.",
      "i" = "Press enter to continue."
    )
  )
  readline()

  # Prefer a project-level .Renviron in the working directory; fall back to
  # the user-level one R reads at startup (see ?Startup).
  if (file.exists(".Renviron")) {
    path <- ".Renviron"
  } else {
    path <- path.expand(file.path("~", ".Renviron"))
    if (!file.exists(path)) {
      file.create(path)
    }
  }
  utils::file.edit(path)

  if (path == ".Renviron") {
    cat("\n\n")
    cli::cli_inform(
      c(
        "i" = "Your project {.code .Renviron} file has been updated. Make sure not to share this
        file (add it to .gitignore or equivalents)."
      )
    )
  }
  cli::cli_inform(c("i" = "Restart R for the change to take effect."))
}

#' Get access keys
#'
#' @details Access keys are keys (strings) needed to access non-publically accessible data in Epidata v5.
#' An access key can be passed to a request via the `fetch_args_list` function,
#' or read from the environment variable `DELPHI_EPIDATA_ACCESS_KEY`.
#'
#' You can modify the environment variable at the command line
#' before/while launching R, or inside an R session with [`Sys.setenv()`],
#' but these will not persist across sessions.
#'
#' If an access key is provided as an environment variable, it is automatically used for all
#' requests made by functions in this package.
#'
#' When using an access key, an API key (`DELPHI_EPIDATA_KEY`) is still required to avoid rate limits.
#'
#' @return For `get_access_key()`, returns the current access key as a string, or
#'   `""` if none is set as an environment variable.
#'
#' @references
#' - [Delphi Epidata access key request
#'   form](https://docs.google.com/forms/d/e/1FAIpQLScqgT1fKZr5VWBfsaSp-DNaN03aV6EoZU4YljIzHJ1Wl_zmtg/viewform).
#'
#' @rdname get_api_key
#' @export
get_access_key <- function() {
  key <- Sys.getenv("DELPHI_EPIDATA_ACCESS_KEY", unset = "")
  if (key != "") {
    return(key)
  }

  cli::cli_warn(
    c(
      "No access key found. You will not be able to access private sources"
    ),
    .frequency = "once",
    .frequency_id = "delphi.epidata.access.key"
  )
  return("")
}
