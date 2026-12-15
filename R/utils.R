# Miscellaneous helper functions that don't fit into the other files.

#' inserts each string as a bullet at the end of the "Prepare for release" section
#' @keywords internal
release_bullets <- function() {
  c(
    "merge to main",
    "don't use_version('patch') in the next section",
    "`use_version('patch')` is redundant because we do this in PRs",
    "`use_dev_version` is also redundant."
  )
}

#' Warn that a V4 endpoint is being phased out in favor of the V5 API
#' @param fn_name string. Name of the calling function, used to throttle the
#'   warning and to point users at the right place in the migration guide.
#' @keywords internal
warn_v4_sunset <- function(fn_name) {
  cli::cli_warn(
    c(
      "{.fn {fn_name}} uses the V4 Epidata API.",
      "i" = "As of September 22, 2026, V4 no longer receives new data. It still \\
       serves the historical data it already has, but for current data you must use \\
       the V5 endpoints ({.fn epidata_snapshot}, {.fn epidata_archive}, \\
       {.fn epidata_meta}) with an up-to-date epidatr (and epiprocess, if you use it).",
      "i" = "See {.code vignette(\"migration-guide\")} (or {.url \\
       https://cmu-delphi.github.io/epidatr/articles/migration-guide.html}) \\
       for the endpoint, argument, and column mapping."
    ),
    .frequency = "regularly",
    .frequency_id = paste0("epidatr.v4_sunset.", fn_name),
    .class = "epidatr_v4_sunset_warning"
  )
}

#' Note that an endpoint's data source is no longer updated
#' @param fn_name string. Name of the calling function, used to throttle the
#'   note.
#' @keywords internal
note_frozen_endpoint <- function(fn_name) {
  cli::cli_inform(
    c(
      "{.fn {fn_name}} covers a data source that is no longer updated.",
      "i" = "Historical data remains available, but no new data is being ingested.",
      "i" = "See the \"Endpoints kept for historical reference\" section of \\
       {.code vignette(\"migration-guide\")} (or {.url \\
       https://cmu-delphi.github.io/epidatr/articles/migration-guide.html#endpoints-kept-for-historical-reference}) \\
       for details."
    ),
    .frequency = "once",
    .frequency_id = paste0("epidatr.frozen_endpoint.", fn_name)
  )
}

#' List all available Epidata API endpoints
#'
#' @description
#' Fetches a data frame of all Epidata API endpoints that can be accessed using
#' this package, with a brief description.
#'
#' @return A [`tibble::tibble`] of endpoints, with two columns:
#'   \item{Endpoint}{Name of the function for accessing this API endpoint.}
#'   \item{Description}{One-sentence description of the data available at the
#'   endpoint.}
#' @export
#' @importFrom utils help.search
#'
#' @examples
#' avail_endpoints()
avail_endpoints <- function() {
  h <- help.search(
    "endpoint",
    package = "epidatr",
    fields = "concept",
    agrep = FALSE
  )$matches
  tib <- tibble::tibble(
    # printing is much nicer than data.frame
    Endpoint = paste0(h$Name, "()"),
    Description = h$Title
  )
  cli::cli_inform(c(
    "i" = "Data is available for the US only, unless otherwise specified"
  ))
  tib %>% print(n = 50)
}

#' Filter a data frame by a timeset (vector of dates/epiweeks or EpiRange)
#' @param df data frame to filter
#' @param column name of the column containing time values
#' @param timeset the timeset to filter by
#' @keywords internal
filter_by_timeset <- function(df, column, timeset) {
  if (is.null(timeset) || identical(timeset, "*")) {
    return(df)
  }

  values <- df[[column]]
  # Unparsed (e.g. `disable_data_frame_parsing`) columns are raw strings.
  compare_values <- if (inherits(values, "Date")) values else parse_api_date(values)

  if (inherits(timeset, "EpiRange")) {
    from <- timeset$from
    to <- timeset$to

    if (all(nchar(from) == 8)) {
      from <- parse_api_date(from)
      to <- parse_api_date(to)
    } else if (all(nchar(from) == 6)) {
      # Whole epiweeks, Sunday to Saturday
      from <- parse_api_week(from)
      to <- parse_api_week(to) + 6
    }
    mask <- compare_values >= from & compare_values <= to
  } else {
    if (!inherits(timeset, "Date")) {
      # Handle cases where timeset is a vector of integers or strings
      if (all(nchar(timeset) == 8)) {
        timeset <- parse_api_date(timeset)
      } else if (all(nchar(timeset) == 6)) {
        # Each epiweek matches every day of the week, Sunday to Saturday
        starts <- parse_api_week(timeset)
        timeset <- rep(starts, each = 7) + rep(0:6, times = length(starts))
      }
    }
    mask <- compare_values %in% timeset
  }
  df[mask, ]
}

#' Serialize named key filters into the cast-API `key:value` term string.
#'
#' The backend takes multiple filters per key as repeated `key:value` terms in a
#' single query param, so `list(pcr_target = c("a", "b"), geo_value = "ca")`
#' becomes `"pcr_target:a,pcr_target:b,geo_value:ca"`. Returns `NULL` for no
#' filters.
#' @keywords internal
.serialize_key_filters <- function(key_filters, max_vals = 10L) {
  if (!length(key_filters)) {
    return(NULL)
  }
  if (!rlang::is_named(key_filters)) {
    cli::cli_abort(
      "Every filter must be named, e.g. {.code pcr_target = \"sars-cov-2\"}.",
      class = "epidatr__epidata__unnamed_filter"
    )
  }
  over <- vapply(key_filters, length, integer(1)) > max_vals
  if (any(over)) {
    cli::cli_warn(
      "{.field {names(key_filters)[over]}} {?has/have} more than {max_vals} \\
       values; the request URL may be too long.",
      class = "epidatr__epidata__many_filtered_values"
    )
  }
  # One `key:value` term per value. `as.character` so a typed value (e.g. a Date)
  # serializes as "2024-01-01", not its integer day-count.
  terms <- unlist(mapply(
    function(k, vals) paste0(k, ":", as.character(vals)),
    names(key_filters),
    key_filters,
    SIMPLIFY = FALSE,
    USE.NAMES = FALSE
  ))
  paste(terms, collapse = ",")
}

#' Split comma-joined values (`"sig1, sig2"`) into a clean character vector.
#'
#' Trims whitespace, drops empty items (such as from a trailing comma) and
#' duplicates, and aborts if nothing is left.
#' @param name argument name for error messages.
#' @keywords internal
split_comma_param <- function(name, value) {
  items <- trimws(unlist(strsplit(value, ",", fixed = TRUE)))
  items <- unique(items[items != ""])
  if (length(items) == 0) {
    cli::cli_abort(
      "{.arg {name}} must name at least one value, not {.val {value}}.",
      class = "epidatr__empty_param"
    )
  }
  items
}

#' Format `geo_values` as the cast-API `geo_value` filter.
#' @keywords internal
format_geo_values <- function(geo_values) {
  geo_values <- unlist(geo_values)
  assert_character_param("geo_values", geo_values, required = FALSE)
  if (length(geo_values) == 0 || "*" %in% trimws(unlist(strsplit(geo_values, ",", fixed = TRUE)))) {
    return(NULL)
  }
  paste(geo_values, collapse = ",")
}

#' Diagnose an empty (or partially empty) cast-API result.
#'
#' On a partial result (some rows returned), warns about the indicators/geo_types
#' that returned nothing, noting any that `epidata_meta()` says don't exist.
#' On a fully empty result, errors on an invalid `geo_type`/`indicators` and warns
#' generically otherwise. No-op when `fetch_args$return_empty` is `TRUE`.
#' @param fetched the combined server response (a data frame)
#' @param source,indicators,geo_type the query parameters, for error/warning
#'   messages and for looking up `epidata_meta()`
#' @param fetch_args a `fetch_args` object
#' @keywords internal
.check_cast_empty <- function(
  fetched,
  source,
  indicators,
  geo_type,
  fetch_args
) {
  if (isTRUE(fetch_args$return_empty)) {
    return(invisible(NULL))
  }

  # Unparsed responses can still carry the API's `signal` column name.
  returned <- if ("indicator" %in% names(fetched)) fetched[["indicator"]] else fetched[["signal"]]
  empty_indicators <- setdiff(indicators, returned)
  empty_geo_types <- if ("geo_type" %in% names(fetched)) {
    setdiff(geo_type, fetched[["geo_type"]])
  } else if (nrow(fetched) == 0) {
    geo_type
  } else {
    # Rows came back but carry no geo_type column: per-geo emptiness is unknowable.
    character()
  }
  meta <- NULL
  if (length(empty_indicators) > 0 || length(empty_geo_types) > 0) {
    meta <- tryCatch(
      epidata_meta(source, fetch_args = fetch_args),
      error = function(e) NULL
    )
  }
  bad_indicators <- if (!is.null(meta)) {
    setdiff(empty_indicators, meta$indicators)
  } else {
    character()
  }
  bad_geo_types <- if (!is.null(meta)) {
    setdiff(empty_geo_types, meta$geo_types)
  } else {
    character()
  }

  if (nrow(fetched) > 0) {
    # Partial result: warn about the empty parts, but never discard returned data.
    msg <- c()
    if (length(empty_indicators) > 0) {
      msg <- c(
        msg,
        "!" = "No data returned for indicator{?s} {.val {empty_indicators}}."
      )
    }
    if (length(empty_geo_types) > 0) {
      msg <- c(
        msg,
        "!" = "No data returned for geo_type{?s} {.val {empty_geo_types}}."
      )
    }
    if (length(bad_indicators) > 0) {
      msg <- c(
        msg,
        "x" = "{.val {bad_indicators}} {?is/are} not {?an /}available indicator{?s} for \\
        source {.val {source}}. Available indicators: {.val {meta$indicators}}."
      )
    }
    if (length(bad_geo_types) > 0) {
      msg <- c(
        msg,
        "x" = "{.val {bad_geo_types}} {?is/are} not {?an /}available geo_type{?s} for \\
        source {.val {source}}. Available geo_types: {.val {meta$geo_types}}."
      )
    }
    if (length(msg) > 0) {
      cli::cli_warn(msg, class = "epidatr__empty_indicators")
    }
    return(invisible(NULL))
  }

  # From here, the result is empty: nothing to salvage, so invalid keys are an error.
  if (length(bad_geo_types) > 0) {
    cli::cli_abort(
      "{.val {bad_geo_types}} {?is/are} not {?an /}available geo_type{?s} for source {.val {source}}. \\
       Available geo_types: {.val {meta$geo_types}}.",
      class = "epidatr__epidata__invalid_geo_type"
    )
  }
  if (length(bad_indicators) > 0) {
    cli::cli_abort(
      "{.val {bad_indicators}} {?is/are} not {?an /}available indicator{?s} for source {.val {source}}. \\
       Available indicators: {.val {meta$indicators}}.",
      class = "epidatr__epidata__invalid_indicators"
    )
  }

  msg <- c("Query returned no rows.")
  if (!is.null(meta) && !is.null(meta$reference_time_range)) {
    msg <- c(
      msg,
      "i" = "Source {.val {source}}'s reference_time range: \\
      {meta$reference_time_range$first} to {meta$reference_time_range$latest}."
    )
  }
  cli::cli_warn(msg, class = "epidatr__empty_result")
  invisible(NULL)
}

#' Rename a name in a list or data frame, unless the new name is already taken.
#' @keywords internal
#' @noRd
rename_if_present <- function(x, from, to) {
  nm <- names(x)
  if (from %in% nm && !to %in% nm) {
    names(x)[nm == from] <- to
  }
  x
}

#' Show the `indicator` column as `signal`, for callers that still use `signals`.
#'
#' Does nothing to dry-run calls or unparsed responses.
#' @keywords internal
#' @noRd
indicator_to_signal <- function(x) {
  if (is.data.frame(x)) rename_if_present(x, "indicator", "signal") else x
}

#' Translate cast-API source metadata to the `indicator` vocabulary.
#'
#' The API may call these `signal` or `indicator`. Both are accepted, so the
#' client and the API can change names in either order.
#' @param x one source's metadata list
#' @keywords internal
#' @noRd
normalize_cast_source_meta <- function(x) {
  if (!is.list(x)) {
    return(x)
  }
  x <- rename_if_present(x, "signals", "indicators")
  if (!is.null(x$key_columns)) {
    x$key_columns <- sub("^signal$", "indicator", x$key_columns)
  }
  if (is.list(x$column_types)) {
    x$column_types <- rename_if_present(x$column_types, "signal", "indicator")
  }
  x
}

#' Spell `indicator`/`signal` in a `columns` argument the way the API expects.
#' @keywords internal
#' @noRd
columns_to_api_names <- function(columns) {
  if (is.null(columns)) {
    return(NULL)
  }
  sub("^(indicator|signal)$", api_indicator_param, columns)
}
