# A collection of helper data structures that hold smaller components of API
# requests, such as EpiRanges (which represent date or week ranges) and
# EpidataFieldInfo (which represent metadata about API fields).

#' Specify a range of days or weeks for API requests
#'
#' Specify a date range (in days or epiweeks) for an API request.
#'
#' @param from The first date to request. Can be specified as a `Date` or as an
#'   integer or integer-like string in the format YYYYMMDD for dates or YYYYWW
#'   for epiweeks.
#' @param to The final date to request (inclusive), specified the same way as
#'   `from`.
#' @return An `EpiRange` object.
#' @importFrom checkmate check_integerish check_character check_date assert
#'
#' @details
#' Epiweeks, also known as MMWR weeks number the weeks of the year from 1 to 53,
#' each week spanning from Sunday to Saturday. The numbering is [defined by the
#' CDC](https://ndc.services.cdc.gov/wp-content/uploads/MMWR_Week_overview.pdf).
#'
#' @examples
#' # Represents 2021-01-01 to 2021-01-07, inclusive
#' epirange(20210101, 20210107)
#'
#' # The same, but using Date objects
#' epirange(as.Date("2021-01-01"), as.Date("2021-01-07"))
#'
#' # Represents epiweeks 2 through 4 of 2022, inclusive
#' epirange(202202, 202204)
#' @export
epirange <- function(from, to) {
  assert(
    check_integerish(from, len = 1),
    check_character(from, len = 1),
    check_date(from, len = 1),
    .var.name = "from"
  )
  assert(
    check_integerish(to, len = 1),
    check_character(to, len = 1),
    check_date(to, len = 1),
    .var.name = "to"
  )

  from <- parse_timeset_input(from)
  to <- parse_timeset_input(to)
  if (inherits(from, "Date")) {
    from <- as.numeric(format(from, "%Y%m%d"))
  }
  if (inherits(to, "Date")) {
    to <- as.numeric(format(to, "%Y%m%d"))
  }

  if (nchar(from) != nchar(to)) {
    cli::cli_abort(
      c(
        "{.arg from} and {.arg to} must be the same format.",
        "x" = "{.arg from} is {from} and {.arg to} is {to}."
      ),
      class = "epidatr__epirange_format_mismatch"
    )
  }

  if (to < from) {
    t <- from
    from <- to
    to <- t
  }

  structure(list(from = from, to = to), class = "EpiRange")
}

#' helper to convert an epirange from week to day or vice versa
#'
#' @keywords internal
reformat_epirange <- function(epirange, to_type = c("day", "week")) {
  to_type <- match.arg(to_type)

  # Day format -> week
  if (nchar(epirange$from) == 8 && to_type == "week") {
    return(
      epirange(date_to_epiweek(epirange$from), date_to_epiweek(epirange$to))
    )
    # Week format -> day
  } else if (nchar(epirange$from) == 6 && to_type == "day") {
    return(
      epirange(parse_api_week(epirange$from), parse_api_week(epirange$to))
    )
  }

  return(epirange)
}

#' @export
print.EpiRange <- function(x, ...) {
  if (nchar(x$from) == 8) {
    date_type <- "Days" # nolint: object_usage_linter
    x$from <- as.Date(as.character(x$from), "%Y%m%d")
    x$to <- as.Date(as.character(x$to), "%Y%m%d")
  } else if (nchar(x$from) == 6) {
    date_type <- "Epiweeks" # nolint: object_usage_linter
    x$from <- paste0(
      substr(x$from, 1, 4),
      "w",
      substr(x$from, 5, 6)
    )
    x$to <- paste0(
      substr(x$to, 1, 4),
      "w",
      substr(x$to, 5, 6)
    )
  }

  cli::cli_h1("<EpiRange> object:")
  cli::cli_bullets(
    "{date_type} from {x$from} to {x$to}"
  )
}

#' Timeset formats for specifying dates
#'
#' Many API calls accept timesets to specify the time ranges of data being
#' requested. Timesets can be specified with `epirange()`, as `Date` objects, or
#' with wildcards.
#'
#' Timesets are not special R types; the term simply describes any value that is
#' accepted by epidatr to specify the time value of an epidata query:
#'
#' - Dates: `Date` instances.
#' - Date strings or integers: Strings or integers in the format YYYYMMDD.
#' - Epiweeks: Strings or integers in the format YYYYWW, where WW is the epiweek
#'   number.
#' - EpiRanges: A range returned by `epirange()`.
#' - Wildcard: The string `"*"`, which requests all available time values.
#'
#' Refer to the specific endpoint documentation for guidance on using dates vs
#' weeks. Most endpoints support only one or the other. Some (less commonly
#' used) endpoints may not accept the `"*"` wildcard, but this can be simulated
#' with a large `epirange()`.
#'
#' @examples
#' # A single day, as a Date, an integer, or a string (all mean 2021-03-04)
#' as.Date("2021-03-04")
#' 20210304
#' "20210304"
#'
#' # Several days: a vector of dates
#' as.Date(c("2021-03-04", "2021-03-06"))
#'
#' # Every day from 2021-03-01 to 2021-03-07, inclusive
#' epirange(20210301, 20210307)
#'
#' # A single epiweek (week 9 of 2021), and a vector of epiweeks
#' 202109
#' c(202109, 202111)
#'
#' # Epiweeks 9 through 12 of 2021, inclusive
#' epirange(202109, 202112)
#'
#' # All available times (not accepted by every endpoint)
#' "*"
#'
#' # Use one kind (days or weeks) per parameter; most endpoints accept only one.
#' # To convert dates to epiweeks, use `MMWRweek::MMWRweek()`.
#' @name timeset
NULL

#' Add metadata to an epidata_field
#'
#' This function annotates the type of the returned API field. This is used
#' by `parse_value` downstream to determine how to convert the returned data.
#'
#' @param name The name of the field.
#' @param type The type of the field ("text", "int", "float", etc.).
#' @param description A description of the field's content.
#' @param categories Categories for the field, if applicable.
#' @keywords internal
create_epidata_field_info <- function(
  name,
  type,
  description = "",
  categories = c()
) {
  checkmate::assert_character(name, len = 1)
  checkmate::assert_character(type, len = 1)
  checkmate::assert_subset(
    type,
    c(
      "text",
      "int",
      "float",
      "date",
      "timestamp",
      "datetimetz",
      "epiweek",
      "categorical",
      "bool"
    )
  )
  checkmate::assert_character(description, len = 1)
  structure(
    list(
      name = name,
      type = type,
      description = description,
      categories = categories
    ),
    class = "EpidataFieldInfo"
  )
}

#' @export
print.EpidataFieldInfo <- function(x, ...) {
  cli::cli_h1("<EpidataFieldInfo> object:")
  # Print all non-class fields.
  cli::cli_dl(x[attr(x, "names")])
}

#' Parse data returned by the API
#'
#' This function uses the metadata annotations to determine how to parse the incoming data.
#' The data annotation refers to the received API type, rather than the target R type.
#'
#' @param info The `EpidataFieldInfo` object for the field.
#' @param value The value to parse.
#' @param disable_date_parsing If TRUE, disable automatic date parsing.
#' @param reference_week_day The reference day for epiweek conversion (default 1).
#' @return The parsed value.
#' @keywords internal
#' @importFrom stats na.omit
parse_value <- function(
  info,
  value,
  disable_date_parsing = FALSE,
  reference_week_day = 1
) {
  stopifnot(inherits(info, "EpidataFieldInfo"))

  if (is.null(value)) {
    return(value)
  } else if (info$type == "date" && !disable_date_parsing && !inherits(value, "Date")) {
    return(parse_api_date(value))
  } else if (
    info$type == "timestamp" &&
      !disable_date_parsing &&
      !inherits(value, "POSIXt")
  ) {
    return(parse_api_timestamp_to_datetime(value))
  } else if (
    info$type == "datetimetz" &&
      !disable_date_parsing &&
      !inherits(value, "POSIXt")
  ) {
    return(parse_date_or_datetimetz(value))
  } else if (info$type == "epiweek" && !disable_date_parsing && !inherits(value, "Date")) {
    return(parse_api_week(value, reference_week_day = reference_week_day))
  } else if (info$type == "bool") {
    return(as.logical(value))
  } else if (info$type == "int") {
    # Int doesn't have enough capacity to store some weekly `pub_wiki` values.
    value <- as.double(value)
    if (any(na.omit(value != round(value)))) {
      cli::cli_warn(
        c(
          "Values in {info$name} were expected to be integers but contain a decimal component",
          "i" = "Decimal components are returned as-is"
        ),
        class = "epidatr__int_nonzero_decimal_digits"
      )
    }

    return(value)
  } else if (info$type == "float") {
    return(as.double(value))
  } else if (info$type == "categorical") {
    unknown <- setdiff(unique(value[!is.na(value)]), info$categories)
    if (length(unknown) > 0) {
      cli::cli_warn(
        c(
          "Unknown categorical {cli::qty(length(unknown))}value{?s} in {.field {info$name}}: {.val {unknown}}",
          "i" = "Keeping them as extra factor levels"
        ),
        class = "epidatr__unknown_category"
      )
    }
    return(factor(value, levels = c(info$categories, unknown)))
  } else if (info$type == "text") {
    # An all-NA JSON column arrives as logical; keep the promised type.
    return(as.character(value))
  }
  value
}

#' @importFrom purrr map_chr
parse_data_frame <- function(
  epidata_call,
  df,
  disable_date_parsing = FALSE,
  reference_week_day = 1,
  warn_missing_meta = TRUE,
  warn_dropped_meta = FALSE
) {
  stopifnot(inherits(epidata_call, "epidata_call"))
  meta <- epidata_call$meta
  df <- as.data.frame(df)

  if (length(meta) == 0) {
    return(df)
  }

  meta_field_names <- map_chr(meta, "name")
  # The API may name this column `signal` or `indicator`; we use `indicator`.
  if ("indicator" %in% meta_field_names && !"signal" %in% meta_field_names) {
    df <- rename_if_present(df, "signal", "indicator")
  }
  missing_fields <- setdiff(names(df), meta_field_names)
  if (warn_missing_meta && length(missing_fields) != 0) {
    cli::cli_warn(
      c(
        "Not all return columns are specified as expected epidata fields",
        "i" = "Unspecified fields {missing_fields} may need to be manually converted to more appropriate classes"
      ),
      class = "epidatr__missing_meta_fields"
    )
  }

  dropped_fields <- setdiff(meta_field_names, names(df))
  if (warn_dropped_meta && nrow(df) > 0 && length(dropped_fields) != 0) {
    cli::cli_warn(
      c(
        "Expected {cli::qty(length(dropped_fields))}field{?s} {.val {dropped_fields}} {?was/were} not in the response",
        "i" = "The API may have changed, or `fields` may have excluded them"
      ),
      class = "epidatr__dropped_meta_fields"
    )
  }

  columns <- colnames(df)
  for (i in seq_along(meta)) {
    info <- meta[[i]]
    if (info$name %in% columns) {
      df[[info$name]] <- parse_value(
        info,
        df[[info$name]],
        disable_date_parsing = disable_date_parsing,
        reference_week_day = reference_week_day
      )
    }
  }
  df
}

#' Converts a date (integer or character) to an epiweek
#' @param value date (integer or character, with format YYYYMMDD) to be converted to an epiweek
#' @return an integer representing an epiweek, in the format YYYYWW
#' @importFrom MMWRweek MMWRweek
#' @keywords internal
date_to_epiweek <- function(value) {
  date_components <- MMWRweek::MMWRweek(parse_api_date(value))
  as.numeric(paste0(
    date_components$MMWRyear,
    # Pad with zeroes up to 2 digits (x -> 0x)
    formatC(date_components$MMWRweek, width = 2, flag = 0)
  ))
}

#' @keywords internal
parse_api_date <- function(value) {
  value_char <- as.character(value)
  formats <- c("%Y%m%d", "%m%d%Y", "%Y-%m-%d", "%Y/%m/%d")
  res <- as.Date(rep(NA, length(value_char)))

  # as.Date(..., tryFormats = ...) assumes that all elements in value share the
  # same format, which can lead to NA or errors. This implementation does not
  # assume that all elements share the same format.
  for (fmt in formats) {
    is_missing <- is.na(res) & !is.na(value_char)
    if (!any(is_missing)) {
      break
    }
    attempt <- suppressWarnings(as.Date(value_char[is_missing], format = fmt))
    res[is_missing] <- attempt
  }
  res
}

#' @keywords internal
parse_api_timestamp_to_datetime <- function(value) {
  as.POSIXct(as.numeric(value), origin = "1970-01-01")
}

#' Parses a cast-API UTC timestamp string to a `POSIXct`
#'
#' Accepts ISO 8601 (e.g. "2025-10-16T13:45:00Z") and the Postgres text form
#' (e.g. "2025-10-16 13:45:00.123456+00"), with or without fractional seconds.
#' Values with an offset other than UTC give `NA`.
#' @keywords internal
parse_api_datetimetz <- function(value) {
  value <- sub(" ", "T", as.character(value), fixed = TRUE)
  value <- sub("(\\+00(:?00)?|Z)$", "Z", value)
  as.POSIXct(value, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
}

#' Parses a cast-API report time, which is either a UTC timestamp or a bare
#' date
#'
#' Timestamps go through [parse_api_datetimetz()] to a UTC `POSIXct`. Anything
#' else (e.g. "2025-10-16" or "20251016") goes through `parse_api_date()` to a
#' `Date`. The first non-missing value decides the parser for the whole vector.
#' @keywords internal
parse_date_or_datetimetz <- function(value) {
  first <- value[match(FALSE, is.na(value))]
  if (is.na(first) || !is.na(parse_api_datetimetz(first))) {
    parse_api_datetimetz(value)
  } else {
    parse_api_date(value)
  }
}

#' parse_api_week converts an integer to a date
#' @param value value to be converted to an epiweek
#' @param reference_week_day the day of the week to use as the reference day. Defaults to Sunday.
#' @return a date
#' @importFrom MMWRweek MMWRweek2Date
#' @keywords internal
parse_api_week <- function(value, reference_week_day = 1) {
  # Guard against empty input (e.g. header-only CSVs)
  if (length(value) == 0) {
    return(as.Date(numeric(0), origin = "1970-01-01"))
  }
  v <- as.integer(value)
  years <- floor(v / 100)
  weeks <- v - (years * 100)
  # Guard against NAs
  if (any(is.na(years)) || any(is.na(weeks))) {
    # If the input contains NAs or invalid formats,
    # fall back to returning NA dates.
    res <- as.Date(rep(NA, length(v)))
    valid <- !is.na(years) & !is.na(weeks)
    if (any(valid)) {
      res[valid] <- MMWRweek::MMWRweek2Date(
        years[valid],
        weeks[valid],
        MMWRday = reference_week_day
      )
    }
    return(res)
  }
  MMWRweek::MMWRweek2Date(years, weeks, MMWRday = reference_week_day)
}
