# Wrappers for the cast-API (v5) nowcast routes under `nowcast/`.

nowcast_data_meta <- list(
  create_epidata_field_info("artifact_id", "text"),
  create_epidata_field_info("nowcaster", "text"),
  create_epidata_field_info("report_time", "datetimetz"),
  create_epidata_field_info("reference_time", "date"),
  create_epidata_field_info("horizon", "int"),
  create_epidata_field_info("geo_type", "text"),
  create_epidata_field_info("geo_value", "text"),
  create_epidata_field_info("signal", "text"),
  create_epidata_field_info("output_type", "text"),
  # Quantile levels, or empty for point outputs such as "mean".
  create_epidata_field_info("output_type_id", "text"),
  create_epidata_field_info("value", "float")
)

#' Format `artifact_id` for the nowcast routes.
#'
#' `"all"` and `""` both mean every artifact; the API spells that as `""`.
#' @keywords internal
format_artifact_id <- function(artifact_id) {
  assert_character_param("artifact_id", artifact_id)
  if (identical(artifact_id, "all") || identical(artifact_id, "")) {
    return("")
  }
  paste(split_comma_param("artifact_id", artifact_id), collapse = ",")
}

#' Key of the default artifacts that a nowcast call resolves against.
#'
#' For `artifact_id = "recommended"` (or `"default"`), the API uses its current
#' default artifacts, not the defaults as of the requested version. So a cached
#' response is valid only while these defaults stay the same.
#' @return A string, or `NULL` for calls that do not use the defaults.
#' @keywords internal
nowcast_defaults_key <- function(epidata_call, fetch_args) {
  url <- httr2::url_parse(epidata_call$request$url)
  uses_defaults <- grepl("/nowcast/(snapshot|archive)/$", url$path) &&
    isTRUE(url$query$artifact_id %in% c("recommended", "default"))
  if (!uses_defaults) {
    return(NULL)
  }
  defaults <- epidata_nowcast_meta(
    url$query$source,
    signals = url$query$signal,
    artifact_id = "default",
    fetch_args = fetch_args_list(
      timeout_seconds = fetch_args$timeout_seconds,
      access_key = fetch_args$access_key
    )
  )
  paste(sort(paste(defaults$signal, defaults$geo_type, defaults$artifact_id, sep = "|")), collapse = ",")
}

#' Shared request builder for the nowcast snapshot and archive routes.
#' @param version_params the route-specific versioning param, as a named list.
#' @keywords internal
nowcast_data_call <- function(
  endpoint,
  version_params,
  source,
  signals,
  geo_type,
  geo_values,
  reference_time,
  horizon,
  artifact_id,
  columns,
  fetch_args
) {
  assert_character_param("source", source, len = 1)
  assert_character_param("signals", signals)
  assert_character_param("geo_type", geo_type, len = 1, required = FALSE)
  assert_integerish_param("horizon", horizon, required = FALSE)
  assert_character_param("columns", columns, required = FALSE)
  create_epidata_call(
    endpoint = endpoint,
    params = c(
      list(
        source = source,
        signal = split_comma_param("signals", signals),
        geo_type = geo_type,
        geo_value = format_geo_values(geo_values),
        reference_times = format_time_filter(reference_time, "reference_time"),
        horizon = horizon,
        artifact_id = format_artifact_id(artifact_id),
        columns = columns,
        limit = fetch_args$limit
      ),
      version_params
    ),
    meta = nowcast_data_meta,
    api_version = "cast",
    response_format = "csv"
  ) %>%
    fetch(fetch_args = fetch_args)
}

#' Nowcast snapshot and archive queries
#'
#' @description
#' Fetch Delphi's nowcasts of signals that are still being revised, from the
#' cast-API (v5).
#' Each row is one output (such as a quantile) of one nowcast, made on
#' `report_time` for `reference_time`, with `horizon` the offset between them.
#'
#' - `epidata_nowcast_snapshot` returns only the latest nowcast run as of
#'   `snapshot_date`.
#' - `epidata_nowcast_archive` returns every nowcast run, filtered by
#'   `report_time`.
#'
#' Each nowcaster configuration has an `artifact_id`.
#' Use [epidata_nowcast_meta()] to find the available signals and artifacts.
#'
#' @inheritParams cast_api_queries
#' @param source string. The nowcast source, one of `"nhsn"`, `"nssp"`,
#'   `"claims_inpatient"`, or `"claims_outpatient"`.
#' @param signals character vector. One or more signals to query; comma-joined
#'   strings are also accepted.
#' @param geo_type string or `NULL`. One geography type (e.g. `"state"`).
#'   `NULL` (default) returns all geography types.
#' @param horizon integer vector or `NULL`. Horizons to return, in days or
#'   weeks to match the signal (e.g. `c(0, -1, -2)`). `NULL` (default) returns
#'   all horizons.
#' @param artifact_id character vector. Which nowcaster configurations to
#'   return. `"recommended"` (default), or its alias `"default"`, returns the
#'   default artifact of each signal and geo type. `"all"` (or `""`) returns
#'   every artifact. Otherwise, one or more 16-character hex artifact IDs.
#' @param columns character vector or `NULL`. Columns to return. `NULL`
#'   (default) returns all columns.
#' @return A [`tibble::tibble`] in long format, with columns `artifact_id`,
#'   `nowcaster`, `report_time`, `reference_time`, `horizon`, `geo_type`,
#'   `geo_value`, `signal`, `output_type`, `output_type_id`, and `value`.
#'
#' @section Caching:
#' The API picks the `"recommended"` artifacts from its current defaults, not
#' from the defaults as of the requested version.
#' So a cached call with `artifact_id = "recommended"` stores the defaults it
#' used, and a later read makes one [epidata_nowcast_meta()] request to check
#' that they are the same before it uses the cache.
#'
#' @seealso [epidata_nowcast_meta()], [epidata_nowcast_runs()], [epirange()]
#' @examples
#' \dontrun{
#' epidata_nowcast_snapshot(
#'   source = "nhsn",
#'   signals = "confirmed_admissions_flu_ew",
#'   geo_type = "state",
#'   geo_values = "pa",
#'   horizon = c(0, -1)
#' )
#' }
#' @keywords endpoint
#' @name nowcast_queries
NULL

#' @rdname nowcast_queries
#' @export
epidata_nowcast_snapshot <- function(
  source,
  signals,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  snapshot_date = NULL,
  columns = NULL,
  fetch_args = fetch_args_list()
) {
  assert_report_time_param("snapshot_date", snapshot_date, len = 1, required = FALSE)
  nowcast_data_call(
    endpoint = "nowcast/snapshot/",
    version_params = list(snapshot_date = format_report_time_bound(snapshot_date)),
    source = source,
    signals = signals,
    geo_type = geo_type,
    geo_values = geo_values,
    reference_time = reference_time,
    horizon = horizon,
    artifact_id = artifact_id,
    columns = columns,
    fetch_args = fetch_args
  )
}

#' @rdname nowcast_queries
#' @export
epidata_nowcast_archive <- function(
  source,
  signals,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  report_time = "*",
  columns = NULL,
  fetch_args = fetch_args_list()
) {
  nowcast_data_call(
    endpoint = "nowcast/archive/",
    version_params = list(
      report_time_query = format_time_filter(report_time, "report_time", bare_dates = FALSE)
    ),
    source = source,
    signals = signals,
    geo_type = geo_type,
    geo_values = geo_values,
    reference_time = reference_time,
    horizon = horizon,
    artifact_id = artifact_id,
    columns = columns,
    fetch_args = fetch_args
  )
}

#' Nowcast model registry
#'
#' @description
#' Describe the nowcaster configurations ("artifacts") behind the nowcasts
#' returned by [epidata_nowcast_snapshot()] and [epidata_nowcast_archive()].
#'
#' - `epidata_nowcast_meta` returns one row per artifact and recommendation of
#'   it, aggregated over all its training runs. An artifact recommended for
#'   two geo types has two rows.
#' - `epidata_nowcast_runs` returns one row per training run.
#'
#' @inheritParams nowcast_queries
#' @param nowcaster string. Nowcaster name (e.g. `"autodelphirf"`).
#'   `"recommended"` (default) does not filter on the nowcaster.
#' @param signals character vector or `NULL`. Signals to return. `NULL`
#'   (default) returns all signals of the source.
#' @param artifact_id character vector. `"recommended"` (default) returns the
#'   recommended artifact of each nowcaster and signal. `"default"` returns
#'   only the artifacts that the data functions use for `"recommended"`.
#'   `"all"` (or `""`) returns every artifact. Otherwise, one or more
#'   16-character hex artifact IDs.
#' @param ... Named filters on keys in the artifact `params`, such as
#'   `training_days = c(189, 365)`. Each key accepts one or more values
#'   (matched as OR).
#' @param columns character vector or `NULL`. Columns to return. `NULL`
#'   (default) returns `nowcaster`, `source`, `signal`, `artifact_id`,
#'   `created_at`, `obsolete_at`, `train_data_start`, and `train_data_end`.
#'   `run_id`, `params` (a JSON string), and `data_hash` are also available.
#' @inheritParams .epidatr_shared_params
#' @return A [`tibble::tibble`]. For `epidata_nowcast_meta`, `geo_type` is the
#'   geo type that a recommendation applies to (`NA` for all other geo types,
#'   or for an artifact that is not recommended), `is_default` tells if the
#'   data functions use it for `"recommended"`, and `params` is a list-column
#'   of the nowcaster parameters of each artifact.
#' @seealso [nowcast_queries]
#' @examples
#' \dontrun{
#' epidata_nowcast_meta("nhsn")
#' epidata_nowcast_runs("nhsn", artifact_id = "all")
#' }
#' @keywords endpoint
#' @export
epidata_nowcast_meta <- function(
  source,
  ...,
  nowcaster = "recommended",
  signals = NULL,
  artifact_id = "recommended",
  fetch_args = fetch_args_list()
) {
  assert_character_param("source", source, len = 1)
  assert_character_param("nowcaster", nowcaster, len = 1)
  assert_character_param("signals", signals, required = FALSE)
  call <- create_epidata_call(
    endpoint = "nowcast/metadata/",
    params = list(
      source = source,
      nowcaster = nowcaster,
      signal = if (!is.null(signals)) split_comma_param("signals", signals),
      artifact_id = format_artifact_id(artifact_id),
      param_keys = .serialize_key_filters(rlang::list2(...))
    ),
    meta = list(
      create_epidata_field_info("nowcaster", "text"),
      create_epidata_field_info("source", "text"),
      create_epidata_field_info("signal", "text"),
      create_epidata_field_info("artifact_id", "text"),
      create_epidata_field_info("first_run_time", "datetimetz"),
      create_epidata_field_info("latest_run_time", "datetimetz"),
      create_epidata_field_info("first_train_data", "date"),
      create_epidata_field_info("latest_train_data", "date"),
      create_epidata_field_info("run_count", "int"),
      create_epidata_field_info("geo_type", "text"),
      create_epidata_field_info("is_default", "bool")
    ),
    api_version = "cast",
    response_format = "json"
  )
  res <- request_epidata(call, fetch_args = fetch_args, simplify = FALSE)
  if (fetch_args$dry_run || fetch_args$disable_data_frame_parsing) {
    return(res)
  }
  # Simplifying would spread the nested `params` objects over many columns,
  # so build the scalar columns by hand and keep `params` as a list-column.
  scalar_names <- purrr::map_chr(call$meta, "name")
  df <- tibble::as_tibble(lapply(
    rlang::set_names(scalar_names),
    function(name) {
      vapply(
        res,
        function(record) if (is.null(record[[name]])) NA_character_ else as.character(record[[name]]),
        character(1)
      )
    }
  ))
  df <- parse_data_frame(
    call,
    df,
    fetch_args$disable_date_parsing,
    warn_missing_meta = FALSE
  ) %>%
    tibble::as_tibble()
  df$params <- purrr::map(res, "params")
  df
}

#' @rdname epidata_nowcast_meta
#' @export
epidata_nowcast_runs <- function(
  source,
  ...,
  nowcaster = "recommended",
  artifact_id = "recommended",
  columns = NULL,
  fetch_args = fetch_args_list()
) {
  assert_character_param("source", source, len = 1)
  assert_character_param("nowcaster", nowcaster, len = 1)
  assert_character_param("columns", columns, required = FALSE)
  create_epidata_call(
    endpoint = "nowcast/metadata/runs/",
    params = list(
      source = source,
      nowcaster = nowcaster,
      artifact_id = format_artifact_id(artifact_id),
      param_keys = .serialize_key_filters(rlang::list2(...)),
      columns = columns,
      limit = fetch_args$limit
    ),
    meta = list(
      create_epidata_field_info("run_id", "int"),
      create_epidata_field_info("nowcaster", "text"),
      create_epidata_field_info("source", "text"),
      create_epidata_field_info("signal", "text"),
      create_epidata_field_info("artifact_id", "text"),
      create_epidata_field_info("params", "text"),
      create_epidata_field_info("created_at", "datetimetz"),
      create_epidata_field_info("obsolete_at", "datetimetz"),
      create_epidata_field_info("train_data_start", "date"),
      create_epidata_field_info("train_data_end", "date"),
      create_epidata_field_info("data_hash", "text")
    ),
    api_version = "cast",
    response_format = "csv"
  ) %>%
    fetch(fetch_args = fetch_args)
}
