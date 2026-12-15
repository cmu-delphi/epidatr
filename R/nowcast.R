# Wrappers for the cast-API (v5) nowcast routes under `nowcast/`.

nowcast_data_meta <- list(
  create_epidata_field_info("artifact_id", "text"),
  create_epidata_field_info("nowcaster", "text"),
  create_epidata_field_info("report_time", "datetimetz"),
  create_epidata_field_info("reference_time", "date"),
  create_epidata_field_info("horizon", "int"),
  create_epidata_field_info("geo_type", "text"),
  create_epidata_field_info("geo_value", "text"),
  create_epidata_field_info("indicator", "text"),
  create_epidata_field_info("output_type", "text"),
  # Quantile levels, or empty for point outputs such as "mean".
  create_epidata_field_info("output_type_id", "text"),
  create_epidata_field_info("value", "float")
)

#' Format `artifact_id` for the nowcast routes, as one comma-separated string.
#' @keywords internal
format_artifact_id <- function(artifact_id) {
  assert_character_param("artifact_id", artifact_id)
  paste(split_comma_param("artifact_id", artifact_id), collapse = ",")
}

#' Key of the recommended artifacts that a nowcast call resolves against.
#'
#' For `artifact_id = "recommended"`, the API uses its current recommended
#' artifacts across all nowcasters, not the recommendations as of the requested
#' version. So a cached response is valid only while these recommendations stay
#' the same.
#' @return A string, or `NULL` for calls that do not use the recommendations.
#' @keywords internal
nowcast_recommended_key <- function(epidata_call, fetch_args) {
  url <- httr2::url_parse(epidata_call$request$url)
  uses_recommended <- grepl("/nowcast/(snapshot|archive)/$", url$path) &&
    identical(url$query$artifact_id, "recommended")
  if (!uses_recommended) {
    return(NULL)
  }
  recommended <- epidata_nowcast_meta(
    url$query$source,
    indicators = url$query[[api_indicator_param]],
    fetch_args = fetch_args_list(
      timeout_seconds = fetch_args$timeout_seconds,
      access_key = fetch_args$access_key
    )
  )
  paste(sort(paste(recommended$indicator, recommended$geo_type, recommended$artifact_id, sep = "|")), collapse = ",")
}

#' Shared request builder for the nowcast snapshot and archive routes.
#' @param version_params the route-specific versioning param, as a named list.
#' @keywords internal
nowcast_data_call <- function(
  endpoint,
  version_params,
  source,
  indicators,
  geo_type,
  geo_values,
  reference_time,
  horizon,
  artifact_id,
  columns,
  fetch_args
) {
  assert_character_param("source", source, len = 1)
  assert_character_param("indicators", indicators)
  assert_character_param("geo_type", geo_type, len = 1, required = FALSE)
  assert_integerish_param("horizon", horizon, required = FALSE)
  assert_character_param("columns", columns, required = FALSE)
  create_epidata_call(
    endpoint = endpoint,
    params = c(
      rlang::list2(
        source = source,
        !!api_indicator_param := split_comma_param("indicators", indicators),
        geo_type = geo_type,
        geo_value = format_geo_values(geo_values),
        reference_times = format_time_filter(reference_time, "reference_time"),
        horizon = horizon,
        artifact_id = format_artifact_id(artifact_id),
        columns = columns_to_api_names(columns),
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
#' Fetch Delphi's nowcasts of indicators that are still being revised, from the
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
#' Use [epidata_nowcast_meta()] to find the available indicators and artifacts.
#'
#' @inheritParams cast_api_queries
#' @param source string. The nowcast source, one of `"nhsn"`, `"nssp"`,
#'   `"claims_inpatient"`, or `"claims_outpatient"`.
#' @param indicators character vector. One or more indicators to query;
#'   comma-joined strings are also accepted.
#' @param signals `r lifecycle::badge("deprecated")` Use `indicators` instead.
#' @param geo_type string or `NULL`. One geography type (e.g. `"state"`).
#'   `NULL` (default) returns all geography types.
#' @param horizon integer vector or `NULL`. Horizons to return, in days or
#'   weeks to match the indicator (e.g. `c(0, -1, -2)`). `NULL` (default) returns
#'   all horizons.
#' @param artifact_id character vector. Which nowcaster configurations to
#'   return. `"recommended"` (default) returns the recommended artifact of each
#'   indicator and geo type across all nowcasters. To use another nowcaster, look
#'   up its artifact IDs with [epidata_nowcast_meta()]. `"all"` returns
#'   every artifact. Otherwise, one or more 16-character hex artifact
#'   IDs.
#' @param columns character vector or `NULL`. Columns to return. `NULL`
#'   (default) returns all columns.
#' @return A [`tibble::tibble`] in long format, with columns `artifact_id`,
#'   `nowcaster`, `report_time`, `reference_time`, `horizon`, `geo_type`,
#'   `geo_value`, `indicator`, `output_type`, `output_type_id`, and `value`.
#'
#' @section Caching:
#' The API picks the `"recommended"` artifacts from its current
#' recommendations, not from the recommendations as of the requested version.
#' So a cached call with `artifact_id = "recommended"` stores the recommendations it
#' used, and a later read makes one [epidata_nowcast_meta()] request to check
#' that they are the same before it uses the cache.
#'
#' @seealso [epidata_nowcast_meta()], [epidata_nowcast_runs()], [epirange()]
#' @examples
#' \dontrun{
#' epidata_nowcast_snapshot(
#'   source = "nhsn",
#'   indicators = "confirmed_admissions_flu_ew",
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
  indicators,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  snapshot_date = NULL,
  columns = NULL,
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- lifecycle::is_present(signals)
  if (legacy_signals) {
    lifecycle::deprecate_warn("1.5.0", "epidata_nowcast_snapshot(signals)", "epidata_nowcast_snapshot(indicators)")
    indicators <- signals
  }
  assert_report_time_param("snapshot_date", snapshot_date, len = 1, required = FALSE)
  res <- nowcast_data_call(
    endpoint = "nowcast/snapshot/",
    version_params = list(snapshot_date = format_report_time_bound(snapshot_date)),
    source = source,
    indicators = indicators,
    geo_type = geo_type,
    geo_values = geo_values,
    reference_time = reference_time,
    horizon = horizon,
    artifact_id = artifact_id,
    columns = columns,
    fetch_args = fetch_args
  )
  if (legacy_signals) indicator_to_signal(res) else res
}

#' @rdname nowcast_queries
#' @export
epidata_nowcast_archive <- function(
  source,
  indicators,
  geo_type = NULL,
  geo_values = NULL,
  reference_time = NULL,
  horizon = NULL,
  artifact_id = "recommended",
  report_time = "*",
  columns = NULL,
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- lifecycle::is_present(signals)
  if (legacy_signals) {
    lifecycle::deprecate_warn("1.5.0", "epidata_nowcast_archive(signals)", "epidata_nowcast_archive(indicators)")
    indicators <- signals
  }
  res <- nowcast_data_call(
    endpoint = "nowcast/archive/",
    version_params = list(
      report_time_query = format_time_filter(report_time, "report_time", bare_dates = FALSE)
    ),
    source = source,
    indicators = indicators,
    geo_type = geo_type,
    geo_values = geo_values,
    reference_time = reference_time,
    horizon = horizon,
    artifact_id = artifact_id,
    columns = columns,
    fetch_args = fetch_args
  )
  if (legacy_signals) indicator_to_signal(res) else res
}

#' Nowcast model registry
#'
#' @description
#' Describe the nowcaster configurations ("artifacts") behind the nowcasts
#' returned by [epidata_nowcast_snapshot()] and [epidata_nowcast_archive()].
#'
#' - `epidata_nowcast_meta` returns one row per artifact and recommendation of
#'   it, aggregated over all its training runs. An artifact recommended for
#'   two geo types has two rows. The API groups the artifacts by model
#'   (nowcaster and `params`); this flattens them.
#' - `epidata_nowcast_runs` returns one row per training run.
#'
#' @inheritParams nowcast_queries
#' @param nowcaster string. `"recommended"` (default) returns the recommended
#'   artifact of each indicator across all nowcasters, which the data functions
#'   use; with it, `artifact_id` must stay `"recommended"`. A nowcaster name
#'   (e.g. `"autodelphirf"`) returns only that nowcaster's artifacts, and
#'   `"all"` returns the artifacts of every nowcaster.
#' @param indicators character vector or `NULL`. Indicators to return. `NULL`
#'   (default) returns all indicators of the source.
#' @param artifact_id character vector. `"recommended"` (default) returns the
#'   recommended artifacts of the `nowcaster`: for a name or `"all"`, the
#'   recommendation of each nowcaster. `"all"` returns every artifact.
#'   Otherwise, one or more 16-character hex artifact IDs.
#' @param ... Named filters on keys in the artifact `params`, such as
#'   `training_days = c(189, 365)`. Each key accepts one or more values
#'   (matched as OR).
#' @param columns character vector or `NULL`. Columns to return. `NULL`
#'   (default) returns `nowcaster`, `source`, `indicator`, `artifact_id`,
#'   `created_at`, `obsolete_at`, `train_data_start`, and `train_data_end`.
#'   `run_id`, `params` (a JSON string), and `data_hash` are also available.
#' @inheritParams .epidatr_shared_params
#' @return A [`tibble::tibble`]. For `epidata_nowcast_meta`, `geo_type` is the
#'   geo type that a recommendation applies to (`NA` for all other geo types,
#'   or for an artifact that is not recommended), `is_recommended` tells if it
#'   is recommended across all nowcasters, which the data functions use for
#'   `"recommended"`, and `params` is a list-column
#'   of the nowcaster parameters of each artifact, which is the same for the
#'   artifacts of one model.
#' @seealso [nowcast_queries]
#' @examples
#' \dontrun{
#' epidata_nowcast_meta("nhsn")
#' epidata_nowcast_runs("nhsn", nowcaster = "all", artifact_id = "all")
#' }
#' @keywords endpoint
#' @export
epidata_nowcast_meta <- function(
  source,
  ...,
  nowcaster = "recommended",
  indicators = NULL,
  artifact_id = "recommended",
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- lifecycle::is_present(signals)
  if (legacy_signals) {
    lifecycle::deprecate_warn("1.5.0", "epidata_nowcast_meta(signals)", "epidata_nowcast_meta(indicators)")
    indicators <- signals
  }
  assert_character_param("source", source, len = 1)
  assert_character_param("nowcaster", nowcaster, len = 1)
  assert_character_param("indicators", indicators, required = FALSE)
  call <- create_epidata_call(
    endpoint = "nowcast/metadata/",
    params = rlang::list2(
      source = source,
      nowcaster = nowcaster,
      !!api_indicator_param := if (!is.null(indicators)) split_comma_param("indicators", indicators),
      artifact_id = format_artifact_id(artifact_id),
      param_keys = .serialize_key_filters(rlang::list2(...))
    ),
    meta = list(
      create_epidata_field_info("nowcaster", "text"),
      create_epidata_field_info("source", "text"),
      create_epidata_field_info("indicator", "text"),
      create_epidata_field_info("artifact_id", "text"),
      create_epidata_field_info("first_run_time", "datetimetz"),
      create_epidata_field_info("latest_run_time", "datetimetz"),
      create_epidata_field_info("first_train_data", "date"),
      create_epidata_field_info("latest_train_data", "date"),
      create_epidata_field_info("run_count", "int"),
      create_epidata_field_info("geo_type", "text"),
      create_epidata_field_info("is_recommended", "bool")
    ),
    api_version = "cast",
    response_format = "json"
  )
  res <- request_epidata(call, fetch_args = fetch_args, simplify = FALSE)
  if (fetch_args$dry_run || fetch_args$disable_data_frame_parsing) {
    return(res)
  }
  records <- nowcast_meta_records(res)
  # Simplifying would spread the nested `params` objects over many columns,
  # so build the scalar columns by hand and keep `params` as a list-column.
  scalar_names <- purrr::map_chr(call$meta, "name")
  df <- tibble::as_tibble(lapply(
    rlang::set_names(scalar_names),
    function(name) {
      vapply(
        records,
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
  df$params <- purrr::map(records, "params")
  if (legacy_signals) indicator_to_signal(df) else df
}

#' Flatten the `nowcast/metadata/` models to one record per artifact and
#' recommendation of it.
#'
#' An artifact that is not recommended gives one record, with no `geo_type`
#' and `is_recommended` false.
#' @param models the parsed JSON list of models.
#' @return A list of records.
#' @keywords internal
nowcast_meta_records <- function(models) {
  not_recommended <- list(list(geo_type = NULL, is_recommended = FALSE))
  records <- lapply(models, function(model) {
    lapply(model$artifacts, function(artifact) {
      recommendations <- if (length(artifact$recommendations) == 0) not_recommended else artifact$recommendations
      lapply(recommendations, function(recommendation) {
        c(
          list(nowcaster = model$nowcaster, source = model$source),
          artifact[setdiff(names(artifact), "recommendations")],
          list(
            geo_type = recommendation$geo_type,
            is_recommended = recommendation$is_recommended,
            params = model$params
          )
        )
      })
    })
  })
  records <- unlist(unlist(records, recursive = FALSE), recursive = FALSE)
  # The API may name this field `signal` or `indicator`; we use `indicator`.
  lapply(records, rename_if_present, from = "signal", to = "indicator")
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
      columns = columns_to_api_names(columns),
      limit = fetch_args$limit
    ),
    meta = list(
      create_epidata_field_info("run_id", "int"),
      create_epidata_field_info("nowcaster", "text"),
      create_epidata_field_info("source", "text"),
      create_epidata_field_info("indicator", "text"),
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
