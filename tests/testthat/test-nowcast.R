test_that("format_artifact_id maps 'all' and '' to the API's empty string", {
  expect_identical(format_artifact_id("all"), "")
  expect_identical(format_artifact_id(""), "")
  expect_identical(format_artifact_id("recommended"), "recommended")
  expect_identical(
    format_artifact_id(c("cd8f21f0af76fe06", "0123456789abcdef")),
    "cd8f21f0af76fe06,0123456789abcdef"
  )
  expect_identical(format_artifact_id("cd8f21f0af76fe06, 0123456789abcdef"), "cd8f21f0af76fe06,0123456789abcdef")
})

test_that("artifact_id = 'all' sends an empty artifact_id", {
  call <- epidata_nowcast_snapshot(
    "nhsn",
    "confirmed_admissions_flu_ew",
    artifact_id = "all",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_identical(httr2::url_parse(call$request$url)$query$artifact_id, "")
})

test_that("nowcast_defaults_key applies only to calls that use the defaults", {
  dry <- fetch_args_list(dry_run = TRUE)
  snap <- function(...) epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew", ..., fetch_args = dry)
  requests <- 0
  local_mocked_bindings(request_epidata = function(...) {
    requests <<- requests + 1
    list()
  })
  expect_null(nowcast_defaults_key(snap(artifact_id = "cd8f21f0af76fe06"), fetch_args_list()))
  expect_null(nowcast_defaults_key(snap(artifact_id = "all"), fetch_args_list()))
  expect_null(nowcast_defaults_key(epidata_nowcast_runs("nhsn", fetch_args = dry), fetch_args_list()))
  expect_identical(requests, 0)
  expect_identical(nowcast_defaults_key(snap(), fetch_args_list()), "")
  expect_identical(nowcast_defaults_key(snap(artifact_id = "default"), fetch_args_list()), "")
  expect_identical(requests, 2)
})

# Serves a nowcast snapshot and the `metadata/?artifact_id=default` rows.
# `defaults` is the list of default artifact records that the metadata returns.
mock_nowcast_server <- function(env, defaults) {
  env$data_requests <- 0
  env$meta_requests <- 0
  env$defaults <- defaults
  function(epidata_call, ...) {
    if (grepl("nowcast/metadata/", epidata_call$request$url, fixed = TRUE)) {
      env$meta_requests <- env$meta_requests + 1
      return(env$defaults)
    }
    env$data_requests <- env$data_requests + 1
    data.frame(
      artifact_id = env$defaults[[1]]$artifact_id,
      report_time = "2026-11-01",
      reference_time = "2026-10-30",
      horizon = "-2",
      geo_type = "state",
      geo_value = "pa",
      signal = "confirmed_admissions_flu_ew",
      output_type = "quantile",
      output_type_id = "0.5",
      value = "10"
    )
  }
}

default_row <- function(artifact_id, geo_type = NULL) {
  list(
    nowcaster = "autodelphirf",
    source = "nhsn",
    signal = "confirmed_admissions_flu_ew",
    artifact_id = artifact_id,
    first_run_time = "2026-12-09T17:30:15Z",
    latest_run_time = "2026-12-11T14:03:46Z",
    first_train_data = "2024-11-19",
    latest_train_data = "2026-12-11",
    run_count = 2,
    params = list(),
    geo_type = geo_type,
    is_default = TRUE
  )
}

test_that("a recommended nowcast is read from the cache while the defaults stay the same", {
  expect_message(set_cache(cache_dir = withr::local_tempdir(), confirm = FALSE))
  withr::defer(disable_cache())
  server <- new.env()
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(default_row("cd8f21f0af76fe06"))))
  get <- function() {
    epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew", snapshot_date = "2026-11-01")
  }

  first <- get()
  second <- get()
  expect_identical(server$data_requests, 1)
  expect_identical(server$meta_requests, 2)
  expect_identical(first, second)

  # The default moves, so the cached data is for the old artifact.
  server$defaults <- list(default_row("0b0208814f077a77"))
  third <- get()
  expect_identical(server$data_requests, 2)
  expect_identical(unique(third$artifact_id), "0b0208814f077a77")

  # A new geo-type override is a change too, even with the same artifacts.
  server$defaults <- list(default_row("0b0208814f077a77"), default_row("0b0208814f077a77", "nation"))
  get()
  expect_identical(server$data_requests, 3)
})

test_that("a pinned nowcast artifact is cached without a metadata check", {
  expect_message(set_cache(cache_dir = withr::local_tempdir(), confirm = FALSE))
  withr::defer(disable_cache())
  server <- new.env()
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(default_row("cd8f21f0af76fe06"))))
  get <- function() {
    epidata_nowcast_snapshot(
      "nhsn",
      "confirmed_admissions_flu_ew",
      artifact_id = "cd8f21f0af76fe06",
      snapshot_date = "2026-11-01"
    )
  }
  get()
  get()
  expect_identical(server$data_requests, 1)
  expect_identical(server$meta_requests, 0)
})

test_that("a recent recommended nowcast is not cached and makes no metadata check", {
  expect_message(set_cache(cache_dir = withr::local_tempdir(), confirm = FALSE))
  withr::defer(disable_cache())
  server <- new.env()
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(default_row("cd8f21f0af76fe06"))))
  epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew")
  epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew")
  expect_identical(server$data_requests, 2)
  expect_identical(server$meta_requests, 0)
})

test_that("nowcast snapshot parses column types", {
  csv <- paste(
    paste0(
      "artifact_id,nowcaster,report_time,reference_time,horizon,",
      "geo_type,geo_value,signal,output_type,output_type_id,value"
    ),
    "cd8f21f0af76fe06,autodelphirf,2026-12-11,2026-11-11,-4,state,pa,confirmed_admissions_flu_ew,quantile,0.05,771.9",
    "cd8f21f0af76fe06,autodelphirf,2026-12-11,2026-11-11,-4,state,pa,confirmed_admissions_flu_ew,mean,,772.0",
    sep = "\n"
  )
  res <- with_mocked_response(
    csv,
    epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew")
  )
  expect_s3_class(res, "tbl_df")
  expect_s3_class(res$reference_time, "Date")
  expect_s3_class(res$report_time, "Date")
  expect_type(res$horizon, "double")
  expect_type(res$value, "double")
  expect_identical(res$output_type_id, c("0.05", NA))
})

test_that("epidata_nowcast_meta keeps params as a list-column", {
  json <- paste0(
    '[{"nowcaster":"autodelphirf","source":"nhsn","signal":"confirmed_admissions_flu_ew",',
    '"artifact_id":"cd8f21f0af76fe06","first_run_time":"2026-12-09T17:30:15.316562Z",',
    '"latest_run_time":"2026-12-11T14:03:46.598040Z","first_train_data":"2024-11-19",',
    '"latest_train_data":"2026-12-11","run_count":205,',
    '"params":{"probs":[0.05,0.5,0.95],"ref_lag":28,"exclusions":[{"start":"2025-09-27"}]}}]'
  )
  res <- with_mocked_response(json, epidata_nowcast_meta("nhsn"))
  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 1L)
  expect_s3_class(res$latest_run_time, "POSIXct")
  expect_s3_class(res$latest_train_data, "Date")
  expect_identical(res$run_count, 205)
  expect_type(res$params, "list")
  expect_identical(res$params[[1]]$ref_lag, 28L)
  # Columns that the server does not send yet come back missing, not as an error.
  expect_identical(res$geo_type, NA_character_)
  expect_identical(res$is_default, NA)
})

test_that("epidata_nowcast_meta parses geo_type and is_default", {
  json <- paste0(
    "[",
    '{"nowcaster":"a","source":"nhsn","signal":"s","artifact_id":"cd8f21f0af76fe06",',
    '"first_run_time":"2026-12-09T17:30:15Z","latest_run_time":"2026-12-11T14:03:46Z",',
    '"first_train_data":"2024-11-19","latest_train_data":"2026-12-11","run_count":1,"params":{},',
    '"geo_type":"nation","is_default":true},',
    '{"nowcaster":"a","source":"nhsn","signal":"s","artifact_id":"cd8f21f0af76fe06",',
    '"first_run_time":"2026-12-09T17:30:15Z","latest_run_time":"2026-12-11T14:03:46Z",',
    '"first_train_data":"2024-11-19","latest_train_data":"2026-12-11","run_count":1,"params":{},',
    '"geo_type":null,"is_default":false}',
    "]"
  )
  res <- with_mocked_response(json, epidata_nowcast_meta("nhsn"))
  expect_identical(res$geo_type, c("nation", NA))
  expect_identical(res$is_default, c(TRUE, FALSE))
})

test_that("epidata_nowcast_meta returns an empty tibble for no artifacts", {
  res <- with_mocked_response("[]", epidata_nowcast_meta("nhsn"))
  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 0L)
})
