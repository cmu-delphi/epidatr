test_that("format_artifact_id joins artifact IDs and passes keywords through", {
  expect_identical(format_artifact_id("all"), "all")
  expect_identical(format_artifact_id("recommended"), "recommended")
  expect_identical(
    format_artifact_id(c("cd8f21f0af76fe06", "0123456789abcdef")),
    "cd8f21f0af76fe06,0123456789abcdef"
  )
  expect_identical(format_artifact_id("cd8f21f0af76fe06, 0123456789abcdef"), "cd8f21f0af76fe06,0123456789abcdef")
})

test_that("artifact_id = 'all' sends 'all'", {
  call <- epidata_nowcast_snapshot(
    "nhsn",
    "confirmed_admissions_flu_ew",
    artifact_id = "all",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_identical(httr2::url_parse(call$request$url)$query$artifact_id, "all")
})

test_that("nowcast `signals` is a deprecated alias of `indicators`", {
  fa <- fetch_args_list(dry_run = TRUE)
  for (fn in list(epidata_nowcast_snapshot, epidata_nowcast_archive, epidata_nowcast_meta)) {
    expected <- fn("nhsn", indicators = "confirmed_admissions_flu_ew", fetch_args = fa)$request$url
    expect_match(expected, "signal=confirmed_admissions_flu_ew", fixed = TRUE)
    expect_no_match(expected, "indicator=", fixed = TRUE)
    lifecycle::expect_deprecated(
      deprecated <- fn("nhsn", signals = "confirmed_admissions_flu_ew", fetch_args = fa),
      regexp = "indicators"
    )
    expect_identical(deprecated$request$url, expected)
  }
})

test_that("nowcast_recommended_key applies only to calls for the recommended artifacts", {
  dry <- fetch_args_list(dry_run = TRUE)
  snap <- function(...) epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew", ..., fetch_args = dry)
  requests <- 0
  local_mocked_bindings(request_epidata = function(...) {
    requests <<- requests + 1
    list()
  })
  expect_null(nowcast_recommended_key(snap(artifact_id = "cd8f21f0af76fe06"), fetch_args_list()))
  expect_null(nowcast_recommended_key(snap(artifact_id = "all"), fetch_args_list()))
  expect_null(nowcast_recommended_key(epidata_nowcast_runs("nhsn", fetch_args = dry), fetch_args_list()))
  expect_identical(requests, 0)
  expect_identical(nowcast_recommended_key(snap(), fetch_args_list()), "")
  expect_identical(requests, 1)
})

# Serves a nowcast snapshot and the `metadata/` models of the recommended artifacts.
mock_nowcast_server <- function(env, recommended) {
  env$data_requests <- 0
  env$meta_requests <- 0
  env$recommended <- recommended
  function(epidata_call, ...) {
    if (grepl("nowcast/metadata/", epidata_call$request$url, fixed = TRUE)) {
      env$meta_requests <- env$meta_requests + 1
      expect_match(epidata_call$request$url, "nowcaster=recommended", fixed = TRUE)
      expect_match(epidata_call$request$url, "artifact_id=recommended", fixed = TRUE)
      expect_match(epidata_call$request$url, "signal=confirmed_admissions_flu_ew", fixed = TRUE)
      return(env$recommended)
    }
    env$data_requests <- env$data_requests + 1
    data.frame(
      artifact_id = env$recommended[[1]]$artifacts[[1]]$artifact_id,
      report_time = "2026-11-01",
      reference_time = "2026-10-30",
      horizon = "-2",
      geo_type = "state",
      geo_value = "pa",
      indicator = "confirmed_admissions_flu_ew",
      output_type = "quantile",
      output_type_id = "0.5",
      value = "10"
    )
  }
}

# A model with one artifact, which is recommended for each of `geo_types`
# (`list(NULL)`: all geo types).
recommended_model <- function(artifact_id, geo_types = list(NULL)) {
  list(
    nowcaster = "autodelphirf",
    source = "nhsn",
    artifacts = list(list(
      indicator = "confirmed_admissions_flu_ew",
      artifact_id = artifact_id,
      first_run_time = "2026-12-09T17:30:15Z",
      latest_run_time = "2026-12-11T14:03:46Z",
      first_train_data = "2024-11-19",
      latest_train_data = "2026-12-11",
      run_count = 2,
      recommendations = lapply(geo_types, function(geo_type) list(geo_type = geo_type, is_recommended = TRUE))
    )),
    params = list()
  )
}

test_that("a recommended nowcast is read from the cache while the recommendations stay the same", {
  expect_message(set_cache(cache_dir = withr::local_tempdir(), confirm = FALSE))
  withr::defer(disable_cache())
  server <- new.env()
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(recommended_model("cd8f21f0af76fe06"))))
  get <- function() {
    epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew", snapshot_date = "2026-11-01")
  }

  first <- get()
  second <- get()
  expect_identical(server$data_requests, 1)
  expect_identical(server$meta_requests, 2)
  expect_identical(first, second)

  # The recommendation moves, so the cached data is for the old artifact.
  server$recommended <- list(recommended_model("0b0208814f077a77"))
  third <- get()
  expect_identical(server$data_requests, 2)
  expect_identical(unique(third$artifact_id), "0b0208814f077a77")

  # A new geo-type override is a change too, even with the same artifacts.
  server$recommended <- list(recommended_model("0b0208814f077a77", list(NULL, "nation")))
  get()
  expect_identical(server$data_requests, 3)
})

test_that("a pinned nowcast artifact is cached without a metadata check", {
  expect_message(set_cache(cache_dir = withr::local_tempdir(), confirm = FALSE))
  withr::defer(disable_cache())
  server <- new.env()
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(recommended_model("cd8f21f0af76fe06"))))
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
  local_mocked_bindings(request_epidata = mock_nowcast_server(server, list(recommended_model("cd8f21f0af76fe06"))))
  epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew")
  epidata_nowcast_snapshot("nhsn", "confirmed_admissions_flu_ew")
  expect_identical(server$data_requests, 2)
  expect_identical(server$meta_requests, 0)
})

test_that("nowcast snapshot parses column types", {
  csv <- paste(
    paste0(
      "artifact_id,nowcaster,report_time,reference_time,horizon,",
      "geo_type,geo_value,indicator,output_type,output_type_id,value"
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
    '[{"nowcaster":"autodelphirf","source":"nhsn","artifacts":[{"indicator":"confirmed_admissions_flu_ew",',
    '"artifact_id":"cd8f21f0af76fe06","first_run_time":"2026-12-09T17:30:15.316562Z",',
    '"latest_run_time":"2026-12-11T14:03:46.598040Z","first_train_data":"2024-11-19",',
    '"latest_train_data":"2026-12-11","run_count":205,"recommendations":[]}],',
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
  expect_identical(names(res)[ncol(res)], "params")
})

test_that("epidata_nowcast_meta flattens models to one row per recommendation", {
  # One model on two indicators; the flu artifact is recommended for two geo types,
  # and the covid artifact is not recommended.
  artifact <- function(indicator, artifact_id, recommendations) {
    paste0(
      '{"indicator":"',
      indicator,
      '","artifact_id":"',
      artifact_id,
      '",',
      '"first_run_time":"2026-12-09T17:30:15Z","latest_run_time":"2026-12-11T14:03:46Z",',
      '"first_train_data":"2024-11-19","latest_train_data":"2026-12-11","run_count":1,',
      '"recommendations":',
      recommendations,
      "}"
    )
  }
  json <- paste0(
    '[{"nowcaster":"a","source":"nhsn","artifacts":[',
    artifact(
      "flu",
      "cd8f21f0af76fe06",
      '[{"geo_type":null,"is_recommended":true},{"geo_type":"nation","is_recommended":false}]'
    ),
    ",",
    artifact("covid", "0b0208814f077a77", "[]"),
    '],"params":{"ref_lag":28}}]'
  )
  res <- with_mocked_response(json, epidata_nowcast_meta("nhsn"))
  expect_identical(res$artifact_id, c("cd8f21f0af76fe06", "cd8f21f0af76fe06", "0b0208814f077a77"))
  expect_identical(res$indicator, c("flu", "flu", "covid"))
  expect_identical(res$geo_type, c(NA, "nation", NA))
  expect_identical(res$is_recommended, c(TRUE, FALSE, FALSE))
  expect_identical(res$nowcaster, rep("a", 3))
  expect_true(all(purrr::map_int(res$params, "ref_lag") == 28L))
})

test_that("epidata_nowcast_meta returns an empty tibble for no artifacts", {
  res <- with_mocked_response("[]", epidata_nowcast_meta("nhsn"))
  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 0L)
})

test_that("`columns` accepts indicator or signal and sends the API's name", {
  fa <- fetch_args_list(dry_run = TRUE)
  for (col in c("indicator", "signal")) {
    snap <- epidata_nowcast_snapshot("nhsn", "x", columns = c(col, "value"), fetch_args = fa)
    runs <- epidata_nowcast_runs("nhsn", columns = c(col, "run_id"), fetch_args = fa)
    expect_match(snap$request$url, "columns=signal%2Cvalue", fixed = TRUE)
    expect_match(runs$request$url, "columns=signal%2Crun_id", fixed = TRUE)
  }
})
