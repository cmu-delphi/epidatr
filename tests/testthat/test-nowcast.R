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

test_that("nowcast calls with the recommended artifact are not cached", {
  local_mocked_bindings(utc_today = function() as.Date("2026-12-14"))
  v5 <- function(...) check_is_cachable_v5(list(...))
  expect_false(v5(snapshot_date = "2026-11-01", artifact_id = "recommended"))
  expect_true(v5(snapshot_date = "2026-11-01", artifact_id = "cd8f21f0af76fe06"))
  expect_true(v5(snapshot_date = "2026-11-01", artifact_id = ""))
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
})

test_that("epidata_nowcast_meta returns an empty tibble for no artifacts", {
  res <- with_mocked_response("[]", epidata_nowcast_meta("nhsn"))
  expect_s3_class(res, "tbl_df")
  expect_identical(nrow(res), 0L)
})
