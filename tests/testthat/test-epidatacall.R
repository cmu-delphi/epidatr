test_that("fetch surfaces http errors", {
  epidata_call <- pvt_cdc(
    auth = "ImALittleTeapot",
    epiweeks = epirange(202003, 202304),
    locations = "ma",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )

  with_mocked_response(
    create_mock_response(
      "<p>API key does not exist.</p>",
      status_code = 401L,
      headers = list("content-type" = "text/html")
    ),
    expect_error(fetch(epidata_call), class = "httr2_http_401")
  )

  with_mocked_response(
    create_mock_response(
      '{"message": "invalid signal", "code": "validation_error"}',
      status_code = 422L
    ),
    expect_error(
      fetch(epidata_call),
      regexp = "invalid signal",
      class = "httr2_http_422"
    )
  )

  with_mocked_response(
    create_mock_response(
      '{"epidata": [], "message": "database error", "result": -1}',
      status_code = 500L
    ),
    expect_error(fetch(epidata_call), class = "httr2_http_500")
  )

  # FastAPI's own validation errors put a list of objects under "detail"
  # rather than a plain string; this must not itself crash while formatting.
  detail_body <- jsonlite::toJSON(
    list(
      detail = list(list(
        type = "literal_error",
        loc = list("query", "source", 0),
        msg = "Input should be 'nssp' or 'nwss'"
      ))
    ),
    auto_unbox = TRUE
  )
  with_mocked_response(
    create_mock_response(detail_body, status_code = 422L),
    expect_error(
      fetch(epidata_call),
      regexp = "Input should be 'nssp' or 'nwss'",
      class = "httr2_http_422"
    )
  )
})

test_that("classic envelope errors at HTTP 200 abort, including truncated results", {
  for (result in c(-1, 2)) {
    body <- sprintf('{"epidata": [{"a": 1}], "message": "oops", "result": %d}', result)
    with_mocked_response(
      body,
      expect_error(pub_delphi(system = "ec", epiweek = 201501), class = "epidata_error")
    )
  }
})

test_that("fetch_args", {
  expect_snapshot_value(fetch_args_list(), style = "json2", cran = TRUE)
  expect_snapshot_value(
    fetch_args_list(
      fields = c("a", "b"),
      disable_date_parsing = TRUE,
      disable_data_frame_parsing = TRUE,
      return_empty = TRUE,
      timeout_seconds = 10,
      base_url = "https://example.com",
      dry_run = TRUE,
      refresh_cache = TRUE,
      reference_week_day = 1,
      access_key = "cast_test"
    ),
    style = "json2",
    cran = TRUE
  )
})

test_that("fetch respects the fields parameter", {
  epidata_call <- pub_covidcast(
    source = "jhu-csse",
    signals = "sig",
    geo_type = "state",
    time_type = "day",
    geo_values = "ca",
    time_values = 20200101,
    fetch_args = fetch_args_list(dry_run = TRUE)
  )

  body <- jsonlite::toJSON(
    list(epidata = list(list(value = 10)), result = 1, message = "success"),
    auto_unbox = TRUE
  )

  with_mock_perform(
    function(req) {
      # The real outgoing request should carry fields=value, set by extra_arguments().
      expect_match(req$url, "fields=value")
      body
    },
    res <- fetch(epidata_call, fetch_args = fetch_args_list(fields = "value"))
  )

  expect_equal(names(res), "value")
  expect_equal(res$value, 10)
})

test_that("disable_data_frame_parsing returns raw data", {
  raw <- fetch_args_list(disable_data_frame_parsing = TRUE)
  specs <- fixture_specs()

  classic <- replay_fixture(specs[[1]], raw) # classic-covidcast.json
  expect_false(is.data.frame(classic))

  cast <- specs[[4]] # cast-snapshot.csv
  cast$call <- function(fa) {
    epidata_snapshot("nssp", "pct_ed_visits_influenza", "nation", fetch_args = fa)
  }
  # Still unparsed strings
  expect_equal(
    head(replay_fixture(cast, raw)$reference_time, 5),
    paste0("2022-10-", c("01", "08", "15", "22", "29"))
  )
})

test_that("fetch non-classic passes along api warnings", {
  epidata_call <- pub_covidcast(
    source = "jhu-csse",
    signals = "confirmed_7dav_incidence_prop",
    time_type = "day",
    geo_type = "state",
    time_values = epirange("2020-06-01", "2020-08-01"),
    geo_values = "ca,fl",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )

  artificial_warning <- paste0(
    "* This is a warning with a leading asterisk and {braces}",
    " to make sure we don't have bulleting/glue bugs."
  )
  mock_response <- list(
    epidata = list(list(
      source = "jhu-csse",
      signal = "confirmed_7dav_incidence_prop",
      geo_type = "state",
      time_type = "day",
      geo_value = "ca",
      time_value = 20200601L,
      issue = 20200602L,
      lag = 1L,
      value = 1.5,
      stderr = 0.1,
      sample_size = 100.0,
      direction = 1.0,
      missing_value = 0L,
      missing_stderr = 0L,
      missing_sample_size = 0L
    )),
    result = 1,
    message = artificial_warning
  )

  with_mocked_response(
    as.character(jsonlite::toJSON(mock_response, auto_unbox = TRUE)),
    expect_warning(
      epidata_call %>% fetch(),
      regexp = paste0("epidata warning: `", artificial_warning, "`"),
      fixed = TRUE
    )
  )
})

test_that("fetch classic works", {
  # pub_delphi uses the classic (non-tabular) response path; verify the return is a list.
  mock_classic <- list(
    epidata = list(list(
      epiweek = 201501,
      forecast = list(
        `_version` = 1,
        baselines = list(nat = 2.0),
        data = list()
      )
    )),
    result = 1,
    message = "success"
  )

  with_mocked_response(
    as.character(jsonlite::toJSON(mock_classic, auto_unbox = TRUE)),
    fetch_out <- pub_delphi(system = "ec", epiweek = 201501)
  )
  expect_true(inherits(fetch_out, "list"))
  expect_snapshot_value(fetch_out, style = "json2", cran = TRUE)
})

test_that("create_epidata_call fails when meta arg contains duplicates", {
  endpoint <- "endpoint"
  params <- list()

  # Duplicate names
  meta <- list(
    create_epidata_field_info("time_value", "date"),
    create_epidata_field_info("time_value", "int")
  )
  expect_error(
    create_epidata_call(endpoint, params, meta = meta),
    class = "epidatr__duplicate_meta_names"
  )

  # Duplicate entries
  meta <- list(
    create_epidata_field_info("time_value", "date"),
    create_epidata_field_info("time_value", "date")
  )
  expect_error(
    create_epidata_call(endpoint, params, meta = meta),
    class = "epidatr__duplicate_meta_entries"
  )
})

test_that("with_base_url works as expected", {
  # Create a dummy epidata_call
  epidata_call <- pub_covidcast(
    source = "jhu-csse",
    signals = "confirmed_7dav_incidence_prop",
    time_type = "day",
    geo_type = "state",
    time_values = epirange(20200601, 20200801),
    geo_values = "ca",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )

  # Basic replacement
  new_url <- "https://example.com"
  new_call <- with_base_url(epidata_call, new_url)

  expect_s3_class(new_call, "epidata_call")
  expect_match(new_call$request$url, "^https://example.com/covidcast")
  expect_equal(new_call$base_url, "https://example.com/")

  # Replacement with path
  new_url_path <- "https://example.com/api.php"
  new_call_path <- with_base_url(epidata_call, new_url_path)

  expect_s3_class(new_call_path, "epidata_call")
  expect_match(
    new_call_path$request$url,
    "^https://example.com/api.php/covidcast"
  )
  expect_equal(new_call_path$base_url, "https://example.com/api.php/")
  # Ensure query params are preserved (rough check)
  expect_match(new_call_path$request$url, "data_source=jhu-csse")
})

test_that("fetch_args_list triggers deprecation warnings for debug and format_type", {
  expect_warning(
    fetch_args_list(debug = TRUE),
    "The `debug` argument is no longer supported"
  )
  expect_warning(
    fetch_args_list(format_type = "json"),
    "The `format_type` argument is now managed internally"
  )
})

test_that("fetch_args_list rejects an out-of-range reference_week_day", {
  for (bad in list(0, 8, 2.5, Inf)) {
    expect_error(fetch_args_list(reference_week_day = bad))
  }
  expect_no_error(fetch_args_list(reference_week_day = 7))
})

test_that("fetch_args_list validates access_key", {
  for (bad in list(1, TRUE, c("cast_a", "cast_b"), character(0))) {
    expect_error(fetch_args_list(access_key = bad))
  }
  expect_null(fetch_args_list()$access_key)
  expect_identical(fetch_args_list(access_key = "cast_x")$access_key, "cast_x")
})

test_that("a failed fetch prints no stray timing line", {
  local_mocked_bindings(request_epidata = function(...) stop("boom"))
  call <- epidata_snapshot(
    "nssp",
    "sig1",
    geo_type = "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  # system.time() reports an interrupted timing as a message
  msgs <- capture.output(expect_error(fetch(call), "boom"), type = "message")
  expect_false(any(grepl("Timing stopped", msgs)))
})

test_that("print.epidata_call hides the endpoint auth key (#386)", {
  expect_identical(
    redact_auth("https://x/cdc/?auth=SECRET&locations=fl"),
    "https://x/cdc/?auth=<redacted>&locations=fl"
  )
  expect_identical(redact_auth("https://x/a/?b=1&auth=SECRET"), "https://x/a/?b=1&auth=<redacted>")
  expect_identical(redact_auth("https://x/a/?author=me"), "https://x/a/?author=me")
  call <- pvt_cdc(
    auth = "SECRETKEY",
    locations = "fl",
    epiweeks = epirange(201501, 201601),
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  out <- paste(cli::cli_fmt(print(call)), collapse = "\n")
  expect_false(grepl("SECRETKEY", out, fixed = TRUE))
  expect_match(out, "auth=<redacted>", fixed = TRUE)
  # The request itself still carries the key.
  expect_match(call$request$url, "auth=SECRETKEY", fixed = TRUE)
})
