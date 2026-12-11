test_that("assert_character_param", {
  expect_no_error(assert_character_param("name", "*"))
  expect_no_error(assert_character_param("name", "value", len = 1))
  expect_error(assert_character_param("name", c("value", "value"), len = 1))
  expect_no_error(assert_character_param("name", c("value1", "value2")))
  expect_error(assert_character_param("name", 5))
  expect_error(assert_character_param("name", NULL))
  expect_no_error(assert_character_param("name", NULL, required = FALSE))
  expect_error(assert_character_param("name", list("value1", 5)))
})

test_that("assert_integerish_param", {
  expect_no_error(assert_integerish_param("name", 5, len = 1))
  expect_error(assert_integerish_param("name", c(5, 6), len = 1))
  expect_no_error(assert_integerish_param("name", c(5, 6)))
  expect_error(assert_integerish_param("name", "value", len = 1))
  expect_error(assert_integerish_param("name", NULL, len = 1))
  expect_no_error(assert_integerish_param("name", NULL, len = 1, required = FALSE))
  expect_error(assert_integerish_param("name", list(5, 6)))
})

test_that("assert_date_param", {
  expect_no_error(assert_date_param("name", "*"))
  expect_no_error(assert_date_param("name", "2020-01-01", len = 1))
  expect_error(assert_date_param("name", c("2020-01-01", "2021-01-02"), len = 1))
  expect_no_error(assert_date_param("name", c("2020-01-01", "2021-01-02")))
  expect_no_error(assert_date_param("name", c(20200101, 20200101)))
  expect_no_error(assert_date_param("name", c(as.Date("2020-01-01"), as.Date("2020-01-02"))))
  expect_error(assert_date_param("name", NULL))
  expect_no_error(assert_date_param("name", NULL, required = FALSE))
  expect_error(assert_date_param("name", list(20200101, 20200101)))
})

test_that("assert_report_time_param", {
  ok <- list(
    "*",
    "2020-01-01",
    "2020-01-01T13:45:00Z",
    as.POSIXct("2020-01-01 13:45:00", tz = "UTC")
  )
  for (value in ok) {
    expect_no_error(assert_report_time_param("name", value, len = 1))
  }

  expect_error(assert_report_time_param("name", NULL))
  expect_no_error(assert_report_time_param("name", NULL, required = FALSE))
  # POSIXt length is enforced even though check_class lacks a len param
  expect_error(
    assert_report_time_param(
      "name",
      as.POSIXct(c("2020-01-01", "2020-01-02"), tz = "UTC"),
      len = 1
    )
  )
})

test_that("format_report_time_bound", {
  cases <- list(
    # Already-formatted UTC timestamps pass through unchanged, including the
    # cast-API's optional seconds and optional fractional seconds
    list("2025-10-16T13:45:00Z", "2025-10-16T13:45:00Z"),
    list("2025-10-16T13:45Z", "2025-10-16T13:45Z"),
    list("2025-10-16T13:45:00.123456Z", "2025-10-16T13:45:00.123456Z"),
    # POSIXt is rendered as a UTC timestamp
    list(as.POSIXct("2025-10-16 13:45:00", tz = "UTC"), "2025-10-16T13:45:00Z"),
    # Everything else falls back to a bare date
    list("2025-10-16", "2025-10-16"),
    list(as.Date("2025-10-16"), "2025-10-16"),
    list(20251016, "2025-10-16")
  )
  for (case in cases) {
    expect_equal(format_report_time_bound(case[[1]]), case[[2]])
  }
  # A malformed timestamp attempt is an error, not silently truncated to its
  # date prefix (as.Date() would otherwise ignore everything after
  # "%Y-%m-%d"), and anything unparseable is an error rather than sent as NA.
  bad <- list(
    "2025-01-01T00:00:00", # naive, no Z
    "2025-01-01T00:00:00+00:00", # offset
    "2025-01-01T00:00:00-05:00", # offset
    "latest",
    "not-a-date"
  )
  for (value in bad) {
    expect_error(
      format_report_time_bound(value, "snapshot_date"),
      class = "epidatr__invalid_version_query"
    )
  }
})

test_that("assert_timeset_param", {
  # Make sure to keep in sync with test-model.R parse_timeset_input checks
  expect_no_error(assert_timeset_param("name", "*"))
  expect_no_error(assert_timeset_param("name", "2020-01-01", len = 1))
  expect_error(assert_timeset_param("name", c("2020-01-01", "2021-01-02"), len = 1))
  expect_no_error(assert_timeset_param("name", c("2020-01-01", "2021-01-02")))
  expect_no_error(assert_timeset_param("name", c(20200101, 20200101)))
  expect_no_error(assert_timeset_param("name", c(as.Date("2020-01-01"), as.Date("2020-01-02"))))
  expect_no_error(assert_timeset_param("name", epirange(20200101, 20200102)))
  expect_error(assert_timeset_param("name", c(epirange(20200101, 20200102), epirange(20200103, 20200104))))
  expect_error(assert_timeset_param("name", NULL))
  expect_no_error(assert_timeset_param("name", NULL, required = FALSE))
  expect_error(assert_timeset_param("name", list(epirange(20200101, 20200102), epirange(20200101, 20200102))))
  # Non-EpiRange-class epiranges are no longer allowed:
  expect_error(assert_timeset_param("name", list(from = "2020-01-01", to = "2021-01-02")))
  expect_error(assert_timeset_param("name", c(from = "2020-01-01", to = "2021-01-02")))
})

test_that("format_time_filter() rejects more than 128 distinct terms (#291)", {
  days <- as.Date("2024-01-01") + 0:127
  expect_no_error(format_time_filter(days, "reference_time"))
  expect_no_error(format_time_filter(c(days, days), "reference_time"))
  expect_error(
    format_time_filter(c(days, as.Date("2025-01-01")), "reference_time"),
    "129 terms; the limit is 128",
    class = "epidatr__too_many_time_terms"
  )
  many_exprs <- paste0(">=", format(days, "%Y-%m-%d"), collapse = NULL)
  expect_error(
    format_time_filter(c(many_exprs, "<2025-01-01"), "report_time", bare_dates = FALSE),
    class = "epidatr__too_many_time_terms"
  )
})

test_that("format_time_filter() for report_time", {
  rt <- function(x) format_time_filter(x, "report_time", bare_dates = FALSE)
  # Comparison operators are preserved
  expect_equal(rt("<2024-01-01"), "<2024-01-01")
  expect_equal(rt(">2024-01-01"), ">2024-01-01")
  expect_equal(rt("<=2024-01-01"), "<=2024-01-01")
  expect_equal(rt(">=2024-01-01"), ">=2024-01-01")

  # EpiRange maps to inclusive server-side range
  expect_equal(rt(epirange("2024-01-01", "2024-01-05")), "2024-01-01:2024-01-05")

  # UTC timestamp bounds are preserved as-is
  expect_equal(rt("<=2024-01-01T13:45:00Z"), "<=2024-01-01T13:45:00Z")
  expect_equal(rt(">2024-01-01T13:45:00Z"), ">2024-01-01T13:45:00Z")

  # Bare dates are rejected — use snapshot_date for point-in-time
  expect_error(rt("2024-01-01"), class = "epidatr__invalid_version_query")
  expect_error(rt("20240101"), class = "epidatr__invalid_version_query")
  expect_error(rt(20240101), class = "epidatr__invalid_version_query")
  expect_error(rt(as.Date("2024-01-01")), class = "epidatr__invalid_version_query")

  expect_error(rt("not-a-date"), class = "epidatr__invalid_version_query")

  # Epiweek ranges run to the end (Saturday) of the last week
  expect_equal(rt(epirange(202352, 202404)), "2023-12-24:2024-01-27")
})

test_that("V5 time filters reject epiweeks that don't exist", {
  ref <- function(x) format_time_filter(x, "reference_time")
  # 2024 has 52 epiweeks, so 202453 would otherwise wrap to 2025w01
  for (bad in list(202453L, "202453", c(202452L, 202453L), epirange(202450, 202453))) {
    expect_error(ref(bad), class = "epidatr__invalid_epiweek")
  }
  expect_error(
    format_time_filter(epirange(202450, 202453), "report_time", bare_dates = FALSE),
    class = "epidatr__invalid_epiweek"
  )
})

test_that("week 00 and 54 get a clear error, not MMWRweek's internal one", {
  for (bad in list(202400L, 202454L, epirange(202400, 202402))) {
    expect_error(format_time_filter(bad, "reference_time"), class = "epidatr__invalid_epiweek")
  }
})

test_that("valid week 53 and year-crossing ranges still work", {
  ref <- function(x) format_time_filter(x, "reference_time")
  # 2020 has 53 epiweeks
  expect_equal(ref(202053L), "2020-12-27:2021-01-02")
  expect_equal(ref(epirange(202452, 202501)), "2024-12-22:2025-01-04")
  expect_equal(
    format_time_filter(epirange(202050, 202053), "report_time", bare_dates = FALSE),
    "2020-12-06:2021-01-02"
  )
})

test_that("epiweeks are checked before any request is made", {
  dry <- fetch_args_list(dry_run = TRUE)
  expect_error(
    epidata_snapshot("nssp", "pct_ed_visits_covid", "state", reference_time = 202453L, fetch_args = dry),
    class = "epidatr__invalid_epiweek"
  )
  # epidata_aux() filters reference_time locally, after the request
  expect_error(
    epidata_aux("nwss", reference_time = 202453L, fetch_args = dry),
    class = "epidatr__invalid_epiweek"
  )
  # pub_covid_hosp_facility() converts collection_weeks to dates itself
  expect_error(
    pub_covid_hosp_facility("100075", collection_weeks = epirange(202450, 202453), fetch_args = dry),
    class = "epidatr__invalid_epiweek"
  )
})

test_that("timesets reject mixed day and week values", {
  expect_error(parse_timeset_input(c(20200101, 202201)), "mixes day")
  expect_error(
    pvt_twitter("k", "CA", time_values = epirange(201501, 202001), fetch_args = fetch_args_list(dry_run = TRUE)),
    "expects day values"
  )
})

test_that("week-only endpoint parameters reject dates", {
  dry <- fetch_args_list(dry_run = TRUE)
  expect_error(pub_flusurv("network_all", issues = as.Date("2020-01-01"), fetch_args = dry), "`issues` expects week")
  expect_error(
    pub_flusurv("network_all", epiweeks = epirange(20200101, 20200201), fetch_args = dry),
    "`epiweeks` expects week"
  )
})

test_that("malformed response envelopes get a clear error", {
  bad <- list(
    list(epidata = list(), message = "success"),
    list(result = 1),
    list(result = c(1L, 1L), message = "success"),
    list(result = 1, message = "success")
  )
  for (b in bad) {
    expect_error(check_epidata_result(b), class = "epidatr__malformed_envelope")
  }
  expect_no_error(check_epidata_result(list(epidata = list(), result = 1, message = "success")))
  expect_no_error(check_epidata_result(list(result = -2, message = "success")))
})

test_that("only success and no-results pass the classic result check (#384)", {
  resp <- function(result) list(result = result, message = "m", epidata = list(list(x = 1)))
  expect_warning(check_epidata_result(resp(-2)), class = "epidata_warning")
  for (code in c(2, -1)) {
    expect_error(check_epidata_result(resp(code)), class = "epidata_error")
  }
})

test_that("review fixes: scalar responses and week-type Dates are rejected", {
  for (b in list("unavailable", 1)) {
    expect_error(check_epidata_result(b), class = "epidatr__malformed_envelope")
  }
  expect_error(
    pub_wiki(
      "a",
      time_type = "week",
      time_values = as.Date("2020-01-01"),
      fetch_args = fetch_args_list(dry_run = TRUE)
    ),
    "expects week values"
  )
})

test_that("unparseable responses error cleanly without leaking the query", {
  err <- tryCatch(
    with_mocked_response(
      create_mock_response('{"epidata": }', url = "https://example.com/cdc/?auth=secretkey"),
      pvt_cdc(auth = "secretkey", locations = "ma", epiweeks = epirange(202003, 202304))
    ),
    error = identity
  )
  expect_s3_class(err, "epidatr__unparseable_response")
  expect_false(grepl("secretkey", conditionMessage(err), fixed = TRUE))
})

test_that("assert_exclusive allows at most one non-NULL argument", {
  expect_no_error(assert_exclusive(issues = NULL, lag = NULL))
  expect_no_error(assert_exclusive(issues = 1, lag = NULL, as_of = NULL))
  expect_error(
    assert_exclusive(issues = 1, lag = 2, as_of = NULL, class = "my_class"),
    class = "my_class"
  )
  expect_error(assert_exclusive(issues = 1, lag = 2), "mutually exclusive")
})

test_that("invalid time inputs raise classed errors", {
  expect_error(epirange(20200101, 202001), class = "epidatr__epirange_format_mismatch")
  expect_error(parse_timeset_input(123), class = "epidatr__invalid_timeset")
})
