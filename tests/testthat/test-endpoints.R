test_that("endpoints reject unknown args via dots (pub_covidcast smoke)", {
  # Representative smoke: rlang::check_dots_empty is called from the shared
  # endpoint entry path, so one endpoint covers the contract for all.
  expect_error(
    pub_covidcast(
      source = "jhu-csse",
      signals = "confirmed_7dav_incidence_prop",
      time_type = "day",
      geo_type = "state",
      date_range = epirange(20200601, 20200801),
      geo_values = "ca,fl"
    ),
    regexp = "`...` must be empty"
  )
})

test_that("pub_covid_hosp_state_timeseries supports versioned queries", {
  epidata_call <- pub_covid_hosp_state_timeseries(
    "ut",
    epirange(12340101, 34560101),
    issues = 20220101,
    fetch_args = fetch_args_list(
      fields = c(
        "state",
        "geocoded_state",
        "date",
        "issue",
        "previous_day_admission_influenza_confirmed",
        "previous_day_admission_influenza_confirmed_coverage"
      ),
      disable_date_parsing = TRUE,
      dry_run = TRUE
    )
  )
  expect_match(epidata_call$request$url, "issues=20220101")
  expect_no_match(epidata_call$request$url, "as_of=")
  expect_no_match(epidata_call$request$url, "lag=")

  epidata_call <- pub_covid_hosp_state_timeseries(
    "ut",
    epirange(12340101, 34560101),
    as_of = 20220101,
    fetch_args = fetch_args_list(
      fields = c(
        "state",
        "geocoded_state",
        "date",
        "issue",
        "previous_day_admission_influenza_confirmed",
        "previous_day_admission_influenza_confirmed_coverage"
      ),
      disable_date_parsing = TRUE,
      dry_run = TRUE
    )
  )
  expect_no_match(epidata_call$request$url, "issues=")
  expect_match(epidata_call$request$url, "as_of=20220101")
  expect_no_match(epidata_call$request$url, "lag=")
})

test_that("nchs-mortality call fails if time_type not week", {
  expect_error(
    pub_covidcast(
      source = "nchs-mortality",
      signals = "signal",
      time_type = "day",
      geo_type = "state",
      time_values = "*",
      geo_values = "*"
    ),
    class = "epidatr__nchs_week_only"
  )
})

test_that("pub_covidcast checks time_values and issues against time_type (#286)", {
  call <- function(source = "nssp", ...) {
    pub_covidcast(
      source = source,
      signals = "pct_ed_visits_covid",
      geo_type = "state",
      fetch_args = fetch_args_list(dry_run = TRUE),
      ...
    )
  }
  # Dates with a weekly time_type used to return no data.
  expect_error(
    call(time_type = "week", time_values = epirange(20221001, 20240730)),
    class = "epidatr__timeset_granularity_mismatch"
  )
  expect_error(
    call(time_type = "week", time_values = epirange(202240, 202430), issues = epirange(20000101, 20240730)),
    class = "epidatr__timeset_granularity_mismatch"
  )
  expect_error(
    call("jhu-csse", time_type = "day", time_values = c(202401, 202402)),
    class = "epidatr__timeset_granularity_mismatch"
  )
  expect_error(call(time_type = "epiweek", time_values = "*"), "epiweek")
  expect_no_error(call(time_type = "week", time_values = epirange(202240, 202430), issues = "*"))
  expect_no_error(call("jhu-csse", time_type = "day", time_values = "*"))
})

test_that("pub_covidcast catches missing args for args without defaults", {
  expect_no_error(pub_covidcast(
    source = "jhu-csse",
    signals = "confirmed_7dav_incidence_prop",
    time_type = "day",
    geo_type = "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  ))
  expect_error(
    pub_covidcast(
      signals = "confirmed_7dav_incidence_prop",
      time_type = "day",
      geo_type = "state"
    ),
    class = "epidatr__pub_covidcast__missing_required_args"
  )
  expect_error(
    pub_covidcast(
      source = "jhu-csse",
      time_type = "day",
      geo_type = "state"
    ),
    class = "epidatr__pub_covidcast__missing_required_args"
  )
  expect_error(
    pub_covidcast(
      source = "jhu-csse",
      signals = "confirmed_7dav_incidence_prop",
      geo_type = "state"
    ),
    class = "epidatr__pub_covidcast__missing_required_args"
  )
  expect_error(
    pub_covidcast(
      source = "jhu-csse",
      signals = "confirmed_7dav_incidence_prop",
      time_type = "day"
    ),
    class = "epidatr__pub_covidcast__missing_required_args"
  )
})

test_that("pub_covid_hosp_state_timeseries catches missing args for args without defaults", {
  expect_no_error(pub_covid_hosp_state_timeseries(
    states = "fl",
    fetch_args = fetch_args_list(dry_run = TRUE)
  ))
  expect_error(
    pub_covid_hosp_state_timeseries(),
    class = "epidatr__pub_covid_hosp_state_timeseries__missing_required_args"
  )
})

test_that("epidata* and epidata_meta work as expected", {
  meta_json <- jsonlite::toJSON(
    list(nssp = list(indicators = c("sig1", "sig2"), geo_types = c("state", "nation"))),
    auto_unbox = TRUE
  )
  csv_data <- "indicator,geo_value,reference_time,value\nsig1,ca,2024-01-01,10.5\nsig1,fl,2024-01-01,20.0"
  local_mocked_bindings(
    req_perform = function(req, ...) {
      if (grepl("metadata/", req$url)) {
        to_httr2_response(as.character(meta_json))
      } else {
        to_httr2_response(csv_data)
      }
    },
    .package = "httr2"
  )

  # Test epidata_meta
  res_meta <- epidata_meta(source = "nssp")
  expect_type(res_meta, "list")
  expect_equal(res_meta$indicators, c("sig1", "sig2"))

  # Test epidata_snapshot basic fetch
  res <- epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = "state")
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 2)
  expect_equal(attr(res, "cast_source"), "nssp") # tag lets epidata_aux() recover source
  expect_equal(attr(res, "cast_kind"), "snapshot") # drives uniform vs as-of aux merge

  # geo_values and reference_time are filtered server-side, not locally
  res_filtered <- epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = "state", geo_values = "ca")
  expect_equal(nrow(res_filtered), 2)

  # Test EpiRange mapping in report_time
  res_range <- epidata_archive(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    report_time = epirange("2024-01-01", "2024-01-05")
  )
  expect_s3_class(res_range, "tbl_df")
  expect_equal(attr(res_range, "cast_kind"), "archive") # per-row as-of aux merge

  # Test report_time = "*" mapping in epidata
  call_wildcard <- epidata(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    report_time = "*",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(call_wildcard$request$url, "archive/")
  expect_no_match(call_wildcard$request$url, "report_time_query=")

  # Test snapshot_date = "*" mapping in epidata routes to archive
  call_as_of_wildcard <- epidata(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    snapshot_date = "*",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(call_as_of_wildcard$request$url, "archive/")
  expect_no_match(call_as_of_wildcard$request$url, "snapshot_date=")
})

test_that("geo_values and reference_time are sent as cast-API query params", {
  fa <- fetch_args_list(dry_run = TRUE)
  for (f in list(epidata_snapshot, epidata_archive)) {
    url <- f(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      geo_values = c("ca", "fl"),
      reference_time = epirange(20240101, 20240131),
      fetch_args = fa
    )$request$url
    expect_match(url, "geo_value=ca%2Cfl", fixed = TRUE)
    expect_match(url, "reference_times=2024-01-01%3A2024-01-31", fixed = TRUE)

    url <- f(source = "nssp", indicators = "sig1", geo_type = "state", fetch_args = fa)$request$url
    expect_no_match(url, "geo_value=|reference_times=")
  }
})

test_that("format_geo_values() accepts vectors, lists, and comma-joined strings", {
  for (g in list("ca,fl", c("ca", "fl"), list("ca", "fl"))) {
    expect_equal(format_geo_values(g), "ca,fl")
  }
  # Passed through as written; the API trims, lowercases, and drops empties
  expect_equal(format_geo_values(list("CA, fl", "fl")), "CA, fl,fl")
  # Optional: these all mean "no filter"
  for (g in list("*", c("ca", " * "), "ca,*", NULL, character(0))) {
    expect_null(format_geo_values(g))
  }
  expect_error(format_geo_values(NA_character_))
  expect_error(format_geo_values(list(1, 2)))
})

test_that("format_time_filter() maps timesets onto the cast-API grammar", {
  ref <- function(x) format_time_filter(x, "reference_time")
  expect_null(ref("*"))
  # No equality operator in the API: single dates become one-day ranges, OR'd
  expect_equal(
    ref(as.Date(c("2024-01-01", "2024-01-08", "2024-01-01"))),
    "2024-01-01:2024-01-01,2024-01-08:2024-01-08"
  )
  expect_equal(ref(c("20240101", "20240102")), "2024-01-01:2024-01-01,2024-01-02:2024-01-02")
  expect_equal(ref(epirange(20240101, 20240131)), "2024-01-01:2024-01-31")
  # API grammar passes through, mixed with plain dates
  expect_equal(
    ref(c(">=2024-06-01", "2024-01-01:2024-03-31", "2024-01-01:", ":2024-03-31", "2024-05-05")),
    ">=2024-06-01,2024-01-01:2024-03-31,2024-01-01:,:2024-03-31,2024-05-05:2024-05-05"
  )
  expect_equal(ref(c("<2024-01-01", "2024-02-01")), "<2024-01-01,2024-02-01:2024-02-01")
  expect_error(ref("not-a-date"))
  # Epiweeks cover whole weeks, Sunday to Saturday, so a range keeps its last
  # week and a single week matches weekly data dated by the week's end.
  expect_equal(ref(epirange(202401, 202405)), "2023-12-31:2024-02-03")
  expect_equal(ref(202403), "2024-01-14:2024-01-20")
  expect_equal(ref(c(202403, 202405)), "2024-01-14:2024-01-20,2024-01-28:2024-02-03")
  expect_equal(ref("202403"), "2024-01-14:2024-01-20")
})

test_that("epiweek filters reach the request as whole weeks", {
  fa <- fetch_args_list(dry_run = TRUE)
  url <- function(call) utils::URLdecode(call$request$url)
  snap <- epidata_snapshot("nssp", "sig1", geo_type = "state", reference_time = 202503, fetch_args = fa)
  expect_match(url(snap), "reference_times=2025-01-12:2025-01-18", fixed = TRUE)
  arch <- epidata_archive(
    "nssp",
    "sig1",
    geo_type = "state",
    reference_time = epirange(202501, 202504),
    report_time = epirange(202352, 202404),
    fetch_args = fa
  )
  expect_match(url(arch), "reference_times=2024-12-29:2025-01-25", fixed = TRUE)
  expect_match(url(arch), "report_time_query=2023-12-24:2024-01-27", fixed = TRUE)
})

test_that("comma-joined indicators and geo_types ignore empty items", {
  fa <- fetch_args_list(dry_run = TRUE)
  url <- function(call) utils::URLdecode(call$request$url)
  snap <- epidata_snapshot("nssp", "sig1, sig2, ", geo_type = "state, ", fetch_args = fa)
  expect_s3_class(snap, "epidata_call")
  expect_match(url(snap), "signal=sig1,sig2&", fixed = TRUE)
  arch <- epidata_archive("nssp", c("sig1", ""), geo_type = " state ", fetch_args = fa)
  expect_match(url(arch), "signal=sig1&geo_type=state($|&)")
  expect_error(
    epidata_snapshot("nssp", " , ", geo_type = "state", fetch_args = fa),
    class = "epidatr__empty_param"
  )
  expect_error(
    epidata_archive("nssp", "sig1", geo_type = ",", fetch_args = fa),
    class = "epidatr__empty_param"
  )
})

test_that("an unusable snapshot_date is an error, not snapshot_date=NA", {
  fa <- fetch_args_list(dry_run = TRUE)
  for (bad in list("latest", "2025-01-01T00:00:00", "not-a-date")) {
    expect_error(
      epidata_snapshot("nssp", "sig1", geo_type = "state", snapshot_date = bad, fetch_args = fa),
      class = "epidatr__invalid_version_query"
    )
  }
  expect_error(
    epidata_aux("nwss", snapshot_date = "2025-01-01T00:00:00", fetch_args = fa),
    class = "epidatr__invalid_version_query"
  )
  # "latest" stays valid for epidata_aux()
  expect_s3_class(epidata_aux("nwss", snapshot_date = "latest", fetch_args = fa), "epidata_call")
})

test_that("fetch_args_list(limit=) is forwarded to the cast-API request and validated", {
  fa <- fetch_args_list(limit = 100, dry_run = TRUE)
  calls <- list(
    epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = "state", fetch_args = fa),
    epidata_archive(source = "nssp", indicators = "sig1", geo_type = "state", fetch_args = fa),
    epidata_aux("nwss", fetch_args = fa),
    epidata(source = "nssp", indicators = "sig1", geo_type = "state", fetch_args = fa)
  )
  for (call in calls) {
    expect_match(call$request$url, "limit=100")
  }

  # NULL (default) omits the param entirely
  no_limit <- epidata_snapshot(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_no_match(no_limit$request$url, "limit=")

  expect_error(fetch_args_list(limit = 0), class = "epidatr__invalid_limit")
  expect_error(fetch_args_list(limit = -2), class = "epidatr__invalid_limit")
})

test_that("access_key warns when set on a non-cast (V4) endpoint and is ignored", {
  withr::local_options(rlib_warning_verbosity = "verbose")
  expect_warning(
    pub_covidcast(
      source = "jhu-csse",
      signals = "confirmed_7dav_incidence_prop",
      time_type = "day",
      geo_type = "state",
      time_values = "*",
      geo_values = "ca",
      fetch_args = fetch_args_list(access_key = "cast_x", dry_run = TRUE)
    ),
    class = "epidatr__access_key_ignored"
  )

  expect_no_warning(
    epidata_snapshot(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      fetch_args = fetch_args_list(access_key = "cast_x", dry_run = TRUE)
    )
  )
})

test_that("limit warns when set on a non-cast (V4) endpoint and is silently ignored", {
  expect_warning(
    pub_covidcast(
      source = "jhu-csse",
      signals = "confirmed_7dav_incidence_prop",
      time_type = "day",
      geo_type = "state",
      time_values = "*",
      geo_values = "ca",
      fetch_args = fetch_args_list(limit = 100, dry_run = TRUE)
    ),
    class = "epidatr__limit_ignored"
  )

  expect_no_warning(
    epidata_snapshot(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      fetch_args = fetch_args_list(limit = 100, dry_run = TRUE)
    )
  )
})

test_that("snapshot/archive/epidata send ... key filters server-side as extra_keys", {
  snap <- epidata_snapshot(
    source = "nwss",
    indicators = "sig1",
    geo_type = "county",
    pcr_target = c("sars-cov-2", "influenza"),
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(snap$request$url, "extra_keys=")
  expect_match(snap$request$url, "pcr_target%3Asars-cov-2") # "pcr_target:sars-cov-2"
  expect_match(snap$request$url, "pcr_target%3Ainfluenza")

  arch <- epidata_archive(
    source = "nwss",
    indicators = "sig1",
    geo_type = "county",
    sample_index = "92012",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(arch$request$url, "extra_keys=")
  expect_match(arch$request$url, "sample_index%3A92012")

  # dispatcher forwards ... to the routed endpoint
  disp <- epidata(
    source = "nwss",
    indicators = "sig1",
    geo_type = "county",
    pcr_target = "sars-cov-2",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(disp$request$url, "extra_keys=")
  expect_match(disp$request$url, "pcr_target%3Asars-cov-2")
})

test_that("epidata validations and deprecations", {
  # Missing required args
  expect_error(
    epidata_snapshot(source = "nssp", indicators = "sig1"),
    class = "epidatr__epidata__missing_required_args"
  )

  # Mutually exclusive snapshot_date and report_time
  expect_error(
    epidata(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      snapshot_date = "2024-01-01",
      report_time = "<2024-01-01"
    ),
    class = "epidatr__epidata__version_and_as_of_exclusive"
  )

  # Deprecation warnings in epidata
  expect_warning(
    epidata(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      issues = "<2024-01-01",
      fetch_args = fetch_args_list(dry_run = TRUE)
    ),
    regexp = "Use `report_time` instead"
  )

  expect_warning(
    epidata(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      time_values = "2024-01-01",
      fetch_args = fetch_args_list(dry_run = TRUE)
    ),
    regexp = "Use `reference_time` instead"
  )

  expect_warning(
    epidata_snapshot(
      source = "nssp",
      indicators = "sig1",
      geo_type = "state",
      as_of = "2024-01-01",
      fetch_args = fetch_args_list(dry_run = TRUE)
    ),
    regexp = "Use `snapshot_date` instead"
  )
})

test_that("cast `signals` is a deprecated alias of `indicators`", {
  fa <- fetch_args_list(dry_run = TRUE)
  for (fn in list(epidata, epidata_snapshot, epidata_archive)) {
    expected <- fn("nssp", "sig1,sig2", "state", fetch_args = fa)$request$url
    expect_match(expected, "signal=sig1%2Csig2", fixed = TRUE)
    expect_no_match(expected, "indicator=", fixed = TRUE)
    lifecycle::expect_deprecated(
      deprecated <- fn(source = "nssp", signals = "sig1,sig2", geo_type = "state", fetch_args = fa),
      regexp = "indicators"
    )
    expect_identical(deprecated$request$url, expected)
  }
})

test_that("epidata_archive sends EpiRange as server-side range query", {
  seen_urls <- character()

  # Single-date range: server returns only the matching row
  local_mocked_bindings(
    req_perform = function(req, ...) {
      seen_urls <<- c(seen_urls, req$url)
      to_httr2_response(paste0(
        "indicator,geo_value,reference_time,value,report_time\n",
        "sig1,ca,2024-01-01,11.0,2024-01-02T00:00:00Z"
      ))
    },
    .package = "httr2"
  )
  res <- epidata_archive(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    report_time = epirange("2024-01-02", "2024-01-02")
  )
  expect_true(grepl("report_time_query=2024-01-02%3A2024-01-02", seen_urls[1]))
  expect_equal(nrow(res), 1)
  expect_equal(res$report_time, as.POSIXct("2024-01-02", tz = "UTC"))

  # Wider range: server returns both matching rows
  seen_urls <- character()
  local_mocked_bindings(
    req_perform = function(req, ...) {
      seen_urls <<- c(seen_urls, req$url)
      to_httr2_response(paste0(
        "indicator,geo_value,reference_time,value,report_time\n",
        "sig1,ca,2024-01-01,10.0,2024-01-01T00:00:00Z\n",
        "sig1,ca,2024-01-01,11.0,2024-01-02T00:00:00Z"
      ))
    },
    .package = "httr2"
  )
  res_wide <- epidata_archive(
    source = "nssp",
    indicators = "sig1",
    geo_type = "state",
    report_time = epirange("2024-01-01", "2024-01-02")
  )
  expect_true(grepl("report_time_query=2024-01-01%3A2024-01-02", seen_urls[1]))
  expect_equal(nrow(res_wide), 2)
  expect_true(all(res_wide$report_time %in% as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC")))
})

test_that("epidata_snapshot sends multiple indicators comma-joined in a single request", {
  seen_urls <- character()
  handler <- function(req) {
    seen_urls <<- c(seen_urls, req$url)
    "indicator,geo_value,reference_time,value\nsig1,ca,2024-01-01,1.0\nsig2,ca,2024-01-01,2.0"
  }
  with_mock_perform(handler, {
    res <- epidata_snapshot(source = "nssp", indicators = c("sig1", "sig2"), geo_type = "state")
    expect_equal(sort(unique(res$indicator)), c("sig1", "sig2"))
    expect_equal(nrow(res), 2)
  })
  expect_length(seen_urls, 1)
  expect_match(seen_urls, "signal=sig1%2Csig2")
})

test_that("epidata_snapshot/epidata_archive dry_run returns one call per geo_type, indicators comma-joined", {
  # multiple indicators, single geo_type: one call, indicators comma-joined
  single <- epidata_snapshot(
    source = "nssp",
    indicators = c("sig1", "sig2"),
    geo_type = "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_s3_class(single, "epidata_call")
  expect_match(single$request$url, "signal=sig1%2Csig2")

  # multiple geo_types: one call per geo_type, each with all indicators comma-joined
  calls <- epidata_snapshot(
    source = "nssp",
    indicators = c("sig1", "sig2"),
    geo_type = c("state", "nation"),
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_type(calls, "list")
  expect_length(calls, 2)
  expect_s3_class(calls[[1]], "epidata_call")
  expect_s3_class(calls[[2]], "epidata_call")
  expect_true(all(vapply(calls, function(call) grepl("signal=sig1%2Csig2", call$request$url), logical(1))))
  expect_match(calls[[1]]$request$url, "geo_type=state")
  expect_match(calls[[2]]$request$url, "geo_type=nation")

  arch_calls <- epidata_archive(
    source = "nssp",
    indicators = c("sig1", "sig2"),
    geo_type = c("state", "nation"),
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_type(arch_calls, "list")
  expect_length(arch_calls, 2)
})

test_that("epidata_snapshot splits comma-joined geo_type strings but keeps indicators comma-joined", {
  calls <- epidata_snapshot(
    source = "nssp",
    indicators = "sig1,sig2",
    geo_type = "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_s3_class(calls, "epidata_call")
  expect_match(calls$request$url, "signal=sig1%2Csig2")

  arch_calls <- epidata_archive(
    source = "nssp",
    indicators = "sig1,sig2",
    geo_type = "state,nation",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_length(arch_calls, 2)
  urls <- vapply(arch_calls, function(call) call$request$url, character(1))
  expect_true(all(grepl("signal=sig1%2Csig2", urls)))
  for (g in c("state", "nation")) {
    expect_length(grep(sprintf("geo_type=%s", g), urls), 1)
  }
})

test_that("epidata_snapshot fans out one request per indicator x geo_type and combines results", {
  handler <- function(req) {
    geo <- sub(".*geo_type=([a-z]+).*", "\\1", req$url)
    val <- if (geo == "state") "1.0" else "2.0"
    sprintf("indicator,geo_type,geo_value,reference_time,value\nsig1,%s,ca,2024-01-01,%s", geo, val)
  }
  with_mock_perform(handler, {
    res <- epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = c("state", "nation"))
    expect_equal(sort(unique(res$geo_type)), c("nation", "state"))
    expect_equal(nrow(res), 2)
  })
})

test_that("epidata_snapshot errors on invalid geo_type via epidata_meta", {
  meta_json <- jsonlite::toJSON(
    list(nssp = list(indicators = c("sig1"), geo_types = c("state"))),
    auto_unbox = TRUE
  )
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      as.character(meta_json)
    } else {
      "indicator,geo_value,reference_time,value\n"
    }
  }
  with_mock_perform(handler, {
    expect_error(
      epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = "county"),
      class = "epidatr__epidata__invalid_geo_type"
    )
  })
})

test_that("epidata_snapshot errors on invalid indicator via epidata_meta", {
  meta_json <- jsonlite::toJSON(
    list(nssp = list(indicators = c("sig1"), geo_types = c("state"))),
    auto_unbox = TRUE
  )
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      as.character(meta_json)
    } else {
      "indicator,geo_value,reference_time,value\n"
    }
  }
  with_mock_perform(handler, {
    expect_error(
      epidata_snapshot(source = "nssp", indicators = "sig2", geo_type = "state"),
      class = "epidatr__epidata__invalid_indicators"
    )
  })
})

test_that("epidata_snapshot warns generically on a valid-but-empty query", {
  meta_json <- jsonlite::toJSON(
    list(
      nssp = list(
        indicators = c("sig1"),
        geo_types = c("state"),
        reference_time_range = list(first = "2020-01-01", latest = "2024-01-01")
      )
    ),
    auto_unbox = TRUE
  )
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      as.character(meta_json)
    } else {
      "indicator,geo_value,reference_time,value\n"
    }
  }
  with_mock_perform(handler, {
    expect_warning(
      epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = "state"),
      class = "epidatr__empty_result"
    )
  })
})

test_that("fetch_args_list(return_empty = TRUE) suppresses cast-API empty errors/warnings", {
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      stop("metadata endpoint should not be requested when return_empty is TRUE")
    }
    "indicator,geo_value,reference_time,value\n"
  }
  with_mock_perform(handler, {
    expect_no_warning(
      res <- epidata_snapshot(
        source = "nssp",
        indicators = "sig1",
        geo_type = "state",
        fetch_args = fetch_args_list(return_empty = TRUE)
      )
    )
    expect_equal(nrow(res), 0)
  })
})

test_that("epidata_snapshot warns epidatr__empty_indicators when only some indicators return data", {
  meta_json <- jsonlite::toJSON(
    list(nssp = list(indicators = c("sig1", "sig2"), geo_types = c("state"))),
    auto_unbox = TRUE
  )
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      as.character(meta_json)
    } else {
      # server returns rows only for the indicators that have data, even when
      # multiple indicators are requested comma-joined in one query
      "indicator,geo_value,reference_time,value\nsig1,ca,2024-01-01,1.0"
    }
  }
  with_mock_perform(handler, {
    expect_warning(
      res <- epidata_snapshot(source = "nssp", indicators = c("sig1", "sig2"), geo_type = "state"),
      class = "epidatr__empty_indicators"
    )
    expect_equal(nrow(res), 1)
  })
})

test_that("partial results with an invalid indicator or geo_type warn instead of erroring", {
  meta_json <- jsonlite::toJSON(
    list(nssp = list(indicators = c("sig1"), geo_types = c("state"))),
    auto_unbox = TRUE
  )
  handler <- function(req) {
    if (grepl("metadata/", req$url)) {
      as.character(meta_json)
    } else if (grepl("signal=sig1", req$url) && grepl("geo_type=state", req$url)) {
      "indicator,geo_type,geo_value,reference_time,value\nsig1,state,ca,2024-01-01,1.0"
    } else {
      "indicator,geo_type,geo_value,reference_time,value\n"
    }
  }
  # invalid indicator alongside a valid one: data survives, warning names the bad indicator
  with_mock_perform(handler, {
    expect_warning(
      res <- epidata_snapshot(source = "nssp", indicators = c("sig1", "bogus"), geo_type = "state"),
      class = "epidatr__empty_indicators"
    )
    expect_equal(nrow(res), 1)
  })
  # invalid geo_type alongside a valid one: same, no error
  with_mock_perform(handler, {
    expect_warning(
      res <- epidata_snapshot(source = "nssp", indicators = "sig1", geo_type = c("state", "bogus")),
      class = "epidatr__empty_indicators"
    )
    expect_equal(nrow(res), 1)
  })
  # fully empty with an invalid indicator still errors
  with_mock_perform(handler, {
    expect_error(
      epidata_snapshot(source = "nssp", indicators = "bogus", geo_type = "state"),
      class = "epidatr__epidata__invalid_indicators"
    )
  })
})

# ---- epidata_aux ----

test_that("epidata_aux base-pull builds the call, serializes key filters via ..., deprecates aliases", {
  call <- epidata_aux(
    "nwss",
    report_time = "<2024-06-01",
    pcr_target = "SARS-CoV-2",
    ref_date = as.Date("2024-01-01"), # a typed key value -> ISO, not day-count
    columns = c("geo_value", "population_served"),
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_match(call$request$url, "aux_data/")
  expect_match(call$request$url, "source=nwss")
  expect_match(call$request$url, "report_time_query=%3C2024-06-01") # "<" url-encoded
  expect_match(call$request$url, "population_served") # columns
  expect_match(call$request$url, "pcr_target") # ... key filter serialized
  expect_match(call$request$url, "2024-01-01") # Date value -> ISO, not day-count

  # multiple values per key are allowed and serialized as repeated key:value terms
  multi <- epidata_aux("nwss", geo_value = c("ca", "ny"), fetch_args = fetch_args_list(dry_run = TRUE))
  expect_match(multi$request$url, "geo_value%3Aca") # "geo_value:ca" url-encoded
  expect_match(multi$request$url, "geo_value%3Any") # "geo_value:ny"

  # unnamed ... filters are rejected
  expect_error(
    epidata_aux("nwss", "ca", fetch_args = fetch_args_list(dry_run = TRUE)),
    class = "epidatr__epidata__unnamed_filter"
  )
  # more than the cap warns about URL length (still serializes)
  expect_warning(
    epidata_aux("nwss", geo_value = as.character(1:11), fetch_args = fetch_args_list(dry_run = TRUE)),
    class = "epidatr__epidata__many_filtered_values"
  )
  # deprecated aliases map to their replacements
  expect_warning(
    epidata_aux("nwss", issues = "<2024-01-01", fetch_args = fetch_args_list(dry_run = TRUE)),
    regexp = "Use `report_time` instead"
  )
  expect_warning(
    epidata_aux("nwss", time_values = "2024-01-01", fetch_args = fetch_args_list(dry_run = TRUE)),
    regexp = "Use `reference_time` instead"
  )
})

# aux_schema (key columns) + aux_data (CSV)
mock_aux_connected <- function(keys, aux_csv) {
  key_json <- paste0('"', keys, '"', collapse = ",")
  function(req, ...) {
    schema_json <- sprintf('{"nwss":{"key_columns":[%s],"value_columns":[]}}', key_json)
    if (grepl("aux_schema", req$url)) {
      to_httr2_response(schema_json) # nolint: object_usage_linter.
    } else {
      to_httr2_response(aux_csv) # nolint: object_usage_linter.
    }
  }
}

# Shared aux table for the merge test: three keys, some with two revisions whose
# dates straddle the base report times (so as-of vs uniform differ), plus a
# non-key `county_fips` to check shared columns aren't clobbered.
aux_versions_keys <- c("report_time", "geo_value", "reference_time", "sample_index")
aux_versions_csv <- paste(
  "report_time,geo_value,reference_time,sample_index,county_fips,population_served,label",
  "2024-02-01T00:00:00Z,ca,2024-01-01,A,001,100,p1",
  "2024-05-01T00:00:00Z,ca,2024-01-01,A,001,200,p2", # newer ca/01-01/A revision
  "2024-02-01T00:00:00Z,ca,2024-01-08,A,001,300,p3",
  "2024-01-01T00:00:00Z,ny,2024-01-01,B,001,350,p0",
  "2024-04-01T00:00:00Z,ny,2024-01-01,B,001,400,p4", # newer ny revision (after 03-01)
  sep = "\n"
)

test_that("epidata_aux merge is version-aware: archive per-row vs snapshot uniform", {
  local_mocked_bindings(
    req_perform = mock_aux_connected(aux_versions_keys, aux_versions_csv),
    .package = "httr2"
  )

  # Archive: each row as-of its own report_time, never a newer version; too-early
  # or unknown keys -> NA; a shared non-key column (county_fips) is preserved.
  archive <- tibble::tibble(
    geo_value = c("ca", "ca", "ca", "ny", "tx"),
    reference_time = as.Date(c("2024-01-01", "2024-01-01", "2024-01-08", "2024-01-01", "2024-01-01")),
    sample_index = c("A", "A", "A", "B", "C"),
    report_time = as.POSIXct(c("2024-01-15", "2024-03-01", "2024-06-01", "2024-03-01", "2024-03-01"), tz = "UTC"),
    county_fips = "999",
    value = 1:5
  )
  attr(archive, "cast_source") <- "nwss"
  attr(archive, "cast_kind") <- "archive"
  expect_warning(out <- epidata_aux(archive), class = "epidatr__epidata__aux_unmatched")
  # 01-15 predates aux -> NA; 03-01 -> 02-01 (not newer 05-01); 06-01 -> 300;
  # ny 03-01 -> 01-01 (not newer 04-01); tx key absent -> NA
  expect_equal(out$population_served, c(NA, "100", "300", "350", NA))
  expect_equal(out$label, c(NA, "p1", "p3", "p0", NA)) # a second value column
  expect_equal(out$county_fips, rep("999", 5)) # shared non-key not clobbered
  expect_equal(out$value, 1:5) # base rows and order preserved

  # Snapshot: single-version view -> every row as-of the cutoff (max = 06-01),
  # a different result than the archive on the same aux.
  snapshot <- tibble::tibble(
    geo_value = c("ca", "ca", "ny"),
    reference_time = as.Date(c("2024-01-01", "2024-01-08", "2024-01-01")),
    sample_index = c("A", "A", "B"),
    report_time = as.POSIXct(c("2024-03-01", "2024-06-01", "2024-03-01"), tz = "UTC"),
    value = 1:3
  )
  attr(snapshot, "cast_source") <- "nwss"
  attr(snapshot, "cast_kind") <- "snapshot"
  out <- epidata_aux(snapshot)
  # ca/01-01/A -> 200, ca/01-08/A -> 300, ny/01-01/B -> 400
  expect_equal(out$population_served, c("200", "300", "400"))
})

test_that("epidata_aux infers multi-value key filters from the base (<= cap)", {
  seen <- new.env()
  recorder <- function(req, ...) {
    if (grepl("aux_schema", req$url)) {
      to_httr2_response('{"nwss":{"key_columns":["report_time","geo_value"],"value_columns":[]}}')
    } else {
      seen$url <- req$url # capture the forwarded aux_data request
      to_httr2_response(
        "report_time,geo_value,population_served\n2024-02-01T00:00:00Z,ca,100\n2024-02-01T00:00:00Z,ny,200"
      )
    }
  }
  local_mocked_bindings(req_perform = recorder, .package = "httr2")

  base <- tibble::tibble(
    geo_value = c("ca", "ny"), # two distinct values, under the cap -> both pinned
    report_time = as.POSIXct(c("2024-03-01", "2024-03-01"), tz = "UTC"),
    value = 1:2
  )
  attr(base, "cast_source") <- "nwss"
  attr(base, "cast_kind") <- "snapshot"
  epidata_aux(base)
  expect_match(seen$url, "geo_value%3Aca") # "geo_value:ca"
  expect_match(seen$url, "geo_value%3Any") # "geo_value:ny"
})

test_that("epidata_aux connected path: validation, empty base, dry_run cap/forwarding, key errors", {
  tag <- function(df) {
    attr(df, "cast_source") <- "nwss"
    df
  }

  # untagged data frame -> reject
  expect_error(epidata_aux(tibble::tibble(a = 1)), class = "epidatr__epidata__untagged_base")

  # empty base returns unchanged without any fetch
  empty <- tag(tibble::tibble(
    geo_value = character(),
    reference_time = as.Date(character()),
    report_time = as.POSIXct(character(), tz = "UTC"),
    value = numeric()
  ))
  expect_identical(epidata_aux(empty), empty)

  # dry_run surfaces the call: forwards explicit keys AND caps the pull at the
  # base's newest report_time exactly. No more "day + 1" hack, now that
  # report_time is a full timestamp and the API supports an exact "<=" bound.
  # No schema fetch here (would fail unmocked).
  base <- tag(tibble::tibble(
    geo_value = "ca",
    reference_time = as.Date("2024-01-01"),
    report_time = as.POSIXct(c("2024-01-10", "2024-05-20"), tz = "UTC"),
    value = c(1, 2)
  ))
  call <- epidata_aux(base, pcr_target = "x", fetch_args = fetch_args_list(dry_run = TRUE))
  expect_s3_class(call, "epidata_call")
  expect_match(call$request$url, "pcr_target") # explicit ... keys forwarded
  # capped at the exact cutoff, "<=" -> %3C%3D, ":" -> %3A
  expect_match(call$request$url, "report_time_query=%3C%3D2024-05-20T00%3A00%3A00Z")

  snapshot_base <- base
  attr(snapshot_base, "cast_kind") <- "snapshot"
  snap_call <- epidata_aux(snapshot_base, pcr_target = "x", fetch_args = fetch_args_list(dry_run = TRUE))
  expect_match(snap_call$request$url, "snapshot_date=2024-05-20T00%3A00%3A00Z")
  expect_no_match(snap_call$request$url, "report_time_query=")

  # remaining cases share one mocked schema (keys: report_time/geo_value/reference_time)
  local_mocked_bindings(
    req_perform = mock_aux_connected(
      c("report_time", "geo_value", "reference_time"),
      "report_time,geo_value,reference_time,foo\n2024-01-01,ca,2024-01-01,1"
    ),
    .package = "httr2"
  )
  # no key shared between base and aux -> abort
  expect_error(
    epidata_aux(tag(tibble::tibble(report_time = as.Date("2024-02-01"), value = 1))),
    class = "epidatr__epidata__no_merge_keys"
  )
  # `columns` excluding a key column -> abort before the aux data is fetched
  expect_error(
    epidata_aux(
      tag(tibble::tibble(
        geo_value = "ca",
        reference_time = as.Date("2024-01-01"),
        report_time = as.Date("2024-02-01"),
        value = 1
      )),
      columns = "population_served" # drops the reference_time key
    ),
    class = "epidatr__epidata__missing_aux_keys"
  )
})

test_that("disable_missing_meta_warning suppresses the unspecified-fields warning", {
  local_mocked_bindings(
    req_perform = function(req, ...) to_httr2_response("report_time,geo_value,extra_col\n2024-06-01,ca,foo"),
    .package = "httr2"
  )
  call <- create_epidata_call(
    "aux_data/",
    list(source = "nwss"),
    meta = list(
      create_epidata_field_info("report_time", "date"),
      create_epidata_field_info("geo_value", "text")
    ),
    api_version = "cast",
    response_format = "csv"
  )
  expect_warning(fetch(call, fetch_args_list()), class = "epidatr__missing_meta_fields")
  expect_no_warning(fetch(call, fetch_args_list(disable_missing_meta_warning = TRUE)))
})

test_that("comma-joined indicators and geo_types are trimmed of whitespace (#407)", {
  urls <- function(x) {
    if (inherits(x, "epidata_call")) {
      x <- list(x)
    }
    vapply(x, function(z) z$request$url, character(1))
  }
  snap <- epidata_snapshot(
    "nssp",
    "sig1, sig2",
    "state, nation",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_equal(
    urls(snap),
    c(
      "https://delphi.cmu.edu/epidata/v5/snapshot/?source=nssp&signal=sig1%2Csig2&geo_type=state",
      "https://delphi.cmu.edu/epidata/v5/snapshot/?source=nssp&signal=sig1%2Csig2&geo_type=nation"
    )
  )
  arch <- epidata_archive(
    "nssp",
    " sig1 ,sig2 ",
    "state",
    fetch_args = fetch_args_list(dry_run = TRUE)
  )
  expect_no_match(urls(arch), "%20", fixed = TRUE)
  expect_match(urls(arch), "signal=sig1%2Csig2", fixed = TRUE)
})

test_that("API `signal` columns and metadata are translated to `indicator`", {
  csv <- "signal,report_time,geo_type,geo_value,fill_method,reference_time,value\nsig1,2024-12-27T00:00:00Z,nation,us,source,2022-10-01,0.5\n"
  fa <- fetch_args_list(disable_missing_meta_warning = TRUE)
  res <- with_mocked_response(csv, epidata_snapshot("nssp", "sig1", "nation", fetch_args = fa))
  expect_true("indicator" %in% names(res))
  expect_false("signal" %in% names(res))

  json <- '{"nssp":{"signals":["sig1"],"geo_types":["nation"],"key_columns":["signal","geo_value"]}}'
  meta <- with_mocked_response(json, epidata_meta("nssp"))
  expect_identical(meta$indicators, "sig1")
  expect_identical(meta$key_columns, c("indicator", "geo_value"))
})

test_that("`signals =` callers get a `signal` column whichever name the API uses", {
  fa <- fetch_args_list(disable_missing_meta_warning = TRUE)
  for (col in c("signal", "indicator")) {
    csv <- sprintf(
      "%s,report_time,geo_type,geo_value,fill_method,reference_time,value\nsig1,2024-12-27T00:00:00Z,nation,us,source,2022-10-01,0.5\n",
      col
    )
    for (fn in list(epidata, epidata_snapshot)) {
      res <- suppressWarnings(with_mocked_response(
        csv,
        fn(source = "nssp", signals = "sig1", geo_type = "nation", fetch_args = fa)
      ))
      expect_true("signal" %in% names(res))
      expect_false("indicator" %in% names(res))
    }
  }
})
