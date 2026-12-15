# The individual endpoint functions live in this file. Each function creates and
# `epidata_call` object and then calls `fetch()` on it. The endpoint functions
# are the main user-facing functions in this package.
#' @title Shared Documentation for epidatr Parameters
#'
#' @description This is a central text for parameter documentation
#' @name .epidatr_shared_params
#' @keywords internal
#'
#' @return A [`tibble::tibble`] with one row per observation: one location at
#'   one time (and, for versioned data, one issue). The columns are the
#'   fields the endpoint returns; the API documentation linked at the top of
#'   the page describes what each one contains. The `fetch_args` argument
#'   controls the parsing, e.g. `fields` restricts the columns.
#'
#' @param auth string. Your restricted access key (not the same as API key).
#' @param locations character. List of locations to fetch.
#' @param states character. List of states to fetch, formatted as two letter state abbreviations.
#' @param regions character. List of regions to fetch.
#' @param epiweeks [`timeset`]. Epiweeks to fetch. Supports
#'  [`epirange()`] and defaults to all ("*") dates. Format as
#'  `epirange(startweek, endweek)`, where startweek and endweek are of the form
#'  YYYYWW (string or numeric).
#' @param time_type string. The temporal resolution of the data (either "day" or
#'  "week", depending on signal).
#' @param names character. Sensor names to fetch.
#' @param dates [`timeset`]. Dates to fetch. Supports
#'   [`epirange()`] and defaults to all ("*") dates.
#' @param time_values [`timeset`]. Dates or epiweeks to fetch.
#'   Supports [`epirange()`] and defaults to all ("*") dates.
#' @param as_of Date. Optionally, the as-of date for the issues to fetch.
#'   See the "Data Versioning" section for details.
#' @param issues [`timeset`]. Optionally, the issue(s) of the
#'   data to fetch. See the "Data Versioning" section for details.
#' @param lag integer. Optionally, the lag of the issues to fetch.
#'   See the "Data Versioning" section for details.
#' @param fetch_args [`fetch_args_list()`]. Additional arguments to pass
#'   to `fetch()`. See `fetch_args_list()` for details.
#' @param ... not used for values, forces later arguments to bind by name
#'
#' @section Data Versioning:
#' Several endpoints support retrieving historical versions of the data.
#' The following parameters control this and are mutually exclusive (only
#' one can be provided at a time).
#' \itemize{
#'   \item \code{as_of}: (Date) Retrieve the data as it was on this date.
#'   \item \code{issues}: [`timeset`] Retrieve data from a
#'     specific issue date or range of dates.
#'   \item \code{lag}: (integer) Retrieve data with a specific lag from
#'     its issue date.
#' }
#'
#' If none of these is specified, the most recent version of the data is
#' returned.
#'
#' See `vignette("versioned-data")` for details and more ways to specify
#' versioned data.
#'
#' @section See also:
#' For example queries showing how to discover signals and build calls,
#' see `vignette("signal-discovery", package = "epidatr")`.
NULL
#' CDC total and by topic webpage visits
#'
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/cdc.html>
#'
#'
#' @examples
#' \dontrun{
#' pvt_cdc(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   locations = "fl,ca",
#'   epirange(201501, 201601)
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See [US Regions and States codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-regions-and-states) # nolint
#'   for details.
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_cdc <- function(
  auth,
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pvt_cdc")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "cdc/",
    list(
      auth = auth,
      locations = locations,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("num1", "int"),
      create_epidata_field_info("num2", "int"),
      create_epidata_field_info("num3", "int"),
      create_epidata_field_info("num4", "int"),
      create_epidata_field_info("num5", "int"),
      create_epidata_field_info("num6", "int"),
      create_epidata_field_info("num7", "int"),
      create_epidata_field_info("num8", "int"),
      create_epidata_field_info("total", "int"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Helper for finding COVID hospitalization facilities
#'
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs:
#' <https://cmu-delphi.github.io/delphi-epidata/api/covid_hosp_facility_lookup.html>
#'
#' Obtains unique identifiers and other metadata for COVID hospitalization
#' facilities of interest. This is a companion endpoint to the
#' [`pub_covid_hosp_facility()`] endpoint.
#'
#' @details Only one location argument needs to be specified.
#' Combinations of the arguments are not currently supported.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_covid_hosp_facility_lookup(state = "fl")
#' pub_covid_hosp_facility_lookup(city = "southlake")
#'
#' @inheritParams .epidatr_shared_params
#' @param state string. A two-letter character state abbreviation.
#'   See [US states codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-states)
#'   for details.
#' @param ccn string. A facility CMS certification number.
#' @param city string. A city name.
#' @param zip string. A 5-digit zip code.
#' @param fips_code string. A 5-digit fips county code, zero-padded.
#' @inherit .epidatr_shared_params return
#'
#' @seealso [`pub_covid_hosp_facility()`], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
pub_covid_hosp_facility_lookup <- function(
  ...,
  state = NULL,
  ccn = NULL,
  city = NULL,
  zip = NULL,
  fips_code = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_covid_hosp_facility_lookup")
  assert_character_param("state", state, len = 1, required = FALSE)
  assert_character_param("ccn", ccn, len = 1, required = FALSE)
  assert_character_param("city", city, len = 1, required = FALSE)
  assert_character_param("zip", zip, len = 1, required = FALSE)
  assert_character_param("fips_code", fips_code, len = 1, required = FALSE)
  if (
    missing(state) &&
      missing(ccn) &&
      missing(city) &&
      missing(zip) &&
      missing(fips_code)
  ) {
    cli::cli_abort(
      "One of {.arg state}, {.arg ccn}, {.arg city}, {.arg zip}, or {.arg fips_code} is required.",
      class = "epidatr__pub_covid_hosp_facility_lookup__missing_required_args"
    )
  }
  if (
    sum(
      !missing(state),
      !missing(ccn),
      !missing(city),
      !missing(zip),
      !missing(fips_code)
    ) >
      1
  ) {
    cli::cli_abort(
      "Only one of {.arg state}, {.arg ccn}, {.arg city}, {.arg zip}, or {.arg fips_code} can be specified.",
      class = "epidatr__pub_covid_hosp_facility_lookup__too_many_args"
    )
  }
  create_epidata_call(
    "covid_hosp_facility_lookup/",
    list(
      state = state,
      ccn = ccn,
      city = city,
      zip = zip,
      fips_code = fips_code
    ),
    list(
      create_epidata_field_info("hospital_pk", "text"),
      create_epidata_field_info("state", "text"),
      create_epidata_field_info("ccn", "text"),
      create_epidata_field_info("hospital_name", "text"),
      create_epidata_field_info("address", "text"),
      create_epidata_field_info("city", "text"),
      create_epidata_field_info("zip", "text"),
      create_epidata_field_info("hospital_subtype", "text"),
      create_epidata_field_info("fips_code", "text"),
      create_epidata_field_info("is_metro_micro", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' COVID hospitalizations by facility
#'
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs:
#' <https://cmu-delphi.github.io/delphi-epidata/api/covid_hosp_facility.html>
#'
#' Obtains the COVID-19 reported patient impact and hospital capacity data by
#' facility. This dataset is provided by the US Department of Health & Human
#' Services. The companion function [`pub_covid_hosp_facility_lookup()`] can be
#' used to look up facility identifiers in a variety of ways.
#'
#' @details Starting October 1, 2022, some facilities are only required to
#' report annually.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_covid_hosp_facility(
#'   hospital_pks = "100075",
#'   collection_weeks = epirange(20200101, 20200501)
#' )
#'
#' pub_covid_hosp_facility(
#'   hospital_pks = "050063",
#'   collection_weeks = epirange(20240101, 20240301)
#' )
#'
#' @inheritParams .epidatr_shared_params
#' @param hospital_pks character. Facility identifiers.
#' @param collection_weeks [`timeset`]. Dates (corresponding to epiweeks) to
#'  fetch. Defaults to all ("*") dates.
#' @param publication_dates [`timeset`]. Publication dates to fetch.
#' @inherit .epidatr_shared_params return
#'
#' @importFrom checkmate test_class test_integerish test_character
#'
#' @seealso [`pub_covid_hosp_facility()`], [`epirange()`], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
#
pub_covid_hosp_facility <- function(
  hospital_pks,
  collection_weeks = "*",
  ...,
  publication_dates = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_covid_hosp_facility")
  collection_weeks <- get_wildcard_equivalent_dates(collection_weeks, "day")
  assert_character_param("hospital_pks", hospital_pks)
  collection_weeks <- validate_timeset_input(
    "collection_weeks",
    collection_weeks
  )
  publication_dates <- validate_timeset_input(
    "publication_dates",
    publication_dates,
    required = FALSE
  )
  # Confusingly, the endpoint expects `collection_weeks` to be in day format,
  # but correspond to epiweeks. Allow `collection_weeks` to be provided in
  # either day or week format.
  coercion_msg <- c(
    "`collection_weeks` is in week format but `pub_covid_hosp_facility`
       expects day format; dates will be converted to day format but may not
       correspond exactly to desired time range"
  )
  assert_valid_epiweeks("collection_weeks", collection_weeks)
  if (
    test_class(collection_weeks, "EpiRange") &&
      nchar(collection_weeks$from) == 6
  ) {
    cli::cli_warn(coercion_msg, class = "epidatr__epirange_week_coercion")
    collection_weeks <- reformat_epirange(collection_weeks, to_type = "day")
    # Single week date.
  } else if (
    (test_integerish(collection_weeks) || test_character(collection_weeks)) &&
      nchar(collection_weeks) == 6
  ) {
    cli::cli_warn(coercion_msg, class = "epidatr__single_week_coercion")
    collection_weeks <- parse_api_week(collection_weeks)
  }
  create_epidata_call(
    "covid_hosp_facility/",
    list(
      hospital_pks = hospital_pks,
      collection_weeks = collection_weeks,
      publication_dates = publication_dates
    ),
    list(
      create_epidata_field_info("hospital_pk", "text"),
      create_epidata_field_info("state", "text"),
      create_epidata_field_info("ccn", "text"),
      create_epidata_field_info("hospital_name", "text"),
      create_epidata_field_info("address", "text"),
      create_epidata_field_info("city", "text"),
      create_epidata_field_info("zip", "text"),
      create_epidata_field_info("hospital_subtype", "text"),
      create_epidata_field_info("fips_code", "text"),
      create_epidata_field_info("publication_date", "date"),
      create_epidata_field_info("collection_week", "date"),
      create_epidata_field_info("is_metro_micro", "bool"),
      create_epidata_field_info("total_beds_7_day_sum", "int"),
      create_epidata_field_info("all_adult_hospital_beds_7_day_sum", "int"),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_beds_7_day_sum",
        "int"
      ),
      create_epidata_field_info("inpatient_beds_used_7_day_sum", "int"),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_bed_occupied_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_suspected_covid_7d_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hospitalized_confirmed_covid_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_suspected_covid_7d_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hospitalized_confirmed_covid_7_day_sum",
        "int"
      ),
      create_epidata_field_info("inpatient_beds_7_day_sum", "int"),
      create_epidata_field_info("total_icu_beds_7_day_sum", "int"),
      create_epidata_field_info(
        "total_staffed_adult_icu_beds_7_day_sum",
        "int"
      ),
      create_epidata_field_info("icu_beds_used_7_day_sum", "int"),
      create_epidata_field_info(
        "staffed_adult_icu_bed_occupancy_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_suspected_covid_7d_sum",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_covid_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "icu_patients_confirmed_influenza_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hosp_confirmed_influenza_and_covid_7d_sum",
        "int"
      ),
      create_epidata_field_info("total_beds_7_day_coverage", "int"),
      create_epidata_field_info(
        "all_adult_hospital_beds_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_beds_7_day_coverage",
        "int"
      ),
      create_epidata_field_info("inpatient_beds_used_7_day_coverage", "int"),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_bed_occupied_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_suspected_covid_7d_cov",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hospitalized_confirmed_covid_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_suspected_covid_7d_cov",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_covid_7d_cov",
        "int"
      ),
      create_epidata_field_info("inpatient_beds_7_day_coverage", "int"),
      create_epidata_field_info("total_icu_beds_7_day_coverage", "int"),
      create_epidata_field_info(
        "total_staffed_adult_icu_beds_7_day_coverage",
        "int"
      ),
      create_epidata_field_info("icu_beds_used_7_day_coverage", "int"),
      create_epidata_field_info(
        "staffed_adult_icu_bed_occupancy_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_suspected_covid_7d_cov",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_covid_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "icu_patients_confirmed_influenza_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hosp_confirmed_influenza_and_covid_7d_cov",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_18_19_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_20_29_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_30_39_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_40_49_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_50_59_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_60_69_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_70_79_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_80plus_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_unknown_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_confirmed_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_covid_ed_visits_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_18_19_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_20_29_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_30_39_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_40_49_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_50_59_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_60_69_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_70_79_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_80plus_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_unknown_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_suspected_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_total_ed_visits_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_influenza_confirmed_7_day_sum",
        "int"
      ),
      create_epidata_field_info("total_beds_7_day_avg", "float"),
      create_epidata_field_info("all_adult_hospital_beds_7_day_avg", "float"),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_beds_7_day_avg",
        "float"
      ),
      create_epidata_field_info("inpatient_beds_used_7_day_avg", "float"),
      create_epidata_field_info(
        "all_adult_hospital_inpatient_bed_occupied_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_suspected_covid_7d_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_adult_patients_hospitalized_confirmed_covid_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_suspected_covid_7d_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hospitalized_confirmed_covid_7_day_avg",
        "float"
      ),
      create_epidata_field_info("inpatient_beds_7_day_avg", "float"),
      create_epidata_field_info("total_icu_beds_7_day_avg", "float"),
      create_epidata_field_info(
        "total_staffed_adult_icu_beds_7_day_avg",
        "float"
      ),
      create_epidata_field_info("icu_beds_used_7_day_avg", "float"),
      create_epidata_field_info(
        "staffed_adult_icu_bed_occupancy_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_suspected_covid_7d_avg",
        "float"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_covid_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "icu_patients_confirmed_influenza_7_day_avg",
        "float"
      ),
      create_epidata_field_info(
        "total_patients_hosp_confirmed_influenza_and_covid_7d_avg",
        "float"
      ),
      create_epidata_field_info("geocoded_hospital_address", "text"),
      create_epidata_field_info("hhs_ids", "text"),
      create_epidata_field_info("is_corrected", "bool"),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_confirmed_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_suspected_7_day_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_patients_covid_vaccinated_doses_all_7_day",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_patients_covid_vaccinated_doses_all_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_patients_covid_vaccinated_doses_one_7_day",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_patients_covid_vaccinated_doses_one_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_personnel_covid_vaccd_doses_administered_7_day",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_personnel_covid_vaccd_doses_administered_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_all_7_day",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_all_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_none_7_day",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_none_7_day_sum",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_one_7_day",
        "int"
      ),
      create_epidata_field_info(
        "total_personnel_covid_vaccinated_doses_one_7_day_sum",
        "int"
      )
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' COVID hospitalizations by state
#'
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/covid_hosp.html>.
#'
#' Obtains the COVID-19 reported patient impact and hospital capacity data by
#' state. This dataset is provided by the US Department of Health & Human
#' Services.
#'
#' @details Starting October 1, 2022, some facilities are only required to
#' report annually.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_covid_hosp_state_timeseries(
#'   states = "fl",
#'   dates = epirange(20200101, 20200501)
#' )
#'
#' @inheritParams .epidatr_shared_params
#' @param states character. Two-letter state abbreviations.
#'   See [US states codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-states)
#'   for details.
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
#
pub_covid_hosp_state_timeseries <- function(
  states,
  dates = "*",
  ...,
  as_of = NULL,
  issues = NULL,
  fetch_args = fetch_args_list()
) {
  # Check parameters
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_covid_hosp_state_timeseries")
  if (missing(states)) {
    cli::cli_abort(
      "`states` is required",
      class = "epidatr__pub_covid_hosp_state_timeseries__missing_required_args"
    )
  }
  assert_exclusive(issues = issues, as_of = as_of)
  dates <- get_wildcard_equivalent_dates(dates, "day")
  assert_character_param("states", states)
  dates <- validate_timeset_input("dates", dates)
  as_of <- validate_date_input("as_of", as_of, len = 1, required = FALSE)
  issues <- validate_timeset_input("issues", issues, required = FALSE)
  create_epidata_call(
    "covid_hosp_state_timeseries/",
    list(
      states = states,
      dates = dates,
      issues = issues,
      as_of = as_of
    ),
    list(
      create_epidata_field_info("state", "text"),
      create_epidata_field_info("issue", "date"),
      create_epidata_field_info("date", "date"),
      create_epidata_field_info("critical_staffing_shortage_today_yes", "bool"),
      create_epidata_field_info("critical_staffing_shortage_today_no", "bool"),
      create_epidata_field_info(
        "critical_staffing_shortage_today_not_reported",
        "bool"
      ),
      create_epidata_field_info(
        "critical_staffing_shortage_anticipated_within_week_yes",
        "bool"
      ),
      create_epidata_field_info(
        "critical_staffing_shortage_anticipated_within_week_no",
        "bool"
      ),
      create_epidata_field_info(
        "critical_staffing_shortage_anticipated_within_week_not_reported",
        "bool"
      ),
      create_epidata_field_info("hospital_onset_covid", "int"),
      create_epidata_field_info("hospital_onset_covid_coverage", "int"),
      create_epidata_field_info("inpatient_beds", "int"),
      create_epidata_field_info("inpatient_beds_coverage", "int"),
      create_epidata_field_info("inpatient_beds_used", "int"),
      create_epidata_field_info("inpatient_beds_used_coverage", "int"),
      create_epidata_field_info("inpatient_beds_used_covid", "int"),
      create_epidata_field_info("inpatient_beds_used_covid_coverage", "int"),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_confirmed",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_confirmed_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_suspected",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_pediatric_covid_suspected_coverage",
        "int"
      ),
      create_epidata_field_info("staffed_adult_icu_bed_occupancy", "int"),
      create_epidata_field_info(
        "staffed_adult_icu_bed_occupancy_coverage",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_suspected_covid",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_suspected_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_covid",
        "int"
      ),
      create_epidata_field_info(
        "staffed_icu_adult_patients_confirmed_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_suspected_covid",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_suspected_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_covid",
        "int"
      ),
      create_epidata_field_info(
        "total_adult_patients_hosp_confirmed_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_suspected_covid",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_suspected_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_covid",
        "int"
      ),
      create_epidata_field_info(
        "total_pediatric_patients_hosp_confirmed_covid_coverage",
        "int"
      ),
      create_epidata_field_info("total_staffed_adult_icu_beds", "int"),
      create_epidata_field_info("total_staffed_adult_icu_beds_coverage", "int"),
      create_epidata_field_info("inpatient_beds_utilization_coverage", "int"),
      create_epidata_field_info("inpatient_beds_utilization_numerator", "int"),
      create_epidata_field_info(
        "inpatient_beds_utilization_denominator",
        "int"
      ),
      create_epidata_field_info(
        "percent_of_inpatients_with_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "percent_of_inpatients_with_covid_numerator",
        "int"
      ),
      create_epidata_field_info(
        "percent_of_inpatients_with_covid_denominator",
        "int"
      ),
      create_epidata_field_info(
        "inpatient_bed_covid_utilization_coverage",
        "int"
      ),
      create_epidata_field_info(
        "inpatient_bed_covid_utilization_numerator",
        "int"
      ),
      create_epidata_field_info(
        "inpatient_bed_covid_utilization_denominator",
        "int"
      ),
      create_epidata_field_info(
        "adult_icu_bed_covid_utilization_coverage",
        "int"
      ),
      create_epidata_field_info(
        "adult_icu_bed_covid_utilization_numerator",
        "int"
      ),
      create_epidata_field_info(
        "adult_icu_bed_covid_utilization_denominator",
        "int"
      ),
      create_epidata_field_info("adult_icu_bed_utilization_coverage", "int"),
      create_epidata_field_info("adult_icu_bed_utilization_numerator", "int"),
      create_epidata_field_info("adult_icu_bed_utilization_denominator", "int"),
      create_epidata_field_info("inpatient_beds_utilization", "float"),
      create_epidata_field_info("percent_of_inpatients_with_covid", "float"),
      create_epidata_field_info("inpatient_bed_covid_utilization", "float"),
      create_epidata_field_info("adult_icu_bed_covid_utilization", "float"),
      create_epidata_field_info("adult_icu_bed_utilization", "float"),
      create_epidata_field_info("geocoded_state", "text"),
      create_epidata_field_info("deaths_covid", "int"),
      create_epidata_field_info("deaths_covid_coverage", "int"),
      create_epidata_field_info("icu_patients_confirmed_influenza", "int"),
      create_epidata_field_info(
        "icu_patients_confirmed_influenza_coverage",
        "int"
      ),
      create_epidata_field_info(
        "on_hand_supply_therapeutic_a_casirivimab_imdevimab_courses",
        "int"
      ),
      create_epidata_field_info(
        "on_hand_supply_therapeutic_b_bamlanivimab_courses",
        "int"
      ),
      create_epidata_field_info(
        "on_hand_supply_therapeutic_c_bamlanivimab_etesevimab_courses",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_18_19",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_18_19_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_20_29",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_20_29_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_30_39",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_30_39_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_40_49",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_40_49_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_50_59",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_50_59_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_60_69",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_60_69_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_70_79",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_70_79_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_80plus",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_80plus_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_unknown",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_confirmed_unknown_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_18_19",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_18_19_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_20_29",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_20_29_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_30_39",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_30_39_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_40_49",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_40_49_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_50_59",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_50_59_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_60_69",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_60_69_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_70_79",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_70_79_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_80plus",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_80plus_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_unknown",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_adult_covid_suspected_unknown_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_influenza_confirmed",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_admission_influenza_confirmed_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_deaths_covid_and_influenza",
        "int"
      ),
      create_epidata_field_info(
        "previous_day_deaths_covid_and_influenza_coverage",
        "int"
      ),
      create_epidata_field_info("previous_day_deaths_influenza", "int"),
      create_epidata_field_info(
        "previous_day_deaths_influenza_coverage",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_therapeutic_a_casirivimab_imdevimab_courses_used",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_therapeutic_b_bamlanivimab_courses_used",
        "int"
      ),
      create_epidata_field_info(
        "previous_week_therapeutic_c_bamlanivimab_etesevimab_courses_used",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_covid",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_covid_coverage",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza",
        "int"
      ),
      create_epidata_field_info(
        "total_patients_hospitalized_confirmed_influenza_coverage",
        "int"
      )
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Metadata for the COVIDcast endpoint
#'
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs:
#' <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_meta.html>.
#'
#' Fetch a summary of metadata for all sources and signals that are available in
#' the API, along with basic summary statistics such as the dates they are
#' available, the geographic levels at which they are reported, and etc.
#'
#' The result can be filtered server-side by passing `signals`, `time_type`,
#' and/or `geo_type`. Omitted filters (the default) return metadata for
#' everything.
#'
#' @inheritParams .epidatr_shared_params
#' @param signals character. Optionally, the signals to return metadata for,
#'   each formatted as `"source:signal"` (e.g. `"fb-survey:smoothed_cli"`).
#'   Defaults to all signals.
#' @param geo_type string. Optionally, a single geographic resolution to return
#'   metadata for (see:
#'   <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_geography.html>).
#'   Defaults to all geographic resolutions.
#'
#' @inherit .epidatr_shared_params return
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_covidcast_meta()
#' # All signals from the Facebook survey data source
#' pub_covidcast_meta(
#'   signals = "fb-survey:*"
#' )
#' # All signals with time_type "day".
#' pub_covidcast_meta(
#'   time_type = "day",
#' )
#' # All signals with geo_type "state".
#' pub_covidcast_meta(
#'   geo_type = "state",
#' )
#'
#' @seealso [pub_covidcast()],[covidcast_epidata()], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
pub_covidcast_meta <- function(
  signals = NULL,
  time_type = NULL,
  geo_type = NULL,
  fetch_args = fetch_args_list()
) {
  warn_v4_sunset("pub_covidcast_meta")
  assert_character_param("signals", signals, required = FALSE)
  assert_character_param("time_type", time_type, len = 1, required = FALSE)
  assert_character_param("geo_type", geo_type, len = 1, required = FALSE)
  create_epidata_call(
    "covidcast_meta/",
    list(
      signals = signals,
      time_types = time_type,
      geo_types = geo_type
    ),
    list(
      create_epidata_field_info("data_source", "text"),
      create_epidata_field_info("signal", "text"),
      create_epidata_field_info(
        "time_type",
        "categorical",
        categories = c("week", "day")
      ),
      create_epidata_field_info(
        "geo_type",
        "categorical",
        categories = c(
          "nation",
          "msa",
          "hrr",
          "hhs",
          "state",
          "county",
          "dma",
          "hsa_nci"
        )
      ),
      create_epidata_field_info("min_time", "int"),
      create_epidata_field_info("max_time", "int"),
      create_epidata_field_info("num_locations", "int"),
      create_epidata_field_info("min_value", "float"),
      create_epidata_field_info("max_value", "float"),
      create_epidata_field_info("mean_value", "float"),
      create_epidata_field_info("stdev_value", "float"),
      create_epidata_field_info("last_update", "timestamp"),
      create_epidata_field_info("max_issue", "int"),
      create_epidata_field_info("min_lag", "int"),
      create_epidata_field_info("max_lag", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Various COVID and flu signals via the COVIDcast endpoint
#'
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_signals.html>
#'
#' Despite its name, this was Delphi's primary endpoint for much more than COVID-19
#' data: it also served influenza, wastewater, hospitalization, survey, and other
#' signals from a wide variety of sources. See the API documentation link above
#' for more. Delphi's [COVIDcast public
#' dashboard](https://delphi.cmu.edu/covidcast/) is powered by this endpoint.
#' Use [covidcast_epidata()] to list the sources and signals it holds, and
#' `vignette("migration-guide")` to find their V5 equivalents.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_covidcast(
#'   source = "jhu-csse",
#'   signals = "confirmed_7dav_incidence_prop",
#'   geo_type = "state",
#'   time_type = "day",
#'   geo_values = c("ca", "fl"),
#'   time_values = epirange(20200601, 20200801)
#' )
#' pub_covidcast(
#'   source = "jhu-csse",
#'   signals = "confirmed_7dav_incidence_prop",
#'   geo_type = "state",
#'   time_type = "day",
#'   geo_values = "*",
#'   time_values = epirange(20200601, 20200801)
#' )
#'
#' @inheritParams .epidatr_shared_params
#' @param source string. The data source to query (see:
#'   <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_signals.html>).
#' @param signals string. The signals to query from a specific source (see:
#'   <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_signals.html>).
#' @param geo_type string. The geographic resolution of the data (see:
#'   <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_geography.html>).
#' @param geo_values character. The geographies to return. Defaults to all
#'  ("*") geographies within requested geographic resolution (see:
#'  <https://cmu-delphi.github.io/delphi-epidata/api/covidcast_geography.html>.).
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @seealso [pub_covidcast_meta()], [covidcast_epidata()], [epirange()], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
pub_covidcast <- function(
  source,
  signals,
  geo_type,
  time_type,
  geo_values = "*",
  time_values = "*",
  ...,
  as_of = NULL,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  warn_v4_sunset("pub_covidcast")
  # Check parameters
  if (
    missing(source) ||
      missing(signals) ||
      missing(time_type) ||
      missing(geo_type)
  ) {
    cli::cli_abort(
      "`source`, `signals`, `time_type`, and `geo_type` are all required",
      class = "epidatr__pub_covidcast__missing_required_args"
    )
  }
  assert_exclusive(
    issues = issues,
    lag = lag,
    as_of = as_of,
    class = "epidatr__pub_covidcast__too_many_issue_params"
  )
  assert_character_param("data_source", source, len = 1)
  assert_character_param("signals", signals)
  assert_character_param("time_type", time_type, len = 1)
  assert_character_param("geo_type", geo_type, len = 1)
  # Check time_type first so a typo like "epiweek" gets a clear error, and so
  # the values below can be checked against it.
  checkmate::assert_subset(time_type, c("day", "week"))
  time_values <- validate_timeset_input("time_values", time_values, granularity = time_type)
  assert_character_param("geo_values", geo_values)
  as_of <- validate_date_input("as_of", as_of, len = 1, required = FALSE)
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = time_type)
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  if (source == "nchs-mortality" && time_type != "week") {
    cli::cli_abort(
      "{source} data is only available at the week level",
      class = "epidatr__nchs_week_only"
    )
  }
  if (source == "nssp" && time_type != "week") {
    cli::cli_abort(
      "{source} data is only available at the week level",
      class = "epidatr__nchs_week_only"
    )
  }
  create_epidata_call(
    "covidcast/",
    list(
      data_source = source,
      signals = signals,
      geo_type = geo_type,
      time_type = time_type,
      geo_values = geo_values,
      time_values = time_values,
      as_of = as_of,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("source", "text"),
      create_epidata_field_info("signal", "text"),
      create_epidata_field_info(
        "geo_type",
        "categorical",
        categories = c(
          "nation",
          "msa",
          "hrr",
          "hhs",
          "state",
          "county",
          "dma",
          "hsa_nci"
        )
      ),
      create_epidata_field_info(
        "time_type",
        "categorical",
        categories = c("day", "week")
      ),
      create_epidata_field_info("geo_value", "text"),
      create_epidata_field_info(
        "time_value",
        switch(time_type, day = "date", week = "epiweek")
      ),
      create_epidata_field_info(
        "issue",
        switch(time_type, day = "date", week = "epiweek")
      ),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("value", "float"),
      create_epidata_field_info("stderr", "float"),
      create_epidata_field_info("sample_size", "float"),
      create_epidata_field_info("direction", "float"),
      create_epidata_field_info("missing_value", "int"),
      create_epidata_field_info("missing_stderr", "int"),
      create_epidata_field_info("missing_sample_size", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Get cast-API source metadata
#'
#' @description
#' `epidata_meta` returns source-level metadata from the cast-API,
#' including `report_time` ranges, `reference_time` ranges, and lists of
#' available indicators and geo types.
#'
#' @param source string. The data source to query. If `NULL` (default), returns
#'   metadata for all available sources. If specified, returns metadata for
#'   the given source.
#' @inheritParams .epidatr_shared_params
#' @return list. If `source` is `NULL`, a named list of source metadata objects.
#'   If `source` is specified, the metadata list for that source.
#' @seealso [epidata_snapshot()], [epidata_archive()], [epidata()], [epirange()], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
epidata_meta <- function(source = NULL, fetch_args = fetch_args_list()) {
  assert_character_param("source", source, len = 1, required = FALSE)
  res <- create_epidata_call(
    endpoint = "metadata/",
    params = list(source = source),
    api_version = "cast",
    response_format = "json"
  ) %>%
    request_epidata(fetch_args = fetch_args)
  if (is.list(res) && !inherits(res, "epidata_call")) {
    res <- if (is.null(source)) {
      lapply(res, normalize_cast_source_meta)
    } else if (source %in% names(res)) {
      normalize_cast_source_meta(res[[source]])
    } else {
      res
    }
  }
  res
}
#' cast-API snapshot and archive queries
#'
#' @description
#' - `epidata_snapshot` fetches a snapshot of indicators as they appeared at a
#'   specific date (or the latest available if `snapshot_date` is omitted).
#' - `epidata_archive` fetches the full version history of indicators across all
#'   available issues.
#' - `epidata` is a wrapper that routes to one of the above based
#'   on which versioning argument is supplied.
#'
#' For a source's indicators, geo types, and extra key columns, see its API docs,
#' e.g. NWSS: <https://cmu-delphi.github.io/delphi-epidata/api/v5-signals/nwss.html>.
#'
#' @inheritParams pub_covidcast
#' @param source string. The data source to query (e.g., `"nssp"`, `"nhsn"`).
#'   Use [epidata_meta()] to discover available sources.
#' @param geo_values Optional. Geographies to return, as a character vector,
#'   a list, or comma-joined strings (e.g., `"ca,fl"`). `NULL` (default) or
#'   `"*"` returns all geographies for the `geo_type`.
#' @param indicators character vector. One or more indicators to query for the
#'   given source; comma-joined strings (e.g., `"ind1,ind2"`) are also accepted.
#'   Use [epidata_meta()] to discover available indicators. All indicators are
#'   sent comma-joined in a single request per geo type (the cast-API only
#'   accepts one geo type per request) and the results are combined.
#' @param signals `r lifecycle::badge("deprecated")` Use `indicators` instead.
#' @param geo_type character vector. One or more geography types to query
#'   (e.g., `"state"`, `"nation"`, `"county"`); comma-joined strings are also
#'   accepted. Use [epidata_meta()] to discover available geo types for a given
#'   source and indicator.
#' @param reference_time [`timeset`]. Reference time to return (filters on the
#'   `reference_time` column). Supports individual dates, [`epirange()`], or
#'   filter expressions like `">=2024-01-01"`, `"2024-01-01:2024-03-31"`,
#'   `"2024-01-01:"`, and `":2024-03-31"`. Several values match as OR, up to
#'   128 distinct values; for more, request one `epirange()` and filter the
#'   result. `NULL` (default) or `"*"` returns all reference times.
#' @param fill_method string. Optional filter to an imputation method.
#'   The API provides alternatives of the same indicator differing in how
#'   nulls were handled during geographic aggregation: `"source"` means no
#'   imputation or aggregation (raw source data), `"ave"` fills nulls with
#'   the average of neighboring values, and `"zero"` fills nulls with zero.
#'   `NULL` (default) returns all fill methods.
#' @param snapshot_date Date, `POSIXt`, UTC timestamp string (e.g.
#'   `"2025-10-16T13:45:00Z"`), or `NULL`. The snapshot returns the
#'   version of the data that was current at the end of that UTC day. The
#'   time of day is ignored, so `"2025-10-16T10:00:00Z"` and `"2025-10-16"`
#'   return the same release. `NULL` returns the latest available version.
#' @param as_of `r lifecycle::badge("deprecated")` Use `snapshot_date` instead.
#' @param report_time String or [`epirange()`]. A filter on the `report_time`
#'   column. Accepts comparison operators (e.g., `"<2025-10-16"`,
#'   `">=2025-10-16"`, or `"<=2025-10-16T13:45:00Z"` for a UTC timestamp
#'   bound) or an [`epirange()`] for an inclusive date range. The server
#'   reads a timestamp bound as its UTC date, so
#'   `"<=2025-10-16T13:45:00Z"` means `"<=2025-10-16"`.
#'   Bare dates and the `"="` operator are not accepted: use `snapshot_date`
#'   for point-in-time data. Internally maps to the `report_time_query` API
#'   parameter.
#' @param issues `r lifecycle::badge("deprecated")` Use `report_time` instead.
#' @param time_values `r lifecycle::badge("deprecated")` Use `reference_time` instead.
#' @param ... Named filters on extra key columns beyond `geo_value`, such as
#'   `pcr_target = "sars-cov-2"` or `sample_index = c("a", "b")`. Each key
#'   accepts one or more values (matched as OR) and is sent server-side via the
#'   `extra_keys` API parameter to shrink the download. Passing more than 10
#'   values for a key warns.
#' @inherit .epidatr_shared_params return
#'
#' @section Data Versioning:
#' `epidata` supports two mutually exclusive versioning arguments. Pass
#' `snapshot_date` to retrieve data as it appeared on a specific date, or
#' `report_time` to query the archive by when data was reported. If neither is
#' supplied, `epidata` returns the latest available snapshot.
#'
#' @section Empty results:
#' An invalid `geo_type` or `indicators` value for the given `source` raises an
#' error (class `epidatr__epidata__invalid_geo_type` or
#' `epidatr__epidata__invalid_indicators` respectively), looked up via
#' [epidata_meta()]. Otherwise, an empty result warns rather than failing
#' silently: a warning of class `epidatr__empty_indicators` if only some of the
#' requested indicators returned no data, or `epidatr__empty_result` if the whole
#' query came back empty. Pass `fetch_args_list(return_empty = TRUE)` to
#' suppress these errors and warnings and get an empty tibble back instead.
#'
#' @seealso [epidata_meta()], [epirange()], `vignette("signal-discovery")`
#' @keywords endpoint
#' @name cast_api_queries
NULL
#' @rdname cast_api_queries
#' @export
epidata_snapshot <- function(
  source,
  indicators,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  snapshot_date = NULL,
  as_of = lifecycle::deprecated(),
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- FALSE
  if (lifecycle::is_present(signals)) {
    lifecycle::deprecate_warn("1.5.0", "epidata_snapshot(signals)", "epidata_snapshot(indicators)")
    indicators <- signals
    legacy_signals <- TRUE
  }
  if (missing(source) || missing(indicators) || missing(geo_type)) {
    cli::cli_abort(
      "`source`, `indicators`, and `geo_type` are all required",
      class = "epidatr__epidata__missing_required_args"
    )
  }
  extra_keys <- .serialize_key_filters(rlang::list2(...))
  if (lifecycle::is_present(as_of)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_snapshot(as_of)",
      details = paste(
        "The `as_of` argument is deprecated and will be removed in a future version.",
        "Use `snapshot_date` instead."
      )
    )
    snapshot_date <- as_of
  }
  if (lifecycle::is_present(time_values)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_snapshot(time_values)",
      details = paste(
        "The `time_values` argument is deprecated and will be removed in a future version.",
        "Use `reference_time` instead."
      )
    )
    reference_time <- time_values
  }
  assert_character_param("source", source, len = 1)
  assert_character_param("indicators", indicators)
  assert_character_param("geo_type", geo_type)
  assert_character_param("fill_method", fill_method, len = 1, required = FALSE)
  assert_report_time_param("snapshot_date", snapshot_date, len = 1, required = FALSE)
  # Accept comma-joined indicator/geo_type strings.
  indicators <- split_comma_param("indicators", indicators)
  geo_type <- split_comma_param("geo_type", geo_type)
  # One request per geo_type. The cast-API accepts a single geo_type per query,
  # but indicators are sent comma-joined in one request each.
  fetched <- lapply(geo_type, function(g) {
    create_epidata_call(
      endpoint = "snapshot/",
      params = rlang::list2(
        source = source,
        !!api_indicator_param := indicators,
        geo_type = g,
        geo_value = format_geo_values(geo_values),
        reference_times = format_time_filter(reference_time, "reference_time"),
        fill_method = fill_method,
        snapshot_date = format_report_time_bound(snapshot_date),
        extra_keys = extra_keys,
        limit = fetch_args$limit
      ),
      meta = list(
        create_epidata_field_info("indicator", "text"),
        create_epidata_field_info("report_time", "datetimetz"),
        create_epidata_field_info("geo_type", "text"),
        create_epidata_field_info("geo_value", "text"),
        create_epidata_field_info("fill_method", "text"),
        create_epidata_field_info("reference_time", "date"),
        create_epidata_field_info("value", "float"),
        create_epidata_field_info("ci_lower", "float"), # nickel_beta, va_respiratory, sleepcycle
        create_epidata_field_info("ci_upper", "float"), # nickel_beta, va_respiratory, sleepcycle
        # source-specific extra columns
        create_epidata_field_info("age_group", "text"), # pophive
        create_epidata_field_info("nwss_source", "text"), # nwss
        create_epidata_field_info("sample_index", "text"), # nwss
        create_epidata_field_info("pcr_target", "text") # nwss
      ),
      api_version = "cast",
      response_format = "csv"
    ) %>%
      fetch(fetch_args = fetch_args)
  })
  if (fetch_args$dry_run) {
    return(if (length(fetched) == 1) fetched[[1]] else fetched)
  }
  res <- vctrs::vec_rbind(!!!fetched)
  attr(res, "cast_source") <- source # lets epidata_aux() recover the source
  attr(res, "cast_kind") <- "snapshot" # single-version view -> uniform aux merge
  .check_cast_empty(res, source, indicators, geo_type, fetch_args)
  if (legacy_signals) indicator_to_signal(res) else res
}
#' @rdname cast_api_queries
#' @export
epidata_archive <- function(
  source,
  indicators,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  report_time = "*",
  issues = lifecycle::deprecated(),
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- FALSE
  if (lifecycle::is_present(signals)) {
    lifecycle::deprecate_warn("1.5.0", "epidata_archive(signals)", "epidata_archive(indicators)")
    indicators <- signals
    legacy_signals <- TRUE
  }
  if (missing(source) || missing(indicators) || missing(geo_type)) {
    cli::cli_abort(
      "`source`, `indicators`, and `geo_type` are all required",
      class = "epidatr__epidata__missing_required_args"
    )
  }
  extra_keys <- .serialize_key_filters(rlang::list2(...))
  assert_character_param("source", source, len = 1)
  assert_character_param("indicators", indicators)
  assert_character_param("geo_type", geo_type)
  assert_character_param("fill_method", fill_method, len = 1, required = FALSE)
  if (lifecycle::is_present(time_values)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_archive(time_values)",
      details = paste(
        "The `time_values` argument is deprecated and will be removed in a future version.",
        "Use `reference_time` instead."
      )
    )
    reference_time <- time_values
  }
  if (lifecycle::is_present(issues)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_archive(issues)",
      details = paste(
        "The `issues` argument is deprecated and will be removed in a future version.",
        "Use `report_time` instead."
      )
    )
    report_time <- issues
  }
  # Accept comma-joined indicator/geo_type strings.
  indicators <- split_comma_param("indicators", indicators)
  geo_type <- split_comma_param("geo_type", geo_type)
  # One request per geo_type: the cast-API accepts a single geo_type per query,
  # but indicators are sent comma-joined in one request each.
  fetched <- lapply(geo_type, function(g) {
    create_epidata_call(
      endpoint = "archive/",
      params = rlang::list2(
        source = source,
        !!api_indicator_param := indicators,
        geo_type = g,
        geo_value = format_geo_values(geo_values),
        reference_times = format_time_filter(reference_time, "reference_time"),
        fill_method = fill_method,
        report_time_query = format_time_filter(report_time, "report_time", bare_dates = FALSE),
        extra_keys = extra_keys,
        limit = fetch_args$limit
      ),
      meta = list(
        create_epidata_field_info("indicator", "text"),
        create_epidata_field_info("report_time", "datetimetz"),
        create_epidata_field_info("geo_type", "text"),
        create_epidata_field_info("geo_value", "text"),
        create_epidata_field_info("fill_method", "text"),
        create_epidata_field_info("reference_time", "date"),
        create_epidata_field_info("value", "float"),
        create_epidata_field_info("ci_lower", "float"), # nickel_beta, va_respiratory, sleepcycle
        create_epidata_field_info("ci_upper", "float"), # nickel_beta, va_respiratory, sleepcycle
        # source-specific extra columns
        create_epidata_field_info("age_group", "text"), # pophive
        create_epidata_field_info("nwss_source", "text"), # nwss
        create_epidata_field_info("sample_index", "text"), # nwss
        create_epidata_field_info("pcr_target", "text") # nwss
      ),
      api_version = "cast",
      response_format = "csv"
    ) %>%
      fetch(fetch_args = fetch_args)
  })
  if (fetch_args$dry_run) {
    return(if (length(fetched) == 1) fetched[[1]] else fetched)
  }
  res <- vctrs::vec_rbind(!!!fetched)
  attr(res, "cast_source") <- source # lets epidata_aux() recover the source
  attr(res, "cast_kind") <- "archive" # per-row revision history -> as-of aux merge
  .check_cast_empty(res, source, indicators, geo_type, fetch_args)
  if (legacy_signals) indicator_to_signal(res) else res
}
#' Fetch the declared aux key columns for a source from the cast-API
#' `metadata/aux_schema/` endpoint.
#' @keywords internal
.aux_key_columns <- function(source, fetch_args) {
  schema <- create_epidata_call(
    endpoint = "metadata/aux_schema/",
    params = list(source = source),
    api_version = "cast",
    response_format = "json"
  ) %>%
    request_epidata(fetch_args = fetch_args)
  normalize_cast_source_meta(schema[[source]])$key_columns
}
#' Fetch V5 auxiliary data
#'
#' @description
#' Fetch auxiliary data associated with a cast indicator.
#'
#' You can pass a source string to fetch the auxiliary data directly. Alternatively,
#' you can pass the output of [epidata_snapshot()] or [epidata_archive()]. In this
#' case, `epidata_aux` automatically retrieves the source from the object, fetches
#' the matching auxiliary data, and performs a version-aware left join onto the base data.
#'
#' For the auxiliary key columns and their allowed values, see the source's API
#' docs, e.g. NWSS:
#' <https://cmu-delphi.github.io/delphi-epidata/api/v5-signals/nwss.html>.
#'
#' @param source A source string to retrieve auxiliary data directly, or a tibble returned by
#'   [epidata_snapshot()] or [epidata_archive()] to merge the data onto (its
#'   source is recovered automatically).
#' @param reference_time [`timeset`]. Reference time to return (filters on the
#'   `reference_time` column). Supports individual dates or [`epirange()`].
#'   `NULL` (default) or `"*"` returns all reference times. Only used when
#'   `source` is a string.
#' @param snapshot_date Date, `POSIXt`, UTC timestamp string (e.g.
#'   `"2025-10-16T13:45:00Z"`), `"latest"`, or `NULL`. Return auxiliary data
#'   as it appeared at the end of this UTC day (one row per key, the most
#'   recent version active then). The time of day is ignored.
#'   `"latest"` uses today's date. Use `NULL` (default)
#'   to return the full version history filtered by `report_time`. Mutually
#'   exclusive with `report_time`. Only used when `source` is a string.
#' @param report_time String or [`epirange()`] specifying the version of the
#'   auxiliary data to retrieve. Accepts comparison operators (e.g.,
#'   `"<2025-10-16"`, `">=2025-10-16"`, or `"<=2025-10-16T13:45:00Z"` for a
#'   UTC timestamp bound) or an [`epirange()`] for an inclusive date range.
#'   The server reads a timestamp bound as its UTC date, so
#'   `"<=2025-10-16T13:45:00Z"` means `"<=2025-10-16"`.
#'   Bare dates and the `"="` operator are not accepted: use
#'   `snapshot_date` for point-in-time data. Mutually exclusive with
#'   `snapshot_date`. Only used when `source` is a string.
#' @param issues `r lifecycle::badge("deprecated")` Use `report_time` instead.
#' @param time_values `r lifecycle::badge("deprecated")` Use `reference_time` instead.
#' @param ... Named filters on the auxiliary key columns, such as
#'   `pcr_target = "sars-cov-2"` or `geo_value = c("ca", "ny")`. Each key accepts
#'   one or more values (matched as OR); they are serialized as repeated
#'   `key:value` terms server-side to keep the aux pull small. Passing more than
#'   10 values for a key warns, since the request URL may get too long. When
#'   `source` is a tibble and no filters are given, they are inferred from the
#'   base: each key it narrows to at most 10 distinct values is filtered to those.
#' @param columns A character vector of columns to return. By default, all columns are returned.
#' @inheritParams .epidatr_shared_params
#' @return A [`tibble::tibble`].
#' @seealso [epidata_snapshot()], [epidata_archive()], [epidata_meta()]
#' @keywords endpoint
#' @export
epidata_aux <- function(source, ...) {
  UseMethod("epidata_aux")
}
#' @rdname epidata_aux
#' @export
epidata_aux.default <- function(
  source,
  ...,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  snapshot_date = NULL,
  report_time = "*",
  issues = lifecycle::deprecated(),
  columns = NULL,
  fetch_args = fetch_args_list()
) {
  key_filters <- rlang::list2(...)
  assert_character_param("source", source, len = 1)
  if (lifecycle::is_present(time_values)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_aux(time_values)",
      details = paste(
        "The `time_values` argument is deprecated and will be removed in a future version.",
        "Use `reference_time` instead."
      )
    )
    reference_time <- time_values
  }
  if (lifecycle::is_present(issues)) {
    lifecycle::deprecate_warn(
      "1.3.0",
      "epidata_aux(issues)",
      details = paste(
        "The `issues` argument is deprecated and will be removed in a future version.",
        "Use `report_time` instead."
      )
    )
    report_time <- issues
  }

  if (!is.null(snapshot_date) && !identical(report_time, "*")) {
    cli::cli_abort(
      "`snapshot_date` and `report_time` are mutually exclusive.",
      class = "epidatr__epidata_aux__exclusive_version_args"
    )
  }

  parsed_reference_times <- validate_timeset_input("reference_time", reference_time, required = FALSE)
  assert_valid_epiweeks("reference_time", parsed_reference_times)

  if (identical(snapshot_date, "latest")) {
    # the API's dates are UTC; a local date can be a day behind
    snapshot_date <- utc_today()
  }

  assert_report_time_param("snapshot_date", snapshot_date, len = 1, required = FALSE)

  filtered_keys <- .serialize_key_filters(key_filters)
  if (!is.null(columns)) {
    columns <- paste(columns, collapse = ",")
  }
  # Value columns come through as character,
  # so silence the "unspecified fields" warning.
  fetch_args$disable_missing_meta_warning <- TRUE
  res <- create_epidata_call(
    endpoint = "aux_data/",
    params = list(
      source = source,
      snapshot_date = format_report_time_bound(snapshot_date),
      report_time_query = format_time_filter(report_time, "report_time", bare_dates = FALSE),
      filtered_keys = filtered_keys,
      columns = columns,
      limit = fetch_args$limit
    ),
    # Only the aux key columns are typed (nwss's schema).
    # Extend for new aux sources whose keys differ.
    meta = list(
      create_epidata_field_info("report_time", "datetimetz"),
      create_epidata_field_info("geo_value", "text"),
      create_epidata_field_info("reference_time", "date"),
      create_epidata_field_info("nwss_source", "text"),
      create_epidata_field_info("sample_index", "text"),
      create_epidata_field_info("pcr_target", "text")
    ),
    api_version = "cast",
    response_format = "csv"
  ) %>%
    fetch(fetch_args = fetch_args)

  if (!inherits(res, "data.frame")) {
    return(res)
  }
  filter_by_timeset(res, "reference_time", parsed_reference_times)
}
#' @rdname epidata_aux
#' @export
epidata_aux.data.frame <- function(
  source, # a snapshot/archive tibble here
  ...,
  columns = NULL,
  fetch_args = fetch_args_list()
) {
  key_filters <- rlang::list2(...)
  if (length(key_filters) && !rlang::is_named(key_filters)) {
    cli::cli_abort(
      "Every filter must be named, e.g. {.code pcr_target = \"sars-cov-2\"}.",
      class = "epidatr__epidata__unnamed_filter"
    )
  }
  base <- source
  # Output from `signals =` calls carries `signal`; merge as `indicator`, then restore.
  legacy_signals <- "signal" %in% names(base) && !"indicator" %in% names(base)
  if (legacy_signals) {
    base <- rename_if_present(base, "signal", "indicator")
  }
  src <- attr(base, "cast_source")
  if (is.null(src)) {
    cli::cli_abort(
      c(
        "`source` is a data frame but not a tagged cast-API output",
        ">" = "Pass the result of `epidata_snapshot()` or `epidata_archive()`."
      ),
      class = "epidatr__epidata__untagged_base"
    )
  }
  if (nrow(base) == 0L) {
    return(if (legacy_signals) indicator_to_signal(base) else base)
  }
  # Aux key columns from the schema endpoint
  keys_schema <- if (!fetch_args$dry_run) {
    .aux_key_columns(src, fetch_args)
  } else {
    NULL
  }
  # Aux key columns the base actually carries. Empty on dry_run.
  ver <- "report_time"
  keys <- setdiff(intersect(keys_schema, names(base)), ver)
  # Validate before fetching, so a doomed merge never triggers a download.
  # (skipped on dry_run)
  if (!is.null(keys_schema)) {
    if (length(keys) == 0) {
      cli::cli_abort(
        "No shared key columns between base data and aux data. It cannot be merged.",
        class = "epidatr__epidata__no_merge_keys"
      )
    }
    dropped <- if (!is.null(columns)) setdiff(keys, columns) else character()
    if (length(dropped)) {
      cli::cli_abort(
        "`columns` excludes key column{?s} {.field {dropped}} needed to merge.",
        class = "epidatr__epidata__missing_aux_keys"
      )
    }
  }
  # Explicit `...` filters win. Otherwise infer them from the base.
  filters <- if (length(key_filters)) {
    unknown <- setdiff(names(key_filters), keys)
    if (!is.null(keys_schema) && length(unknown)) {
      cli::cli_warn(
        "Filter{?s} {.field {unknown}} {?is/are} not {?an /}aux key column{?s} in the base."
      )
    }
    key_filters
  } else if (!is.null(keys_schema)) {
    # Pin each key the base narrows to a small set (<= cap)
    uniq <- lapply(keys, function(k) unique(base[[k]]))
    names(uniq) <- keys
    uniq[lengths(uniq) <= 10L]
  } else {
    list()
  }
  # Never need aux versions newer than the newest base report_time
  has_versions <- ver %in% names(base) && !all(is.na(base[[ver]]))
  is_snapshot <- identical(attr(base, "cast_kind"), "snapshot")
  cutoff <- if (has_versions) max(base[[ver]], na.rm = TRUE) else NA

  # When we use snapshot, we reuse the upper bound as a snapshot_date.
  version_arg <- if (is_snapshot && has_versions) {
    list(snapshot_date = cutoff)
  } else {
    list(report_time = if (has_versions) paste0("<=", format_report_time_bound(cutoff)) else "*")
  }
  aux <- rlang::inject(epidata_aux(
    src,
    columns = columns,
    fetch_args = fetch_args,
    !!!version_arg,
    !!!filters
  ))
  if (!inherits(aux, "data.frame")) {
    return(aux) # dry run: surface the aux call
  }
  # Match each base dataset row to the aux version current at its report_time
  # with keys equal and aux report_time at or before the base's, keeping the newest
  match_time <- if (identical(attr(base, "cast_kind"), "snapshot")) {
    max(base[[ver]])
  } else {
    base[[ver]]
  }
  m <- vctrs::vec_locate_matches(
    needles = vctrs::vec_cbind(base[keys], .t = match_time),
    haystack = vctrs::vec_cbind(aux[keys], .t = aux[[ver]]),
    condition = c(rep("==", length(keys)), ">="),
    filter = c(rep("none", length(keys)), "max"),
    multiple = "any"
  )
  idx <- m$haystack[order(m$needles)]
  n_unmatched <- sum(is.na(idx))
  if (n_unmatched > 0L) {
    cli::cli_warn(
      c(
        "{n_unmatched} of {length(idx)} row{?s} had no matching aux row, so the aux columns are `NA` there.",
        "i" = "Each row needs an aux row with equal keys and a `report_time` at or before its own.",
        "i" = if (!is.null(fetch_args$limit)) {
          "`limit` also caps the aux request, which can drop aux rows. Try without it."
        }
      ),
      class = "epidatr__epidata__aux_unmatched"
    )
  }
  value_cols <- setdiff(names(aux), c(names(base), ver))
  base[value_cols] <- vctrs::vec_slice(aux[value_cols], idx)
  if (legacy_signals) indicator_to_signal(base) else base
}
#' @rdname cast_api_queries
#' @export
epidata <- function(
  source,
  indicators,
  geo_type,
  geo_values = NULL,
  reference_time = NULL,
  time_values = lifecycle::deprecated(),
  ...,
  fill_method = NULL,
  snapshot_date = NULL,
  as_of = lifecycle::deprecated(),
  report_time = NULL,
  issues = lifecycle::deprecated(),
  signals = lifecycle::deprecated(),
  fetch_args = fetch_args_list()
) {
  legacy_signals <- lifecycle::is_present(signals)
  if (legacy_signals) {
    lifecycle::deprecate_warn("1.5.0", "epidata(signals)", "epidata(indicators)")
    indicators <- signals
  }
  if (
    (!is.null(report_time) || lifecycle::is_present(issues)) &&
      (!is.null(snapshot_date) || lifecycle::is_present(as_of))
  ) {
    cli::cli_abort(
      "`report_time` and `snapshot_date` are mutually exclusive",
      class = "epidatr__epidata__version_and_as_of_exclusive"
    )
  }
  if (
    !is.null(report_time) ||
      lifecycle::is_present(issues) ||
      identical(snapshot_date, "*") ||
      identical(as_of, "*")
  ) {
    res <- epidata_archive(
      source = source,
      indicators = indicators,
      geo_type = geo_type,
      geo_values = geo_values,
      reference_time = reference_time,
      time_values = time_values,
      ...,
      fill_method = fill_method,
      report_time = if (!is.null(report_time)) report_time else "*",
      issues = issues,
      fetch_args = fetch_args
    )
  } else {
    res <- epidata_snapshot(
      source = source,
      indicators = indicators,
      geo_type = geo_type,
      geo_values = geo_values,
      reference_time = reference_time,
      time_values = time_values,
      ...,
      fill_method = fill_method,
      snapshot_date = snapshot_date,
      as_of = as_of,
      fetch_args = fetch_args
    )
  }
  if (legacy_signals) indicator_to_signal(res) else res
}
#' Delphi's ILINet outpatient doctor visits forecasts
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/delphi.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_delphi(system = "ec", epiweek = 201501)
#'
#' @inheritParams .epidatr_shared_params
#' @param system character. System name to fetch.
#'   See the [available forecasting systems](https://cmu-delphi.github.io/delphi-epidata/api/delphi.html#forecasting-systems) # nolint
#'   for details.
#' @param epiweek [`timeset`]. Epiweek to fetch. Does not support multiple dates.
#'  Make separate calls to fetch data for multiple epiweeks.
#' @return [`list`]
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_delphi <- function(
  system,
  epiweek,
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pub_delphi")
  assert_character_param("system", system)
  epiweek <- validate_timeset_input("epiweek", epiweek, len = 1, granularity = "week")
  create_epidata_call(
    "delphi/",
    list(system = system, epiweek = epiweek),
    list(
      create_epidata_field_info("system", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("json", "text")
    )
  ) %>%
    request_epidata(fetch_args = fetch_args, simplify = FALSE)
}
#' Delphi's PAHO dengue nowcasts (North and South America)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/dengue_nowcast.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_dengue_nowcast(
#'   locations = "pr",
#'   epiweeks = epirange(201401, 202301)
#' )
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See the [codes for countries and territories in the Americas](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#countries-and-territories-in-the-americas). # nolint
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_dengue_nowcast <- function(
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pub_dengue_nowcast")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "dengue_nowcast/",
    list(locations = locations, epiweeks = epiweeks),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float"),
      create_epidata_field_info("std", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' PAHO dengue digital surveillance sensors (North and South America)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/dengue_sensors.html>
#'
#' @examples
#' \dontrun{
#' pvt_dengue_sensors(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   names = "ght",
#'   locations = "ag",
#'   epiweeks = epirange(201501, 202001)
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See the [codes for countries and territories in the Americas](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#countries-and-territories-in-the-americas). # nolint
#' @param names character. List of sensor names to fetch.
#'   See the [available sensors](https://cmu-delphi.github.io/delphi-epidata/api/dengue_sensors.html#available-sensors).
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_dengue_sensors <- function(
  auth,
  names,
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pvt_dengue_sensors")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("names", names)
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "dengue_sensors/",
    list(
      auth = auth,
      names = names,
      locations = locations,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("name", "text"),
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' ECDC ILI incidence (Europe)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/ecdc_ili.html>.
#'
#' Obtain information on influenza-like-illness from the European Centre for
#' Disease Prevention and Control.
#'
#'
#' @details The list of location argument can be found in
#' <https://github.com/cmu-delphi/delphi-epidata/blob/main/labels/ecdc_regions.txt>.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_ecdc_ili(regions = "austria", epiweeks = epirange(201901, 202001))
#'
#' @inheritParams .epidatr_shared_params
#' @param regions character. List of regions to fetch.
#'   See the [codes for European countries](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#european-countries). # nolint
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_ecdc_ili <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_ecdc_ili")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "ecdc_ili/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("incidence_rate", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' CDC FluSurv flu hospitalizations
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/flusurv.html>.
#'
#' Obtain information on influenza hospitalization rates from the Center of Disease
#' Control.
#'
#' See also <https://gis.cdc.gov/GRASP/Fluview/FluHospRates.html>.
#'
#' @details The list of location argument can be found in
#' <https://github.com/cmu-delphi/delphi-epidata/blob/main/labels/flusurv_locations.txt>.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_flusurv(locations = "ca", epiweeks = epirange(201701, 201801))
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See [geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#flusurv-locations)
#'   for details.
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_flusurv <- function(
  locations,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  warn_v4_sunset("pub_flusurv")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "flusurv/",
    list(
      locations = locations,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("rate_age_0", "float"),
      create_epidata_field_info("rate_age_1", "float"),
      create_epidata_field_info("rate_age_2", "float"),
      create_epidata_field_info("rate_age_3", "float"),
      create_epidata_field_info("rate_age_4", "float"),
      create_epidata_field_info("rate_overall", "float"),
      create_epidata_field_info("rate_age_5", "float"),
      create_epidata_field_info("rate_age_6", "float"),
      create_epidata_field_info("rate_age_7", "float"),
      create_epidata_field_info("rate_age_18t29", "float"),
      create_epidata_field_info("rate_age_30t39", "float"),
      create_epidata_field_info("rate_age_40t49", "float"),
      create_epidata_field_info("rate_age_5t11", "float"),
      create_epidata_field_info("rate_age_12t17", "float"),
      create_epidata_field_info("rate_age_lt18", "float"),
      create_epidata_field_info("rate_age_gte18", "float"),
      create_epidata_field_info("rate_age_0tlt1", "float"),
      create_epidata_field_info("rate_age_1t4", "float"),
      create_epidata_field_info("rate_age_gte75", "float"),
      create_epidata_field_info("rate_race_white", "float"),
      create_epidata_field_info("rate_race_black", "float"),
      create_epidata_field_info("rate_race_hisp", "float"),
      create_epidata_field_info("rate_race_asian", "float"),
      create_epidata_field_info("rate_race_natamer", "float"),
      create_epidata_field_info("rate_sex_male", "float"),
      create_epidata_field_info("rate_sex_female", "float"),
      create_epidata_field_info("rate_flu_a", "float"),
      create_epidata_field_info("rate_flu_b", "float"),
      create_epidata_field_info("season", "text")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' CDC FluView flu tests from clinical labs
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/fluview_clinical.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_fluview_clinical(regions = "nat", epiweeks = epirange(201601, 201701))
#'
#' @inheritParams .epidatr_shared_params
#' @param regions character. Vector of location IDs to fetch.  Can be
#'   "nat" for national, "hhs1"--"hhs10" for HHS Regions, "cen1"--"cen9" for
#'   census divisions, lowercase two-letter state or territory abbreviations
#'   for most states and territories,"jfk" for New York City, or "ny_minus_jfk"
#'   for upstate New York. Full list of locations is available
#'   [here](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-regions-and-states)
#'   and [here](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#fluview-cities).
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_fluview_clinical <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  warn_v4_sunset("pub_fluview_clinical")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "fluview_clinical/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("total_specimens", "int"),
      create_epidata_field_info("total_a", "int"),
      create_epidata_field_info("total_b", "int"),
      create_epidata_field_info("percent_positive", "float"),
      create_epidata_field_info("percent_a", "float"),
      create_epidata_field_info("percent_b", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Metadata for the FluView endpoint
#'
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/fluview_meta.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_fluview_meta()
#'
#' @inheritParams .epidatr_shared_params
#'
#' @inherit .epidatr_shared_params return
#' @seealso [`pub_fluview()`], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
pub_fluview_meta <- function(fetch_args = fetch_args_list()) {
  warn_v4_sunset("pub_fluview_meta")
  create_epidata_call(
    "fluview_meta/",
    list(),
    list(
      create_epidata_field_info("latest_update", "date"),
      create_epidata_field_info("latest_issue", "epiweek"),
      create_epidata_field_info("table_rows", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' CDC FluView ILINet outpatient doctor visits
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/fluview.html>. For
#'
#' Obtains information on outpatient inluenza-like-illness (ILI) from U.S.
#'   Outpatient Influenza-like Illness Surveillance Network (ILINet).
#'
#' more information on ILINet, see
#' <https://gis.cdc.gov/grasp/fluview/fluportaldashboard.html>.
#'
#' @details The full list of location inputs can be accessed at
#'   <https://github.com/cmu-delphi/delphi-epidata/blob/main/src/acquisition/fluview/fluview_locations.py>.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_fluview(regions = "nat", epiweeks = epirange(201201, 202005))
#'
#' @inheritParams pub_fluview_clinical
#' @inheritParams .epidatr_shared_params
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_fluview <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  auth = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  warn_v4_sunset("pub_fluview")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_character_param("auth", auth, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "fluview/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag,
      auth = auth
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("num_ili", "int"),
      create_epidata_field_info("num_patients", "int"),
      create_epidata_field_info("num_providers", "int"),
      create_epidata_field_info("num_age_0", "int"),
      create_epidata_field_info("num_age_1", "int"),
      create_epidata_field_info("num_age_2", "int"),
      create_epidata_field_info("num_age_3", "int"),
      create_epidata_field_info("num_age_4", "int"),
      create_epidata_field_info("num_age_5", "int"),
      create_epidata_field_info("wili", "float"),
      create_epidata_field_info("ili", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Google Flu Trends flu search volume
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/gft.html>
#'
#' Obtains estimates of inluenza activity based on volume of certain search
#' queries from Google.
#'
#'
#' @details Google has discontinued Flu Trends and this is now a static
#'   endpoint. Possibile input for locations can be found in
#'   <https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#hhs-regions>,
#'   <https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-states>,
#'   and
#'   <https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#selected-us-cities>.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_gft(locations = "hhs1", epiweeks = epirange(201201, 202001))
#'
#' @inheritParams .epidatr_shared_params
#'
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_gft <- function(
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pub_gft")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "gft/",
    list(locations = locations, epiweeks = epiweeks),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("num", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Google Health Trends health topics search volume
#'
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/ght.html>
#'
#' Estimate of influenza activity based on volume of certain search queries. …
#'
#' @examples
#' \dontrun{
#' pvt_ght(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   locations = "ma",
#'   epiweeks = epirange(199301, 202304),
#'   query = "how to get over the flu"
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See [geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-states-and-territories) # nolint
#'   for details.
#' @param query string. The query to be fetched.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_ght <- function(
  auth,
  locations,
  epiweeks = "*",
  query,
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pvt_ght")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  assert_character_param("query", query, len = 1)
  create_epidata_call(
    "ght/",
    list(
      auth = auth,
      locations = locations,
      epiweeks = epiweeks,
      query = query
    ),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' KCDC ILI incidence (Korea)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/kcdc_ili.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_kcdc_ili(regions = "ROK", epiweeks = 200436)
#'
#' @inheritParams .epidatr_shared_params
#' @param regions character. List of regions to fetch.
#'   See [South Korea's geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#republic-of-korea) # nolint
#'   for details.
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_kcdc_ili <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_kcdc_ili")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "kcdc_ili/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("ili", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Metadata for the NoroSTAT endpoint
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/meta_norostat.html>
#'
#' @examples
#' \dontrun{
#' pvt_meta_norostat(auth = Sys.getenv("DELPHI_EPIDATA_KEY"))
#' }
#' @inheritParams .epidatr_shared_params
#' @return [`list`]
#' @seealso [`pvt_norostat()`], `vignette("signal-discovery")`
#' @keywords endpoint
#' @export
pvt_meta_norostat <- function(auth, fetch_args = fetch_args_list()) {
  note_frozen_endpoint("pvt_meta_norostat")
  assert_character_param("auth", auth, len = 1)
  create_epidata_call(
    "meta_norostat/",
    list(auth = auth)
  ) %>%
    request_epidata(fetch_args = fetch_args, simplify = FALSE)
}
#' Metadata for the Delphi Epidata API
#'
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/meta.html>
#'
#' @inheritParams .epidatr_shared_params
#'
#' @return [`list`]
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_meta <- function(fetch_args = fetch_args_list()) {
  warn_v4_sunset("pub_meta")
  create_epidata_call("meta/", list()) %>%
    request_epidata(fetch_args = fetch_args, simplify = FALSE)
}
#' NIDSS dengue cases (Taiwan)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/nidss_dengue.html>
#'
#' Obtains counts of confirmed dengue cases in Taiwan from Taiwan National
#' Infectious Disease Statistical System.
#'
#'
#' @details Possible location inputs can be found in
#' <https://github.com/cmu-delphi/delphi-epidata/blob/main/labels/nidss_regions.txt>
#' and
#' <https://github.com/cmu-delphi/delphi-epidata/blob/main/labels/nidss_locations.txt>.
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_nidss_dengue(locations = "taipei", epiweeks = epirange(201201, 201301))
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See [Taiwan's geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#nidss)
#'   for details.
#'
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_nidss_dengue <- function(
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pub_nidss_dengue")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "nidss_dengue/",
    list(locations = locations, epiweeks = epiweeks),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("count", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' NIDSS flu doctor visits (Taiwan)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/nidss_flu.html>
#'
#' Obtains information on outpatient inluenza-like-illness from Taiwan National
#' Infectious Disease Statistical System.
#'
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_nidss_flu(regions = "taipei", epiweeks = epirange(201501, 201601))
#'
#' @inheritParams .epidatr_shared_params
#' @param regions character. List of regions to fetch.
#'   See [Taiwan's geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#nidss)
#'   for details.
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_nidss_flu <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_nidss_flu")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "nidss_flu/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("visits", "int"),
      create_epidata_field_info("ili", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' CDC NoroSTAT norovirus outbreaks
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' This is point data only, and does not include minima or maxima.
#'
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/norostat.html>
#'
#' This is the documentation of the API for accessing the NoroSTAT endpoint of
#'   the Delphi’s epidemiological data.
#'
#' @examples
#' \dontrun{
#' pvt_norostat(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   locations = "Minnesota, Ohio, Oregon, Tennessee, and Wisconsin",
#'   epiweeks = 201233
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. Locations to fetch. Only a specific list of
#' full state names are permitted. See the `locations` column in the
#' output of `pvt_meta_norostat()` for the allowed values.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_norostat <- function(
  auth,
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pvt_norostat")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("locations", locations, len = 1)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "norostat/",
    list(
      auth = auth,
      location = locations,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "int")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Delphi's ILI Nearby nowcasts
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/nowcast.html>.
#'
#' Obtains information on outpatient inluenza-like-illness (ILI) from Delphi's
#'
#' @details The full list of location inputs can be accessed at
#' <https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-regions-and-states>
#' and <https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#fluview-cities>.
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_nowcast(locations = "ca", epiweeks = epirange(201201, 201301))
#'
#' @inheritParams .epidatr_shared_params
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_nowcast <- function(
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pub_nowcast")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "nowcast/",
    list(locations = locations, epiweeks = epiweeks),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float"),
      create_epidata_field_info("std", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' PAHO dengue data (North and South America)
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/paho_dengue.html>
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_paho_dengue(regions = "ca", epiweeks = epirange(201401, 201501))
#'
#' @inheritParams .epidatr_shared_params
#' @param regions character. List of regions to fetch.
#'   See [Americas' geographic codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#countries-and-territories-in-the-americas) # nolint
#'   for details.
#' @inherit .epidatr_shared_params return
#'
#' @inheritSection .epidatr_shared_params Data Versioning
#'
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_paho_dengue <- function(
  regions,
  epiweeks = "*",
  ...,
  issues = NULL,
  lag = NULL,
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_paho_dengue")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("regions", regions)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  issues <- validate_timeset_input("issues", issues, required = FALSE, granularity = "week")
  assert_integerish_param("lag", lag, len = 1, required = FALSE)
  assert_exclusive(issues = issues, lag = lag)
  create_epidata_call(
    "paho_dengue/",
    list(
      regions = regions,
      epiweeks = epiweeks,
      issues = issues,
      lag = lag
    ),
    list(
      create_epidata_field_info("release_date", "date"),
      create_epidata_field_info("region", "text"),
      create_epidata_field_info("serotype", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("issue", "epiweek"),
      create_epidata_field_info("lag", "int"),
      create_epidata_field_info("total_pop", "int"),
      create_epidata_field_info("num_dengue", "int"),
      create_epidata_field_info("num_severe", "int"),
      create_epidata_field_info("num_deaths", "int"),
      create_epidata_field_info("incidence_rate", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Quidel COVID-19 and influenza testing data
#' @templateVar type migrating
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/quidel.html>
#'
#' Data provided by Quidel Corp., which contains flu lab test results.
#'
#' @examples
#' \dontrun{
#' pvt_quidel(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   epiweeks = epirange(201201, 202001),
#'   locations = "hhs1"
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See [HHS regions' codes](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#hhs-regions)
#'   for details.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_quidel <- function(
  auth,
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  warn_v4_sunset("pvt_quidel")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "quidel/",
    list(
      auth = auth,
      locations = locations,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Influenza and dengue digital surveillance sensors
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/sensors.html>
#'
#' This is the documentation of the API for accessing the Digital Surveillance
#'   Sensors endpoint of the Delphi’s epidemiological. Note: this
#'   repository was built to support modeling and forecasting efforts
#'   surrounding seasonal influenza (and dengue). In the current COVID-19
#'   pandemic, syndromic surveillance data, like ILI data (influenza-like
#'   illness) through FluView, will likely prove very useful. However, we urge
#'   caution to users examining the digital surveillance sensors, like ILI
#'   Nearby, Google Flu Trends, etc., during the COVID-19 pandemic, because
#'   these were designed to track ILI as driven by seasonal influenza, and were
#'   NOT designed to track ILI during the COVID-19 pandemic.
#'
#' @examples
#' \dontrun{
#' pvt_sensors(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   names = "sar3",
#'   locations = "nat",
#'   epiweeks = epirange(201501, 202001)
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param names character. List of sensor names to fetch.
#'   See the [data sources available](https://cmu-delphi.github.io/delphi-epidata/api/sensors.html#data-sources)
#'   for details.
#' @param locations character. List of locations to fetch.
#'   See the codes of the [US regions and states](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-regions-and-states) # nolint
#'   for details.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_sensors <- function(
  auth,
  names,
  locations,
  epiweeks = "*",
  fetch_args = fetch_args_list()
) {
  note_frozen_endpoint("pvt_sensors")
  epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  assert_character_param("auth", auth, len = 1)
  assert_character_param("names", names)
  assert_character_param("locations", locations)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, granularity = "week")
  create_epidata_call(
    "sensors/",
    list(
      auth = auth,
      names = names,
      locations = locations,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("name", "text"),
      create_epidata_field_info("location", "text"),
      create_epidata_field_info("epiweek", "epiweek"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' HealthTweets total and influenza-related tweets
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/twitter.html>
#'
#' This is the API documentation for accessing the Twitter Stream endpoint of
#' Delphi’s epidemiological data. Sourced from
#' [Healthtweets](http://www.healthtweets.org/)
#'
#' @examples
#' \dontrun{
#' pvt_twitter(
#'   auth = Sys.getenv("DELPHI_EPIDATA_KEY"),
#'   locations = "CA",
#'   time_type = "week",
#'   time_values = epirange(201501, 202001)
#' )
#' }
#'
#' @inheritParams .epidatr_shared_params
#' @param locations character. List of locations to fetch.
#'   See the codes of the [US regions and states](https://cmu-delphi.github.io/delphi-epidata/api/geographic_codes.html#us-regions-and-states) # nolint
#'   for details.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pvt_twitter <- function(
  auth,
  locations,
  ...,
  time_type = c("day", "week"),
  time_values = "*",
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pvt_twitter")
  time_type <- match.arg(time_type)
  assert_time_type_matches("time_values", time_values, time_type)
  if (time_type == "day") {
    dates <- time_values
    epiweeks <- NULL
    dates <- get_wildcard_equivalent_dates(dates, "day")
  } else {
    dates <- NULL
    epiweeks <- time_values
    epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  }
  assert_character_param("auth", auth, len = 1)
  assert_character_param("locations", locations)
  assert_character_param("time_type", time_type, len = 1)
  time_values <- validate_timeset_input("time_values", time_values)
  dates <- validate_timeset_input("dates", dates, required = FALSE)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, required = FALSE, granularity = "week")
  time_field <- if (!is.null(dates)) {
    create_epidata_field_info("date", "date")
  } else {
    create_epidata_field_info("epiweek", "epiweek")
  }
  create_epidata_call(
    "twitter/",
    list(
      auth = auth,
      locations = locations,
      dates = dates,
      epiweeks = epiweeks
    ),
    list(
      create_epidata_field_info("location", "text"),
      time_field,
      create_epidata_field_info("num", "int"),
      create_epidata_field_info("total", "int"),
      create_epidata_field_info("percent", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
#' Wikipedia webpage counts by article
#'
#' @templateVar type historic
#' @template deprecated-endpoint
#' @description
#' API docs: <https://cmu-delphi.github.io/delphi-epidata/api/wiki.html>
#
#' Number of page visits for selected English, Influenza-related wikipedia articles.
#'
#' * Source: Wikimedia
#' * Temporal Resolution: Hourly, daily, and weekly from 2007-12-09 (2007w50)
#' * Spatial Resolution: N/A
#' * Other resolution: By article (54)
#' * Open access
#'
#' @examplesIf curl::has_internet() && Sys.getenv("DELPHI_EPIDATA_KEY") != ""
#'
#' pub_wiki(
#'   articles = "avian_influenza",
#'   time_type = "week",
#'   time_values = epirange(201501, 201601)
#' )
#'
#' @inheritParams .epidatr_shared_params
#' @param articles character. Articles to fetch.
#'   See [available articles](https://cmu-delphi.github.io/delphi-epidata/api/wiki.html#available-articles)
#'   for details.
#' @param language string. Language to fetch.
#' @param hours integer. Optionally, the hours to fetch.
#' @inherit .epidatr_shared_params return
#' @inheritSection .epidatr_shared_params See also
#' @keywords endpoint
#' @export
pub_wiki <- function(
  articles,
  ...,
  time_type = c("day", "week"),
  time_values = "*",
  hours = NULL,
  language = "en",
  fetch_args = fetch_args_list()
) {
  rlang::check_dots_empty()
  note_frozen_endpoint("pub_wiki")
  time_type <- match.arg(time_type)
  assert_time_type_matches("time_values", time_values, time_type)
  if (time_type == "day") {
    dates <- time_values
    epiweeks <- NULL
    dates <- get_wildcard_equivalent_dates(dates, "day")
  } else {
    dates <- NULL
    epiweeks <- time_values
    epiweeks <- get_wildcard_equivalent_dates(epiweeks, "week")
  }
  assert_character_param("articles", articles)
  assert_character_param("time_type", time_type, len = 1)
  time_values <- validate_timeset_input("time_values", time_values)
  dates <- validate_timeset_input("dates", dates, required = FALSE)
  epiweeks <- validate_timeset_input("epiweeks", epiweeks, required = FALSE, granularity = "week")
  assert_integerish_param("hours", hours, required = FALSE)
  assert_character_param("language", language, len = 1, required = FALSE)
  time_field <- if (!is.null(dates)) {
    create_epidata_field_info("date", "date")
  } else {
    create_epidata_field_info("epiweek", "epiweek")
  }
  create_epidata_call(
    "wiki/",
    list(
      articles = articles,
      dates = dates,
      epiweeks = epiweeks,
      hours = hours,
      language = language
    ),
    list(
      create_epidata_field_info("article", "text"),
      time_field,
      create_epidata_field_info("count", "int"),
      create_epidata_field_info("total", "int"),
      create_epidata_field_info("hour", "int"),
      create_epidata_field_info("value", "float")
    )
  ) %>%
    fetch(fetch_args = fetch_args)
}
