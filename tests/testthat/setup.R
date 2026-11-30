current_cache <- cache_environ$epidatr_cache
disable_cache()
withr::defer(cache_environ$epidatr_cache <- current_cache, teardown_env())

# The package's own V4-sunset nudge and frozen-endpoint note (warn_v4_sunset()
# and note_frozen_endpoint() in R/utils.R) fire whenever a test calls a
# deprecated/frozen V4 endpoint (e.g. the endpoint-urls snapshot test, which
# calls all of them). That's expected here, not a signal something's broken,
# so mute both for the whole test run.
testthat::local_mocked_bindings(
  warn_v4_sunset = function(fn_name) invisible(NULL),
  note_frozen_endpoint = function(fn_name) invisible(NULL),
  .env = teardown_env()
)

# Don't let a developer's own access key leak into requests built by the tests.
withr::local_envvar(DELPHI_EPIDATA_ACCESS_KEY = "", .local_envir = teardown_env())

# do_request() calls get_access_key() on every request without an explicit
# access_key, and with no key set that warns once per session -- in whichever
# test happens to make the first request, breaking its expect_no_warning().
# Keep reading the env var (so env-var pickup stays testable) but don't warn.
# The unmocked function stays available to test-auth.R.
get_access_key_unmocked <- get_access_key
testthat::local_mocked_bindings(
  get_access_key = function() Sys.getenv("DELPHI_EPIDATA_ACCESS_KEY", unset = ""),
  .env = teardown_env()
)
