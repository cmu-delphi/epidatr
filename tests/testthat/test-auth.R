test_that("get_api_key", {
  withr::with_envvar(c(DELPHI_EPIDATA_KEY = "epidata_key_from_envvar"), {
    expect_identical(get_api_key(), "epidata_key_from_envvar")
  })
})

test_that("get_access_key", {
  withr::with_envvar(c(DELPHI_EPIDATA_ACCESS_KEY = "access_key_from_envvar"), {
    expect_identical(get_access_key_unmocked(), "access_key_from_envvar")
  })
  withr::local_options(rlib_warning_verbosity = "verbose")
  withr::with_envvar(c(DELPHI_EPIDATA_ACCESS_KEY = ""), {
    expect_warning(
      expect_identical(get_access_key_unmocked(), ""),
      "No access key found"
    )
  })
})
