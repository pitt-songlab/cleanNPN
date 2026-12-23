# Fake data standing in for what rnpn would return.
fake_npn_data <- data.frame(
  individual_id = c(1, 2),
  phenophase_id = 373,
  observation_date = as.Date(c("2025-04-01", "2025-04-02")),
  day_of_year = c(91, 92),
  phenophase_status = c(0, 1),
  observedby_person_id = c(10, 20),
  site_name = "Site A",
  dataset_id = 5
)

# Replaces rnpn::npn_download_status_data() for the duration of one test.
# It records every call in `calls` and returns the fake data.
# Call this at the top of a test_that() block.
mock_npn_download <- function(calls, env = parent.frame()) {
  calls$n <- 0
  calls$args <- NULL

  testthat::local_mocked_bindings(
    npn_download_status_data = function(...) {
      calls$n <- calls$n + 1
      calls$args <- list(...)
      fake_npn_data
    },
    .package = "rnpn",
    .env = env
  )
}

test_that("'leaf' requests phenophase class 3", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  download_test_data("leaf")

  expect_equal(calls$n, 1)
  expect_equal(calls$args$pheno_class_ids, 3)
})

test_that("'flower' requests phenophase class 7", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  download_test_data("flower")

  expect_equal(calls$n, 1)
  expect_equal(calls$args$pheno_class_ids, 7)
})

test_that("the default phenophase is 'leaf'", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  download_test_data()

  expect_equal(calls$args$pheno_class_ids, 3)
})

test_that("the fixed query parameters are always sent", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  download_test_data("flower")

  expect_equal(calls$args$species_ids, 3)      # red maple
  expect_equal(calls$args$years, 2025)
  expect_equal(calls$args$request_source, "package_example_dataset_cleanNPN")
  expect_setequal(
    calls$args$additional_fields,
    c("ObservedBy_Person_ID", "Site_Name", "Dataset_ID")
  )
})

test_that("the downloaded data is returned unchanged", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  expect_identical(download_test_data("leaf"), fake_npn_data)
})

test_that("an invalid phenophase is an error and nothing is downloaded", {
  skip_if_not_installed("rnpn")
  calls <- new.env()
  mock_npn_download(calls)

  expect_error(download_test_data("fruit"), "one of")
  expect_error(download_test_data(c("leaf", "flower", "fruit")))
  expect_equal(calls$n, 0)
})

test_that("live download returns the documented columns", {
  skip_on_cran()
  skip_on_ci()
  skip_if_offline()
  skip_if_not_installed("rnpn")

  result <- download_test_data("leaf")

  expect_s3_class(result, "data.frame")
  expect_true(all(c(
    "individual_id", "phenophase_id", "observation_date", "day_of_year",
    "phenophase_status", "observedby_person_id", "site_name", "dataset_id"
  ) %in% names(result)))
})

test_that("observation_date is converted from text to Date", {
  skip_if_not_installed("rnpn")

  # The real download returns dates as text, so make the fake do the same
  text_dates <- fake_npn_data
  text_dates$observation_date <- as.character(text_dates$observation_date)

  testthat::local_mocked_bindings(
    npn_download_status_data = function(...) text_dates,
    .package = "rnpn"
  )

  result <- download_test_data("leaf")

  expect_s3_class(result$observation_date, "Date")
  expect_equal(result$observation_date, fake_npn_data$observation_date)
})
