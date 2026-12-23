# Helper: the documented example data, with day_of_year added. Rows are:
#   Apr 1  obs 10  no
#   Apr 3  obs 10  no    <- conflict with the next row
#   Apr 3  obs 20  yes   <- conflict
#   Apr 5  obs 10  yes
#   Apr 7  obs 10  yes
#   Apr 9  obs 10  yes
#   Apr 11 obs 10  no
# (2024 is a leap year, so Apr 1 is day 92 and Apr 5 is day 96.)
make_example_obs <- function() {
  dates <- as.Date("2024-04-01") + c(0, 2, 2, 4, 6, 8, 10)
  data.frame(
    individual_id = 1,
    phenophase_id = 501,
    observation_date = dates,
    observedby_person_id = c(10, 10, 20, 10, 10, 10, 10),
    phenophase_status = c(0, 0, 1, 1, 1, 1, 0),
    day_of_year = lubridate::yday(dates)
  )
}

# clean_data() prints a message for each step. Silence it in tests that
# aren't about the messages.
quiet_clean <- function(...) suppressMessages(clean_data(...))

test_that("returns data unchanged, with no messages, when no step is requested", {
  obs <- make_example_obs()

  expect_identical(quiet_clean(obs), obs)
  # include_conflict does nothing unless a leading or trailing step runs
  expect_identical(quiet_clean(obs, include_conflict = FALSE), obs)
  expect_length(capture_messages(clean_data(obs)), 0)
})

test_that("a window length without its threshold (or vice versa) skips the step with a warning", {
  obs <- make_example_obs()

  expect_warning(result <- quiet_clean(obs, leading_window_days = 7), "min_leading_no")
  expect_identical(result, obs)

  expect_warning(result <- quiet_clean(obs, min_leading_no = 1), "min_leading_no")
  expect_identical(result, obs)

  expect_warning(result <- quiet_clean(obs, trailing_window_days = 7), "min_trailing_yes")
  expect_identical(result, obs)

  expect_warning(result <- quiet_clean(obs, min_trailing_yes = 1), "min_trailing_yes")
  expect_identical(result, obs)
})

test_that("no warning when both arguments of a pair, or neither, are supplied", {
  obs <- make_example_obs()

  expect_no_warning(quiet_clean(obs))
  expect_no_warning(quiet_clean(obs, min_leading_no = 1, leading_window_days = 7))
  expect_no_warning(quiet_clean(obs, min_trailing_yes = 1, trailing_window_days = 7))
})

test_that("conflict resolution alone keeps the most experienced observer", {
  obs <- make_example_obs()

  result <- quiet_clean(obs, calculate_observation_option = "by_year")

  # Observer 10 (6 records) beats observer 20 (1 record) on Apr 3
  expect_equal(nrow(result), 6)
  expect_false(any(result$observedby_person_id == 20))
  expect_equal(result$phenophase_status[result$observation_date == as.Date("2024-04-03")], 0)
  expect_true(all(c("num_of_observations", "year") %in% names(result)))
  expect_false(any(c("leading_no_count", "trailing_yes_count", "is_conflict") %in% names(result)))
})

test_that("calculate_observation_by is passed through to conflict resolution", {
  obs <- make_example_obs()

  expect_equal(
    quiet_clean(obs, calculate_observation_option = "other", calculate_observation_by = "year"),
    quiet_clean(obs, calculate_observation_option = "by_year")
  )
})

test_that("trailing 'yes' step keeps rows at or above the threshold", {
  obs <- make_example_obs()

  # Trailing counts (window = date + 1 to date + 7, conflicts included),
  # in date order: Apr 1 = 3, Apr 3 = 3, Apr 3 = 3, Apr 5 = 2, Apr 7 = 1, Apr 9 = 0, Apr 11 = 0
  at_least_2 <- quiet_clean(obs, min_trailing_yes = 2, trailing_window_days = 7)
  expect_equal(
    at_least_2$observation_date,
    as.Date(c("2024-04-01", "2024-04-03", "2024-04-03", "2024-04-05"))
  )
  expect_equal(at_least_2$trailing_yes_count, c(3, 3, 3, 2))

  at_least_3 <- quiet_clean(obs, min_trailing_yes = 3, trailing_window_days = 7)
  expect_equal(at_least_3$trailing_yes_count, c(3, 3, 3))
})

test_that("leading 'no' step keeps rows at or above the threshold", {
  obs <- make_example_obs()

  # Leading counts (window = date - 7 to date - 1, conflicts included),
  # in date order: 0, 1, 1, 2, 2, 1, 0
  result <- quiet_clean(obs, min_leading_no = 2, leading_window_days = 7)

  expect_equal(result$observation_date, as.Date(c("2024-04-05", "2024-04-07")))
  expect_equal(result$leading_no_count, c(2, 2))
})

test_that("include_conflict changes which rows survive the leading step", {
  obs <- make_example_obs()

  # The only "no" that can lift Apr 5 and Apr 7 to a count of 2 is the
  # conflicting "no" on Apr 3. Without it, the counts are 0, 1, 1, 1, 1, 0, 0.
  with_conflict <- quiet_clean(obs, min_leading_no = 2, leading_window_days = 7, include_conflict = TRUE)
  without_conflict <- quiet_clean(obs, min_leading_no = 2, leading_window_days = 7, include_conflict = FALSE)

  expect_equal(nrow(with_conflict), 2)
  expect_equal(nrow(without_conflict), 0)
})

test_that("include_conflict changes which rows survive the trailing step", {
  obs <- make_example_obs()

  # Apr 1 only reaches a count of 3 if the conflicting "yes" on Apr 3 is counted.
  with_conflict <- quiet_clean(obs, min_trailing_yes = 3, trailing_window_days = 7, include_conflict = TRUE)
  without_conflict <- quiet_clean(obs, min_trailing_yes = 3, trailing_window_days = 7, include_conflict = FALSE)

  expect_equal(
    with_conflict$observation_date,
    as.Date(c("2024-04-01", "2024-04-03", "2024-04-03"))
  )
  expect_equal(without_conflict$observation_date, as.Date(c("2024-04-03", "2024-04-03")))
})

test_that("a threshold of 0 is a real threshold, not a skipped step", {
  obs <- make_example_obs()

  result <- quiet_clean(obs, min_trailing_yes = 0, trailing_window_days = 7)

  expect_equal(nrow(result), nrow(obs))
  expect_true("trailing_yes_count" %in% names(result))
})

test_that("the day-of-year window step filters on both bounds, inclusively", {
  obs <- make_example_obs()

  result <- quiet_clean(obs, min_doy = 96, max_doy = 100)

  expect_equal(result$day_of_year, c(96, 98, 100))
  expect_named(result, names(obs))
})

test_that("the day-of-year window step runs with only one bound", {
  obs <- make_example_obs()

  expect_equal(quiet_clean(obs, min_doy = 98)$day_of_year, c(98, 100, 102))
  expect_equal(quiet_clean(obs, max_doy = 94)$day_of_year, c(92, 94, 94))
})

test_that("leading and trailing counts are both calculated before either filter", {
  obs <- make_example_obs()

  # Leading >= 2 keeps Apr 5 and Apr 7. Trailing >= 2 keeps Apr 1-5.
  # Only Apr 5 passes both. If the trailing count were recalculated after the
  # leading filter, Apr 5's count would drop to 1 and the result would be empty.
  result <- quiet_clean(
    obs,
    min_leading_no = 2, leading_window_days = 7,
    min_trailing_yes = 2, trailing_window_days = 7
  )

  expect_equal(result$observation_date, as.Date("2024-04-05"))
  expect_equal(result$leading_no_count, 2)
  expect_equal(result$trailing_yes_count, 2)
})

test_that("conflicts are resolved before the window counts are calculated", {
  obs <- make_example_obs()

  # Without resolving conflicts, trailing counts are 3, 3, 3, 2, 1, 0, 0.
  unresolved <- quiet_clean(obs, min_trailing_yes = 3, trailing_window_days = 7)
  expect_equal(nrow(unresolved), 3)

  # After resolving, the Apr 3 "yes" from observer 20 is gone, so the counts
  # become Apr 1 = 2, Apr 3 = 3, Apr 5 = 2, Apr 7 = 1, Apr 9 = 0, Apr 11 = 0.
  resolved <- quiet_clean(
    obs,
    calculate_observation_option = "by_year",
    min_trailing_yes = 3, trailing_window_days = 7
  )
  expect_equal(resolved$observation_date, as.Date("2024-04-03"))
  expect_false(any(resolved$is_conflict))
})

test_that("all steps combine as in the documented example", {
  obs <- make_example_obs()

  result <- quiet_clean(
    obs,
    calculate_observation_option = "all_years",
    min_leading_no = 1, leading_window_days = 7,
    min_trailing_yes = 1, trailing_window_days = 7,
    min_doy = 60, max_doy = 200
  )

  # After resolution: leading counts are 0, 1, 2, 2, 1, 0 and trailing counts
  # are 2, 3, 2, 1, 0, 0 (Apr 1, 3, 5, 7, 9, 11). Only Apr 3, 5, 7 have both >= 1.
  expect_equal(result$observation_date, as.Date(c("2024-04-03", "2024-04-05", "2024-04-07")))
  expect_true(all(c(
    "num_of_observations", "year", "leading_no_count", "trailing_yes_count", "is_conflict"
  ) %in% names(result)))
})

test_that("a progress message is printed for each step that runs, in order", {
  obs <- make_example_obs()

  all_steps <- capture_messages(clean_data(
    obs,
    calculate_observation_option = "all_years",
    min_leading_no = 1, leading_window_days = 7,
    min_trailing_yes = 1, trailing_window_days = 7,
    min_doy = 60, max_doy = 200
  ))
  expect_equal(
    trimws(all_steps),
    c(
      "Cleaning by resolving conflict",
      "Cleaning by leading no",
      "Cleaning by trailing yes",
      "Cleaning by window"
    )
  )

  trailing_only <- capture_messages(
    clean_data(obs, min_trailing_yes = 1, trailing_window_days = 7)
  )
  expect_equal(trimws(trailing_only), "Cleaning by trailing yes")
})

test_that("returns zero rows, with columns intact, when no record meets a threshold", {
  obs <- make_example_obs()

  result <- quiet_clean(obs, min_trailing_yes = 10, trailing_window_days = 7)

  expect_equal(nrow(result), 0)
  expect_true(all(c(names(obs), "trailing_yes_count", "is_conflict") %in% names(result)))
})

test_that("output is an ungrouped tibble whenever a step runs", {
  obs <- make_example_obs()

  result <- quiet_clean(obs, min_trailing_yes = 1, trailing_window_days = 7)

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
})

test_that("calculate_observation_option = 'other' without calculate_observation_by is an error", {
  obs <- make_example_obs()

  expect_error(
    suppressMessages(clean_data(obs, calculate_observation_option = "other")),
    "must be provided"
  )
})

test_that("columns are only required by the steps that use them", {
  obs <- make_example_obs()

  # day_of_year is only needed for the window step
  no_doy <- dplyr::select(obs, -day_of_year)
  expect_s3_class(
    quiet_clean(no_doy, min_trailing_yes = 1, trailing_window_days = 7),
    "tbl_df"
  )
  expect_error(quiet_clean(no_doy, min_doy = 50))

  # observedby_person_id is only needed for conflict resolution
  no_observer <- dplyr::select(obs, -observedby_person_id)
  expect_s3_class(
    quiet_clean(no_observer, min_trailing_yes = 1, trailing_window_days = 7),
    "tbl_df"
  )
  expect_error(quiet_clean(no_observer, calculate_observation_option = "by_year"))
})
