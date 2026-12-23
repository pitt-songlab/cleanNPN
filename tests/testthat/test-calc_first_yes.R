# Helper: builds a small observation data frame. day_of_year is derived from the
# date so the two columns are always consistent. Vectors are recycled, so you only
# need to spell out what differs between rows.
make_obs <- function(observation_date,
                     phenophase_status = 1,
                     individual_id = 1,
                     phenophase_id = 373) {
  observation_date <- as.Date(observation_date)
  data.frame(
    individual_id = individual_id,
    phenophase_id = phenophase_id,
    observation_date = observation_date,
    day_of_year = lubridate::yday(observation_date),
    phenophase_status = phenophase_status
  )
}

test_that("matches the documented example", {
  obs <- data.frame(
    observation_id = 1:5,
    individual_id = c(101, 101, 101, 101, 102),
    phenophase_id = 373,
    observation_date = as.Date(c(
      "2023-04-10", "2023-04-03", "2023-04-17", "2024-03-28", "2023-04-12"
    )),
    day_of_year = c(100, 93, 107, 88, 102),
    phenophase_status = c(1, 1, 1, 1, 0)
  )

  result <- calc_first_yes(obs)

  # Row order isn't part of the function's contract, so sort before comparing
  result <- dplyr::arrange(result, individual_id, year)

  expected <- dplyr::tibble(
    phenophase_id = c(373, 373),
    individual_id = c(101, 101),
    year = c(2023, 2024),
    day_of_first_yes = c(93, 88)
  )

  expect_equal(result, expected)
})

test_that("returns the earliest yes regardless of row order", {
  obs <- make_obs(c("2023-04-10", "2023-04-03", "2023-04-17"))

  expect_equal(calc_first_yes(obs)$day_of_first_yes, 93)
})

test_that("'no' and 'uncertain' records are ignored, even if earlier than the first yes", {
  obs <- make_obs(
    c("2023-02-01", "2023-03-01", "2023-04-03", "2023-04-10"),
    phenophase_status = c(0, -1, 1, 1)
  )

  expect_equal(calc_first_yes(obs)$day_of_first_yes, 93)
})

test_that("records with missing status are ignored", {
  obs <- make_obs(
    c("2023-03-01", "2023-04-03"),
    phenophase_status = c(NA, 1)
  )

  expect_equal(calc_first_yes(obs)$day_of_first_yes, 93)
})

test_that("combinations without any yes do not appear in the output", {
  obs <- rbind(
    make_obs("2023-04-03", phenophase_status = 1, individual_id = 1),
    make_obs("2023-04-03", phenophase_status = 0, individual_id = 2)
  )

  result <- calc_first_yes(obs)

  expect_equal(result$individual_id, 1)
  expect_equal(nrow(result), 1)
})

test_that("returns zero rows when there are no yes records", {
  obs <- make_obs(c("2023-04-03", "2023-04-10"), phenophase_status = c(0, -1))

  result <- calc_first_yes(obs)

  expect_equal(nrow(result), 0)
  expect_named(result, c("phenophase_id", "individual_id", "year", "day_of_first_yes"))
})

test_that("duplicate yes records on the same day give one row", {
  # e.g. two observers report the same individual on the same day
  obs <- make_obs(c("2023-04-03", "2023-04-03"))

  result <- calc_first_yes(obs)

  expect_equal(nrow(result), 1)
  expect_equal(result$day_of_first_yes, 93)
})

test_that("each calendar year is handled separately", {
  obs <- make_obs(c("2023-04-03", "2024-03-28"))

  result <- dplyr::arrange(calc_first_yes(obs), year)

  expect_equal(result$year, c(2023, 2024))
  expect_equal(result$day_of_first_yes, c(93, 88))
})

test_that("each individual and phenophase is handled separately", {
  obs <- make_obs(
    rep("2023-04-03", 3),
    individual_id = c(1, 1, 2),
    phenophase_id = c(373, 500, 373)
  )

  result <- calc_first_yes(obs)

  expect_equal(nrow(result), 3)
  expect_setequal(
    paste(result$individual_id, result$phenophase_id),
    c("1 373", "1 500", "2 373")
  )
})

test_that("output is an ungrouped tibble with the documented columns", {
  obs <- make_obs(c("2023-04-03", "2023-04-10"))
  obs$observation_id <- 1:2  # extra columns in the input should be ignored

  result <- calc_first_yes(obs)

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
  expect_named(result, c("phenophase_id", "individual_id", "year", "day_of_first_yes"))
})

test_that("works with tibble input as well as data frames", {
  obs <- dplyr::as_tibble(make_obs("2023-04-03"))

  expect_equal(calc_first_yes(obs)$day_of_first_yes, 93)
})

test_that("errors when a required column is missing", {
  obs <- make_obs("2023-04-03")

  expect_error(calc_first_yes(dplyr::select(obs, -day_of_year)))
  expect_error(calc_first_yes(dplyr::select(obs, -phenophase_status)))
})
