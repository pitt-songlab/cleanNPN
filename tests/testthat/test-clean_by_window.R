# Helper: builds a small observation data frame with a row id so tests can
# check exactly which rows survived.
make_doy_obs <- function(day_of_year) {
  n <- length(day_of_year)
  data.frame(
    row_id = seq_len(n),
    individual_id = rep(1, n),
    phenophase_id = rep(501, n),
    day_of_year = day_of_year,
    phenophase_status = rep(1, n)
  )
}

test_that("matches the documented example with both bounds", {
  obs <- data.frame(
    individual_id = 1,
    phenophase_id = 501,
    day_of_year = c(10, 60, 100, 150, 200, 300),
    phenophase_status = c(0, 0, 1, 1, 1, 0)
  )

  result <- clean_by_window(obs, min_doy = 60, max_doy = 200)

  expect_equal(result$day_of_year, c(60, 100, 150, 200))
})

test_that("both bounds are inclusive", {
  obs <- make_doy_obs(c(59, 60, 61, 199, 200, 201))

  result <- clean_by_window(obs, min_doy = 60, max_doy = 200)

  expect_equal(result$day_of_year, c(60, 61, 199, 200))
})

test_that("a lower limit only keeps days at or above it", {
  obs <- make_doy_obs(c(10, 60, 100, 150, 200, 300))

  expect_equal(clean_by_window(obs, min_doy = 100)$day_of_year, c(100, 150, 200, 300))
})

test_that("an upper limit only keeps days at or below it", {
  obs <- make_doy_obs(c(10, 60, 100, 150, 200, 300))

  expect_equal(clean_by_window(obs, max_doy = 100)$day_of_year, c(10, 60, 100))
})

test_that("with both bounds NULL, all non-missing rows are returned", {
  obs <- make_doy_obs(c(1, 183, 366))

  result <- clean_by_window(obs)

  expect_equal(result$day_of_year, c(1, 183, 366))
  expect_equal(nrow(result), nrow(obs))
})

test_that("a single-day window keeps only that day", {
  obs <- make_doy_obs(c(99, 100, 100, 101))

  result <- clean_by_window(obs, min_doy = 100, max_doy = 100)

  expect_equal(result$row_id, c(2, 3))
})

test_that("rows with NA day_of_year are removed when bounds are given", {
  obs <- data.frame(
    individual_id = 1,
    phenophase_id = 501,
    day_of_year = c(10, NA, 100, NA, 200, 300),
    phenophase_status = c(0, 1, 1, 0, 1, 0)
  )

  result <- clean_by_window(obs, min_doy = 60, max_doy = 200)

  expect_equal(result$day_of_year, c(100, 200))
  expect_false(anyNA(result$day_of_year))
})

test_that("rows with NA day_of_year are removed even when both bounds are NULL", {
  obs <- make_doy_obs(c(10, NA, 100, NA))

  result <- clean_by_window(obs)

  expect_equal(result$day_of_year, c(10, 100))
})

test_that("returns zero rows when min_doy is greater than max_doy", {
  obs <- make_doy_obs(c(10, 100, 200, 330, 360))

  # A wrap-around window (day 330 to day 30) is not supported
  result <- clean_by_window(obs, min_doy = 330, max_doy = 30)

  expect_equal(nrow(result), 0)
})

test_that("returns zero rows, with columns intact, when nothing is in the window", {
  obs <- make_doy_obs(c(10, 20))

  result <- clean_by_window(obs, min_doy = 100, max_doy = 200)

  expect_equal(nrow(result), 0)
  expect_named(result, names(obs))
})

test_that("handles zero-row input", {
  obs <- make_doy_obs(numeric(0))

  result <- clean_by_window(obs, min_doy = 60, max_doy = 200)

  expect_equal(nrow(result), 0)
  expect_named(result, names(obs))
})

test_that("accepts day 366 for leap years", {
  obs <- make_doy_obs(c(365, 366))

  expect_equal(clean_by_window(obs, min_doy = 366)$day_of_year, 366)
})

test_that("keeps all original columns, values, and row order", {
  obs <- make_doy_obs(c(300, 100, 200, 10))
  obs$site <- c("a", "b", "c", "d")

  result <- clean_by_window(obs, min_doy = 50, max_doy = 250)

  expect_named(result, names(obs))
  expect_equal(result$row_id, c(2, 3))
  expect_equal(result$site, c("b", "c"))
})

test_that("output is a tibble, and tibble input also works", {
  obs <- make_doy_obs(c(10, 100))

  expect_s3_class(clean_by_window(obs), "tbl_df")
  expect_equal(clean_by_window(dplyr::as_tibble(obs), min_doy = 50)$day_of_year, 100)
})

test_that("errors when day_of_year is missing", {
  obs <- make_doy_obs(100)

  expect_error(clean_by_window(dplyr::select(obs, -day_of_year), min_doy = 50))
})
