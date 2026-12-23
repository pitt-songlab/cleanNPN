# Helper: builds a small observation data frame. Scalars are recycled, so you
# only spell out what differs between rows.
make_status_obs <- function(observation_date,
                            phenophase_status,
                            individual_id = 1,
                            phenophase_id = 501) {
  data.frame(
    individual_id = individual_id,
    phenophase_id = phenophase_id,
    observation_date = as.Date(observation_date),
    phenophase_status = phenophase_status
  )
}

test_that("matches the documented example, including the year boundary", {
  obs <- make_status_obs(
    c("2023-12-28", "2023-12-31", "2024-01-02", "2024-01-03", "2024-01-03"),
    phenophase_status = c(0, 0, 0, 1, 0)
  )

  result <- clean_by_leading_no(obs, leading_window_days = 7, include_conflict = TRUE)

  # Worked out by hand, with a window of [date - 7, date - 1]:
  #   Dec 28: nothing in Dec 21-27                          -> 0
  #   Dec 31: Dec 28                                        -> 1
  #   Jan 2:  Dec 28, Dec 31                                -> 2
  #   Jan 3 (both rows): Dec 28, Dec 31, Jan 2              -> 3
  expect_equal(result$leading_no_count, c(0, 1, 2, 3, 3))
  expect_equal(result$is_conflict, c(FALSE, FALSE, FALSE, TRUE, TRUE))
})

test_that("window includes date - N and excludes date - (N + 1) and the date itself", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-02", "2023-04-08", "2023-04-09"),
    phenophase_status = c(0, 1, 1, 1)
  )

  result <- clean_by_leading_no(obs, leading_window_days = 7)

  # Apr 1 is: 1 day before Apr 2 (in), 7 days before Apr 8 (in, edge),
  # 8 days before Apr 9 (out). The "no" on Apr 1 doesn't count toward itself.
  expect_equal(result$leading_no_count, c(0, 1, 1, 0))
})

test_that("records on the same date do not count toward each other", {
  obs <- make_status_obs(c("2023-04-01", "2023-04-01"), phenophase_status = c(0, 0))

  expect_equal(clean_by_leading_no(obs)$leading_no_count, c(0, 0))
})

test_that("counts 'no' records, not days", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-01", "2023-04-03"),
    phenophase_status = c(0, 0, 1)
  )

  result <- clean_by_leading_no(obs)

  expect_equal(result$leading_no_count, c(0, 0, 2))
  expect_false(any(result$is_conflict))
})

test_that("only 'no' records are counted, not 'yes' or 'uncertain'", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-02", "2023-04-03", "2023-04-05"),
    phenophase_status = c(1, -1, 0, 1)
  )

  # Only the "no" on Apr 3 falls in the window before Apr 5
  expect_equal(clean_by_leading_no(obs)$leading_no_count, c(0, 0, 0, 1))
})

test_that("the window crosses the January 1st boundary", {
  obs <- make_status_obs(
    c("2023-12-20", "2023-12-28", "2024-01-03"),
    phenophase_status = c(0, 0, 1)
  )

  result <- clean_by_leading_no(obs, leading_window_days = 7)

  # Jan 3's window is Dec 27 - Jan 2: it includes Dec 28 but not Dec 20
  expect_equal(result$leading_no_count, c(0, 0, 1))
})

test_that("leading_window_days changes the window length", {
  obs <- make_status_obs(c("2023-04-01", "2023-04-04"), phenophase_status = c(0, 1))

  # Apr 4 is 3 days after Apr 1
  expect_equal(clean_by_leading_no(obs, leading_window_days = 2)$leading_no_count[2], 0)
  expect_equal(clean_by_leading_no(obs, leading_window_days = 3)$leading_no_count[2], 1)
})

test_that("include_conflict controls whether conflicting 'no' records are counted", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-01", "2023-04-02", "2023-04-04"),
    phenophase_status = c(1, 0, 0, 1)
  )
  # Apr 1 has a yes and a no (a conflict). Apr 2 has a non-conflicting no.

  with_conflict    <- clean_by_leading_no(obs, include_conflict = TRUE)
  without_conflict <- clean_by_leading_no(obs, include_conflict = FALSE)

  # Apr 2: sees the Apr 1 conflict "no" only if conflicts are included
  # Apr 4: sees Apr 2 (always) plus the Apr 1 conflict "no" (sometimes)
  expect_equal(with_conflict$leading_no_count,    c(0, 0, 1, 2))
  expect_equal(without_conflict$leading_no_count, c(0, 0, 0, 1))

  # The flag itself is the same either way
  expect_equal(with_conflict$is_conflict, without_conflict$is_conflict)
})

test_that("is_conflict is TRUE only for a yes and a no on the same individual, phenophase, and date", {
  obs <- rbind(
    make_status_obs(c("2023-04-01", "2023-04-01"), c(1, 0)),   # yes + no: conflict
    make_status_obs(c("2023-04-02", "2023-04-02"), c(0, 0)),   # no + no: not a conflict
    make_status_obs(c("2023-04-03", "2023-04-03"), c(1, -1)),  # yes + uncertain: not a conflict
    make_status_obs("2023-04-01", 1, individual_id = 2)        # same date, different individual
  )

  result <- clean_by_leading_no(obs)

  expect_equal(result$is_conflict, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("each individual and phenophase is counted separately", {
  obs <- rbind(
    make_status_obs(c("2023-04-01", "2023-04-03"), c(0, 1), individual_id = 1, phenophase_id = 501),
    make_status_obs("2023-04-03", 1, individual_id = 1, phenophase_id = 502),
    make_status_obs("2023-04-03", 1, individual_id = 2, phenophase_id = 501)
  )

  result <- clean_by_leading_no(obs)

  # Sorted by individual, phenophase, date. Only the (1, 501) Apr 3 row
  # has a "no" in its own group.
  expect_equal(result$individual_id, c(1, 1, 1, 2))
  expect_equal(result$phenophase_id, c(501, 501, 502, 501))
  expect_equal(result$leading_no_count, c(0, 1, 0, 0))
})

test_that("output keeps all rows and columns, sorted by individual, phenophase, and date", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-05", "2023-04-01"),
    phenophase_status = 0,
    individual_id = c(2, 1, 1)
  )
  obs$observation_id <- 1:3  # extra columns should be carried along with their rows

  result <- clean_by_leading_no(obs)

  expect_equal(nrow(result), 3)
  expect_setequal(names(result), c(names(obs), "leading_no_count", "is_conflict"))
  expect_equal(result$individual_id, c(1, 1, 2))
  expect_equal(result$observation_date, as.Date(c("2023-04-01", "2023-04-05", "2023-04-01")))
  expect_equal(result$observation_id, c(3, 2, 1))
})

test_that("output is an ungrouped tibble with the expected column types", {
  result <- clean_by_leading_no(make_status_obs("2023-04-01", 0))

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
  expect_type(result$is_conflict, "logical")
  expect_type(result$leading_no_count, "double")
})

test_that("defaults are a 7-day window with conflicts included", {
  obs <- make_status_obs(
    c("2023-04-01", "2023-04-01", "2023-04-02", "2023-04-04"),
    phenophase_status = c(1, 0, 0, 1)
  )

  expect_equal(
    clean_by_leading_no(obs),
    clean_by_leading_no(obs, leading_window_days = 7, include_conflict = TRUE)
  )
})

test_that("errors when a required column is missing", {
  obs <- make_status_obs("2023-04-01", 0)

  expect_error(clean_by_leading_no(dplyr::select(obs, -observation_date)))
  expect_error(clean_by_leading_no(dplyr::select(obs, -phenophase_status)))
})
