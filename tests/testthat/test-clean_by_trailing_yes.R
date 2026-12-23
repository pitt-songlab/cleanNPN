# Helper: builds a small observation data frame. Scalars are recycled, so you
# only spell out what differs between rows.
make_trailing_obs <- function(observation_date,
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
  obs <- make_trailing_obs(
    c("2023-12-27", "2023-12-29", "2024-01-02", "2024-01-03", "2024-01-03"),
    phenophase_status = c(0, 0, 1, 1, 0)
  )

  with_conflict <- clean_by_trailing_yes(obs, trailing_window_days = 7, include_conflict = TRUE)
  without_conflict <- clean_by_trailing_yes(obs, trailing_window_days = 7, include_conflict = FALSE)

  # Worked out by hand, with a window of [date + 1, date + 7]:
  #   Dec 27: Jan 2 (yes), Jan 3 (yes, conflict)            -> 2 (1 without conflicts)
  #   Dec 29: Jan 2, Jan 3 (conflict)                       -> 2 (1 without conflicts)
  #   Jan 2:  Jan 3 (conflict)                              -> 1 (0 without conflicts)
  #   Jan 3 (both rows): nothing in Jan 4-10                -> 0
  expect_equal(with_conflict$trailing_yes_count, c(2, 2, 1, 0, 0))
  expect_equal(without_conflict$trailing_yes_count, c(1, 1, 0, 0, 0))
  expect_equal(with_conflict$is_conflict, c(FALSE, FALSE, FALSE, TRUE, TRUE))
})

test_that("window includes date + N and excludes date + (N + 1)", {
  # Apr 8 is 7 days after Apr 1 (in, edge). Apr 9 is 8 days after (out).
  edge_in <- make_trailing_obs(c("2023-04-01", "2023-04-08"), c(0, 1))
  edge_out <- make_trailing_obs(c("2023-04-01", "2023-04-09"), c(0, 1))

  expect_equal(clean_by_trailing_yes(edge_in, trailing_window_days = 7)$trailing_yes_count[1], 1)
  expect_equal(clean_by_trailing_yes(edge_out, trailing_window_days = 7)$trailing_yes_count[1], 0)
})

test_that("window includes the next day but never the date itself", {
  obs <- make_trailing_obs(c("2023-04-01", "2023-04-02"), c(1, 1))

  # Apr 1 sees Apr 2 but not itself. Apr 2 sees nothing after it.
  expect_equal(clean_by_trailing_yes(obs)$trailing_yes_count, c(1, 0))
})

test_that("records on the same date do not count toward each other", {
  obs <- make_trailing_obs(c("2023-04-01", "2023-04-01"), phenophase_status = c(1, 1))

  expect_equal(clean_by_trailing_yes(obs)$trailing_yes_count, c(0, 0))
})

test_that("counts 'yes' records, not days", {
  obs <- make_trailing_obs(
    c("2023-04-01", "2023-04-03", "2023-04-03"),
    phenophase_status = c(0, 1, 1)
  )

  result <- clean_by_trailing_yes(obs)

  expect_equal(result$trailing_yes_count, c(2, 0, 0))
  expect_false(any(result$is_conflict))
})

test_that("only 'yes' records are counted, not 'no' or 'uncertain'", {
  obs <- make_trailing_obs(
    c("2023-04-01", "2023-04-02", "2023-04-03", "2023-04-05"),
    phenophase_status = c(0, 0, -1, 1)
  )

  # The only "yes" is on Apr 5, which falls in the window of every earlier row
  expect_equal(clean_by_trailing_yes(obs)$trailing_yes_count, c(1, 1, 1, 0))
})

test_that("the window crosses the January 1st boundary", {
  obs <- make_trailing_obs(
    c("2023-12-20", "2023-12-29", "2024-01-03"),
    phenophase_status = c(0, 0, 1)
  )

  result <- clean_by_trailing_yes(obs, trailing_window_days = 7)

  # Dec 29's window is Dec 30 - Jan 5: it includes Jan 3. Dec 20's window ends Dec 27.
  expect_equal(result$trailing_yes_count, c(0, 1, 0))
})

test_that("trailing_window_days changes the window length", {
  obs <- make_trailing_obs(c("2023-04-01", "2023-04-04"), phenophase_status = c(0, 1))

  # Apr 4 is 3 days after Apr 1
  expect_equal(clean_by_trailing_yes(obs, trailing_window_days = 2)$trailing_yes_count[1], 0)
  expect_equal(clean_by_trailing_yes(obs, trailing_window_days = 3)$trailing_yes_count[1], 1)
})

test_that("include_conflict controls whether conflicting 'yes' records are counted", {
  obs <- make_trailing_obs(
    c("2023-04-01", "2023-04-03", "2023-04-03", "2023-04-04"),
    phenophase_status = c(0, 1, 0, 1)
  )
  # Apr 3 has a yes and a no (a conflict). Apr 4 has a non-conflicting yes.

  with_conflict    <- clean_by_trailing_yes(obs, include_conflict = TRUE)
  without_conflict <- clean_by_trailing_yes(obs, include_conflict = FALSE)

  # Apr 1 sees the Apr 3 conflict "yes" only if conflicts are included, plus Apr 4 always
  # Both Apr 3 rows see only Apr 4
  expect_equal(with_conflict$trailing_yes_count,    c(2, 1, 1, 0))
  expect_equal(without_conflict$trailing_yes_count, c(1, 1, 1, 0))

  # The flag itself is the same either way
  expect_equal(with_conflict$is_conflict, without_conflict$is_conflict)
})

test_that("is_conflict is TRUE only for a yes and a no on the same individual, phenophase, and date", {
  obs <- rbind(
    make_trailing_obs(c("2023-04-01", "2023-04-01"), c(1, 0)),   # yes + no: conflict
    make_trailing_obs(c("2023-04-02", "2023-04-02"), c(0, 0)),   # no + no: not a conflict
    make_trailing_obs(c("2023-04-03", "2023-04-03"), c(1, -1)),  # yes + uncertain: not a conflict
    make_trailing_obs("2023-04-01", 1, individual_id = 2)        # same date, different individual
  )

  result <- clean_by_trailing_yes(obs)

  expect_equal(result$is_conflict, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("each individual and phenophase is counted separately", {
  obs <- rbind(
    make_trailing_obs(c("2023-04-01", "2023-04-03"), c(0, 1), individual_id = 1, phenophase_id = 501),
    make_trailing_obs("2023-04-03", 1, individual_id = 1, phenophase_id = 502),
    make_trailing_obs("2023-04-03", 1, individual_id = 2, phenophase_id = 501)
  )

  result <- clean_by_trailing_yes(obs)

  # Sorted by individual, phenophase, date. Only the (1, 501) Apr 1 row
  # has a "yes" after it in its own group.
  expect_equal(result$individual_id, c(1, 1, 1, 2))
  expect_equal(result$phenophase_id, c(501, 501, 502, 501))
  expect_equal(result$trailing_yes_count, c(1, 0, 0, 0))
})

test_that("output keeps all rows and columns, sorted by individual, phenophase, and date", {
  obs <- make_trailing_obs(
    c("2023-04-01", "2023-04-05", "2023-04-01"),
    phenophase_status = 0,
    individual_id = c(2, 1, 1)
  )
  obs$observation_id <- 1:3  # extra columns should be carried along with their rows

  result <- clean_by_trailing_yes(obs)

  expect_equal(nrow(result), 3)
  expect_setequal(names(result), c(names(obs), "trailing_yes_count", "is_conflict"))
  expect_equal(result$individual_id, c(1, 1, 2))
  expect_equal(result$observation_date, as.Date(c("2023-04-01", "2023-04-05", "2023-04-01")))
  expect_equal(result$observation_id, c(3, 2, 1))
})

test_that("output is an ungrouped tibble with the expected column types", {
  result <- clean_by_trailing_yes(make_trailing_obs("2023-04-01", 1))

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
  expect_type(result$is_conflict, "logical")
  expect_type(result$trailing_yes_count, "double")
})

test_that("defaults are a 7-day window with conflicts included", {
  obs <- make_trailing_obs(
    c("2023-04-01", "2023-04-03", "2023-04-03", "2023-04-04"),
    phenophase_status = c(0, 1, 0, 1)
  )

  expect_equal(
    clean_by_trailing_yes(obs),
    clean_by_trailing_yes(obs, trailing_window_days = 7, include_conflict = TRUE)
  )
})

test_that("errors when a required column is missing", {
  obs <- make_trailing_obs("2023-04-01", 1)

  expect_error(clean_by_trailing_yes(dplyr::select(obs, -observation_date)))
  expect_error(clean_by_trailing_yes(dplyr::select(obs, -phenophase_status)))
})
