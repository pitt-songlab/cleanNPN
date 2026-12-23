# Helper: builds a small observation data frame. Scalars are recycled, so you
# only spell out what differs between rows.
make_conflict_obs <- function(observation_date,
                              observer,
                              status = 1,
                              individual_id = 1,
                              phenophase_id = 501,
                              site_id = "A") {
  data.frame(
    individual_id = individual_id,
    phenophase_id = phenophase_id,
    observation_date = as.Date(observation_date),
    observedby_person_id = observer,
    site_id = site_id,
    phenophase_status = status
  )
}

test_that("matches the documented example", {
  obs <- data.frame(
    individual_id = 1,
    phenophase_id = 501,
    observation_date = as.Date(c(
      "2024-04-01", "2024-04-01", "2024-04-02", "2024-04-03", "2024-04-03"
    )),
    observedby_person_id = c(10, 20, 10, 10, 20),
    site_id = "A",
    phenophase_status = c(1, 0, 1, 1, 0)
  )

  result <- clean_by_resolving_conflict(obs)

  # Observer 10 has 3 records, observer 20 has 2, so 10 wins every conflict
  expect_equal(nrow(result), 3)
  expect_true(all(result$observedby_person_id == 10))
  expect_true(all(result$num_of_observations == 3))
  expect_setequal(result$observation_date, as.Date(c("2024-04-01", "2024-04-02", "2024-04-03")))
})

test_that("the observer with the most observations wins a conflict", {
  # Observer 20 has more records overall, so their "no" beats observer 10's "yes"
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-01", "2024-04-02", "2024-04-03"),
    observer = c(10, 20, 20, 20),
    status = c(1, 0, 0, 0)
  )

  result <- clean_by_resolving_conflict(obs)
  on_apr_1 <- result[result$observation_date == as.Date("2024-04-01"), ]

  expect_equal(nrow(on_apr_1), 1)
  expect_equal(on_apr_1$observedby_person_id, 20)
  expect_equal(on_apr_1$phenophase_status, 0)
})

test_that("'by_year' and 'all_years' can pick different winners", {
  # Observer 10: 3 records in 2023, 1 in 2024 (4 total).
  # Observer 20: 2 records in 2024 (2 total).
  # The only conflict is on 2024-04-01.
  obs <- make_conflict_obs(
    c("2023-04-01", "2023-04-02", "2023-04-03", "2024-04-01", "2024-04-01", "2024-05-01"),
    observer = c(10, 10, 10, 10, 20, 20),
    status = c(1, 1, 1, 1, 0, 1)
  )
  conflict_date <- as.Date("2024-04-01")

  by_year   <- clean_by_resolving_conflict(obs, "by_year")
  all_years <- clean_by_resolving_conflict(obs, "all_years")

  # In 2024 alone, observer 20 (2) beats observer 10 (1)
  winner_by_year <- by_year[by_year$observation_date == conflict_date, ]
  expect_equal(winner_by_year$observedby_person_id, 20)
  expect_equal(winner_by_year$num_of_observations, 2)

  # Across all years, observer 10 (4) beats observer 20 (2)
  winner_all_years <- all_years[all_years$observation_date == conflict_date, ]
  expect_equal(winner_all_years$observedby_person_id, 10)
  expect_equal(winner_all_years$num_of_observations, 4)

  # One record is dropped from the conflict date either way
  expect_equal(nrow(by_year), 5)
  expect_equal(nrow(all_years), 5)
})

test_that("'by_year' is the default option", {
  obs <- make_conflict_obs(
    c("2023-04-01", "2023-04-02", "2023-04-03", "2024-04-01", "2024-04-01", "2024-05-01"),
    observer = c(10, 10, 10, 10, 20, 20),
    status = c(1, 1, 1, 1, 0, 1)
  )

  expect_equal(
    clean_by_resolving_conflict(obs),
    clean_by_resolving_conflict(obs, calculate_observation_option = "by_year")
  )
})

test_that("'other' counts observations within the supplied grouping column", {
  # Observer 10: 1 record at site A, 3 at site B (4 total).
  # Observer 20: 2 records at site A.
  # The conflict is at site A on 2024-04-01.
  obs <- rbind(
    make_conflict_obs(c("2024-04-01", "2024-04-01", "2024-04-02"),
                      observer = c(10, 20, 20), status = c(1, 0, 1),
                      individual_id = 1, site_id = "A"),
    make_conflict_obs(c("2024-04-03", "2024-04-04", "2024-04-05"),
                      observer = 10, status = 1,
                      individual_id = 2, site_id = "B")
  )
  conflict_date <- as.Date("2024-04-01")

  all_years <- clean_by_resolving_conflict(obs, "all_years")
  by_site <- clean_by_resolving_conflict(
    obs,
    calculate_observation_option = "other",
    calculate_observation_by = "site_id"
  )

  # Overall, observer 10 (4) beats observer 20 (2)
  expect_equal(all_years$observedby_person_id[all_years$observation_date == conflict_date], 10)

  # Within site A, observer 20 (2) beats observer 10 (1)
  winner <- by_site[by_site$observation_date == conflict_date, ]
  expect_equal(winner$observedby_person_id, 20)
  expect_equal(winner$num_of_observations, 2)
})

test_that("'other' can use the derived year column and then matches 'by_year'", {
  obs <- make_conflict_obs(
    c("2023-04-01", "2023-04-02", "2023-04-03", "2024-04-01", "2024-04-01", "2024-05-01"),
    observer = c(10, 10, 10, 10, 20, 20),
    status = c(1, 1, 1, 1, 0, 1)
  )

  by_year <- clean_by_resolving_conflict(obs, "by_year")
  other_year <- clean_by_resolving_conflict(obs, "other", calculate_observation_by = "year")

  expect_equal(other_year, by_year)
})

test_that("'other' requires calculate_observation_by", {
  obs <- make_conflict_obs("2024-04-01", observer = 10)

  expect_error(
    clean_by_resolving_conflict(obs, calculate_observation_option = "other"),
    "must be provided"
  )
})

test_that("an unrecognised calculate_observation_option is an error", {
  obs <- make_conflict_obs("2024-04-01", observer = 10)

  expect_error(
    clean_by_resolving_conflict(obs, calculate_observation_option = "monthly"),
    "one of"
  )
})

test_that("a column named in calculate_observation_by must exist in the data", {
  obs <- make_conflict_obs("2024-04-01", observer = 10)

  expect_error(
    clean_by_resolving_conflict(obs, "other", calculate_observation_by = "not_a_column")
  )
})

test_that("uncertain and missing records are removed but still counted", {
  # Observer 10 has 3 records (one is the conflict, one uncertain, one NA).
  # Observer 20 has 2 records. Observer 10 only wins the conflict because the
  # uncertain and NA records are counted before they are removed.
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-01", "2024-04-02", "2024-04-03", "2024-04-04"),
    observer = c(10, 20, 10, 10, 20),
    status = c(1, 0, -1, NA, 1)
  )

  result <- clean_by_resolving_conflict(obs)

  expect_equal(nrow(result), 2)
  expect_false(any(result$phenophase_status == -1))
  expect_false(anyNA(result$phenophase_status))

  winner <- result[result$observation_date == as.Date("2024-04-01"), ]
  expect_equal(winner$observedby_person_id, 10)
  expect_equal(winner$num_of_observations, 3)
})

test_that("an uncertain record from the top observer does not block a lesser observer", {
  # Observer 10 (3 records) said "uncertain" on Apr 1. That record is removed
  # first, so observer 20 (1 record) is the only one left for that date.
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-01", "2024-04-02", "2024-04-03"),
    observer = c(10, 20, 10, 10),
    status = c(-1, 1, 1, 1)
  )

  result <- clean_by_resolving_conflict(obs)
  on_apr_1 <- result[result$observation_date == as.Date("2024-04-01"), ]

  expect_equal(nrow(on_apr_1), 1)
  expect_equal(on_apr_1$observedby_person_id, 20)
})

test_that("returns zero rows when every record is uncertain or missing", {
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-02"),
    observer = 10,
    status = c(-1, NA)
  )

  result <- clean_by_resolving_conflict(obs)

  expect_equal(nrow(result), 0)
  expect_true(all(c("num_of_observations", "year") %in% names(result)))
})

test_that("ties are preserved: both records are kept", {
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-01"),
    observer = c(10, 20),
    status = c(1, 0)
  )

  result <- clean_by_resolving_conflict(obs)

  expect_equal(nrow(result), 2)
  expect_setequal(result$observedby_person_id, c(10, 20))
})

test_that("records without a conflict are kept, even from low-count observers", {
  # Observer 20 has only 1 record but no one else reported on Apr 3
  obs <- make_conflict_obs(
    c("2024-04-01", "2024-04-02", "2024-04-03"),
    observer = c(10, 10, 20)
  )

  result <- clean_by_resolving_conflict(obs)

  expect_equal(nrow(result), 3)
})

test_that("conflicts are resolved separately for each individual and phenophase", {
  obs <- rbind(
    # Individual 1: observers 10 and 20 conflict on Apr 1
    make_conflict_obs("2024-04-01", observer = c(10, 20), individual_id = 1),
    # Individual 2: only observer 20 reported on Apr 1 (no conflict)
    make_conflict_obs("2024-04-01", observer = 20, individual_id = 2),
    # Extra records so observer 10 (3 total) outranks observer 20 (2 total)
    make_conflict_obs(c("2024-04-02", "2024-04-03"), observer = 10, individual_id = 1)
  )

  result <- clean_by_resolving_conflict(obs)

  expect_equal(nrow(result), 4)

  ind1_apr1 <- result[result$individual_id == 1 & result$observation_date == as.Date("2024-04-01"), ]
  ind2_apr1 <- result[result$individual_id == 2 & result$observation_date == as.Date("2024-04-01"), ]

  expect_equal(ind1_apr1$observedby_person_id, 10)
  expect_equal(ind2_apr1$observedby_person_id, 20)
})

test_that("year is derived from observation_date and overwrites an existing column", {
  obs <- make_conflict_obs(c("2023-04-01", "2024-04-01"), observer = 10)
  obs$year <- 1999

  result <- clean_by_resolving_conflict(obs)

  expect_equal(sort(result$year), c(2023, 2024))
})

test_that("output keeps original columns and adds num_of_observations and year", {
  obs <- make_conflict_obs("2024-04-01", observer = 10)
  obs$extra_col <- "keep me"

  result <- clean_by_resolving_conflict(obs)

  expect_true(all(c(names(obs), "num_of_observations", "year") %in% names(result)))
  expect_equal(result$extra_col, "keep me")
})

test_that("output is an ungrouped tibble", {
  result <- clean_by_resolving_conflict(make_conflict_obs("2024-04-01", observer = 10))

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
})

test_that("errors when a required column is missing", {
  obs <- make_conflict_obs("2024-04-01", observer = 10)

  expect_error(clean_by_resolving_conflict(dplyr::select(obs, -observedby_person_id)))
  expect_error(clean_by_resolving_conflict(dplyr::select(obs, -phenophase_status)))
  expect_error(clean_by_resolving_conflict(dplyr::select(obs, -observation_date)))
})
