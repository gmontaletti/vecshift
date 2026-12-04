# Test vecshift_fast correctness: invariants, edge cases, and performance

test_that("vecshift_fast preserves duration invariant (sum(durata) == elapsed_time)", {
  test_data <- generate_test_data("multiple_people")
  result <- vecshift_fast(test_data)

  # Duration invariant: per person, sum(durata) == max(fine) - min(inizio) + 1
  check <- result[,
    list(
      sum_durata = sum(as.numeric(durata)),
      elapsed = as.numeric(max(fine) - min(inizio)) + 1
    ),
    by = cf
  ]
  expect_true(all(abs(check$sum_durata - check$elapsed) < 1e-6, na.rm = TRUE))
})

test_that("vecshift_fast over_id = 0 for unemployment periods", {
  test_data <- generate_test_data("employment_with_gap")
  result <- vecshift_fast(test_data)

  unemployment <- result[arco == 0]
  expect_gt(nrow(unemployment), 0)
  expect_true(all(unemployment$over_id == 0L))
})

test_that("vecshift_fast over_id > 0 for employment periods", {
  test_data <- generate_test_data("overlapping_employment")
  result <- vecshift_fast(test_data)

  employment <- result[arco > 0]
  expect_gt(nrow(employment), 0)
  expect_true(all(employment$over_id > 0L))
})

test_that("vecshift_fast handles single-day employment", {
  test_data <- generate_test_data("single_day")
  result <- vecshift_fast(test_data)

  expect_equal(nrow(result), 1)
  expect_equal(as.numeric(result$durata), 1)
  expect_equal(result$arco, 1L)
  expect_gt(result$over_id, 0L)
})

test_that("vecshift_fast handles negative prior as part-time", {
  test_data <- generate_test_data("negative_prior")
  result <- vecshift_fast(test_data)

  expect_true(all(result$prior %in% c(0L, 1L)))
  expect_true(any(result$prior == 0L)) # Negative prior → 0 (part-time)
})

test_that("vecshift_fast validates non-data.table input", {
  bad_data <- data.frame(
    id = 1L,
    cf = "PERSON001",
    inizio = as.Date("2023-01-01"),
    fine = as.Date("2023-12-31"),
    prior = 1L
  )

  expect_error(vecshift_fast(bad_data), "must be a data.table")
})

test_that("vecshift_fast validates missing columns", {
  bad_data <- data.table::data.table(
    id = 1L,
    cf = "PERSON001"
    # Missing inizio, fine, prior
  )

  expect_error(vecshift_fast(bad_data), "Missing required columns")
})

test_that("vecshift_fast validates wrong date type", {
  bad_data <- data.table::data.table(
    id = 1L,
    cf = "PERSON001",
    inizio = "not-a-date",
    fine = as.Date("2023-12-31"),
    prior = 1L
  )

  expect_error(vecshift_fast(bad_data), "must be Date or numeric")
})

test_that("vecshift_fast validates wrong prior type", {
  bad_data <- data.table::data.table(
    id = 1L,
    cf = "PERSON001",
    inizio = as.Date("2023-01-01"),
    fine = as.Date("2023-12-31"),
    prior = "not-numeric"
  )

  expect_error(vecshift_fast(bad_data), "must be numeric")
})

test_that("vecshift_fast warns on fine < inizio", {
  bad_data <- data.table::data.table(
    id = 1L,
    cf = "PERSON001",
    inizio = as.Date("2023-12-31"),
    fine = as.Date("2023-01-01"),
    prior = 1L
  )

  expect_warning(vecshift_fast(bad_data), "fine < inizio")
})

test_that("vecshift_fast validates granularity parameter", {
  test_data <- generate_test_data("single_employment")

  expect_error(vecshift_fast(test_data, granularity = "month"), "not yet implemented")
  expect_error(vecshift_fast(test_data, granularity = "hour"), "not yet implemented")
  expect_error(vecshift_fast(test_data, granularity = "week"), "Invalid 'granularity'")
})

test_that("vecshift_fast returns vecshift_result class", {
  test_data <- generate_test_data("single_employment")
  result <- vecshift_fast(test_data)

  expect_s3_class(result, "vecshift_result")
  expect_s3_class(result, "data.table")
  expect_s3_class(result, "data.frame")
  expect_true(is_vecshift_result(result))
})

test_that("vecshift_fast result has metadata attribute", {
  test_data <- generate_test_data("single_employment")
  result <- vecshift_fast(test_data)

  meta <- attr(result, "vecshift_metadata")
  expect_type(meta, "list")
  expect_true("granularity" %in% names(meta))
  expect_true("vecshift_version" %in% names(meta))
  expect_true("generated_at" %in% names(meta))
})

test_that("vecshift_fast summary verifies duration invariant", {
  test_data <- generate_test_data("multiple_people")
  result <- vecshift_fast(test_data)
  summary_result <- summary(result)

  expect_s3_class(summary_result, "summary.vecshift_result")
  expect_true(summary_result$duration_invariant)
  expect_equal(summary_result$n_persons, 2)
})

test_that("vecshift_fast handles custom column names", {
  custom_data <- data.table::data.table(
    person_id = c("A", "A", "B"),
    start_date = as.Date(c("2023-01-01", "2023-06-01", "2023-03-01")),
    end_date = as.Date(c("2023-05-31", "2023-12-31", "2023-11-30")),
    contract_id = 1:3,
    emp_type = c(1L, 0L, 1L)
  )

  result <- vecshift_fast(
    custom_data,
    person_col = "person_id",
    start_col = "start_date",
    end_col = "end_date",
    id_col = "contract_id",
    type_col = "emp_type"
  )

  expect_s3_class(result, "vecshift_result")
  expect_true("cf" %in% names(result))
  expect_equal(unique(result$cf), c("A", "B"))
})

test_that("vecshift_fast does not mutate input data.table", {
  test_data <- generate_test_data("overlapping_employment")
  original_nrow <- nrow(test_data)
  original_cols <- names(test_data)

  vecshift_fast(test_data)

  expect_equal(nrow(test_data), original_nrow)
  expect_identical(names(test_data), original_cols)
})
