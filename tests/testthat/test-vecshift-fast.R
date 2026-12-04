# Test vecshift_fast equivalence with vecshift across all standard scenarios

# Helper: compare data tables ignoring vecshift_metadata and index attributes,
# normalizing column order and types.
compare_vecshift_results <- function(x, y) {
  xt <- as.data.table(x)
  yt <- as.data.table(y)
  attr(xt, "vecshift_metadata") <- NULL
  attr(yt, "vecshift_metadata") <- NULL
  attr(xt, "index") <- NULL
  attr(yt, "index") <- NULL

  # Canonical column order
  canon <- c("id", "cf", "prior", "arco", "fine", "inizio", "over_id", "durata")
  xt <- xt[, ..canon]
  yt <- yt[, ..canon]

  # Ensure arco is numeric (double) — slow version may return integer
  storage.mode(xt$arco) <- "double"
  storage.mode(yt$arco) <- "double"

  identical(xt, yt)
}

test_that("vecshift_fast produces identical output to vecshift (single employment)", {
  test_data <- generate_test_data("single_employment")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_s3_class(result_slow, "vecshift_result")
  expect_s3_class(result_fast, "vecshift_result")
  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (single part-time)", {
  test_data <- generate_test_data("single_parttime")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (employment with gap)", {
  test_data <- generate_test_data("employment_with_gap")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (consecutive employment)", {
  test_data <- generate_test_data("consecutive_employment")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (overlapping employment)", {
  test_data <- generate_test_data("overlapping_employment")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (complex overlapping)", {
  test_data <- generate_test_data("complex_overlapping")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (single day)", {
  test_data <- generate_test_data("single_day")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (multiple people)", {
  test_data <- generate_test_data("multiple_people")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (edge dates)", {
  test_data <- generate_test_data("edge_dates")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (all part-time overlap)", {
  test_data <- generate_test_data("all_parttime_overlap")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (all full-time overlap)", {
  test_data <- generate_test_data("all_fulltime_overlap")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast produces identical output to vecshift (negative prior)", {
  test_data <- generate_test_data("negative_prior")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast returns empty result for empty input", {
  test_data <- generate_test_data("empty")
  result_slow <- vecshift(test_data)
  result_fast <- vecshift_fast(test_data)

  expect_s3_class(result_fast, "vecshift_result")
  expect_equal(nrow(result_fast), 0)
  expect_true(compare_vecshift_results(result_slow, result_fast))
})

test_that("vecshift_fast result works with classify_employment_status", {
  test_data <- generate_test_data("overlapping_employment")
  result_fast <- vecshift_fast(test_data)
  result_classified <- classify_employment_status(result_fast)

  expect_s3_class(result_classified, "data.table")
  expect_true("stato" %in% names(result_classified))
  expect_gt(nrow(result_classified), 0)
})

test_that("vecshift_fast result works with merge_consecutive_employment", {
  test_data <- generate_test_data("overlapping_employment")
  result_fast <- vecshift_fast(test_data)
  result_merged <- merge_consecutive_employment(result_fast)

  expect_s3_class(result_merged, "data.table")
  expect_gt(nrow(result_merged), 0)
})
