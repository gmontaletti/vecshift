# Test vecshift_fast() equivalence with vecshift()
#
# Contract under test: vecshift_fast() returns an object identical() to the
# one returned by vecshift() (values, types, classes, attributes, column order
# and row order), except for `generated_at` in the `vecshift_metadata`
# attribute. The same warnings must be raised by both functions.
#
# Invariants and input validation are covered in
# test-vecshift-fast-correctness.R.

# 1. Helpers -----

# Evaluate an expression collecting the warning messages it raises.
capture_with_warnings <- function(expr) {
  warnings <- character(0)
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warnings)
}

# Remove only `generated_at` from the metadata attribute (by reference, on an
# object owned by the test). Everything else is left untouched.
drop_generated_at <- function(x) {
  meta <- attr(x, "vecshift_metadata", exact = TRUE)
  meta$generated_at <- NULL
  data.table::setattr(x, "vecshift_metadata", meta)
  x
}

# One line per structural feature that identical() looks at and all.equal()
# may ignore: dimensions, column order, storage types, classes, attributes.
describe_structure <- function(x) {
  cols <- vapply(
    names(x),
    function(nm) {
      col <- x[[nm]]
      extra <- setdiff(names(attributes(col)), "class")
      sprintf(
        "%s <%s/%s%s>",
        nm,
        typeof(col),
        paste(class(col), collapse = "."),
        if (length(extra)) paste0("; attr: ", toString(extra)) else ""
      )
    },
    character(1)
  )
  c(
    sprintf("rows: %d", nrow(x)),
    paste("columns:", paste(cols, collapse = ", ")),
    paste("attributes:", toString(sort(names(attributes(x))))),
    paste("key:", toString(data.table::key(x))),
    paste("indices:", toString(data.table::indices(x)))
  )
}

# Strict comparison of two vecshift results: identical() on the whole object,
# without reordering rows or columns and without normalising types.
compare_vecshift_results <- function(x, y) {
  identical(drop_generated_at(x), drop_generated_at(y))
}

# Expectation: vecshift() and vecshift_fast() agree on `dt`, both on the
# returned object and on the warnings raised. Returns both results invisibly.
expect_fast_identical <- function(dt, ..., label = NULL) {
  slow <- capture_with_warnings(vecshift(dt, ...))
  fast <- capture_with_warnings(vecshift_fast(dt, ...))

  same_value <- compare_vecshift_results(slow$value, fast$value)
  same_warnings <- identical(slow$warnings, fast$warnings)

  msg <- NULL
  if (!same_value || !same_warnings) {
    msg <- c(
      sprintf(
        "vecshift_fast() differs from vecshift()%s.",
        if (is.null(label)) "" else paste0(" [", label, "]")
      )
    )
    if (!same_value) {
      diff_all_equal <- all.equal(slow$value, fast$value)
      msg <- c(
        msg,
        "all.equal(vecshift, vecshift_fast):",
        if (isTRUE(diff_all_equal)) {
          "  TRUE (difference only visible to identical())"
        } else {
          paste0("  ", diff_all_equal)
        },
        "structure (vecshift | vecshift_fast):",
        paste0("  ", describe_structure(slow$value)),
        "  --",
        paste0("  ", describe_structure(fast$value))
      )
    }
    if (!same_warnings) {
      msg <- c(
        msg,
        paste0("warnings vecshift: ", deparse(slow$warnings)),
        paste0("warnings vecshift_fast: ", deparse(fast$warnings))
      )
    }
    if (nrow(dt) <= 12L) {
      msg <- c(
        msg,
        "input:",
        paste0("  ", utils::capture.output(dput(as.data.frame(dt))))
      )
    }
  }

  testthat::expect(
    same_value && same_warnings,
    paste(msg, collapse = "\n")
  )
  invisible(list(slow = slow$value, fast = fast$value))
}

# Random contracts organised in employment blocks: within a block contracts
# overlap, between blocks the gap is 0 (fine == next inizio), 1 (adjacent) or
# longer (unemployment). Rows are shuffled, so persons are interleaved and
# their order of first appearance is not alphabetical.
make_block_contracts <- function(n_persons, seed, max_blocks = 4L) {
  set.seed(seed)
  per_person <- lapply(seq_len(n_persons), function(p) {
    n_blocks <- sample.int(max_blocks, 1L)
    cursor <- 18000L + sample(0:60, 1L)
    inizio <- integer(0)
    fine <- integer(0)
    for (b in seq_len(n_blocks)) {
      k <- sample.int(4L, 1L)
      start <- cursor + c(0L, sample(0:20, k - 1L, replace = TRUE))
      end <- start + sample(0:60, k, replace = TRUE)
      inizio <- c(inizio, start)
      fine <- c(fine, end)
      cursor <- max(end) + sample(c(0L, 1L, 1L, 2L, 5L, 30L, 90L), 1L)
    }
    list(p = rep.int(p, length(inizio)), inizio = inizio, fine = fine)
  })
  p <- unlist(lapply(per_person, `[[`, "p"))
  n <- length(p)
  dt <- data.table::data.table(
    id = sample.int(n),
    cf = sprintf("P%04d", p),
    inizio = as.Date(unlist(lapply(per_person, `[[`, "inizio"))),
    fine = as.Date(unlist(lapply(per_person, `[[`, "fine"))),
    prior = sample(c(-1L, 0L, 1L, 2L), n, replace = TRUE)
  )
  dt[sample.int(n)]
}

# Random contracts packed in a narrow date window: many ties on the same day
# between starts and ends of different contracts, one-day contracts, adjacent
# contracts and deep overlaps. With `inverted = TRUE` some records have
# fine < inizio.
make_dense_contracts <- function(n_persons, seed, inverted = FALSE) {
  set.seed(seed)
  n_contracts <- sample.int(8L, n_persons, replace = TRUE)
  n <- sum(n_contracts)
  inizio <- 19000L + sample(0:25, n, replace = TRUE)
  len <- sample(if (inverted) -3:8 else 0:8, n, replace = TRUE)
  dt <- data.table::data.table(
    id = seq_len(n),
    cf = rep.int(sprintf("D%03d", sample.int(n_persons)), n_contracts),
    inizio = as.Date(inizio),
    fine = as.Date(inizio + len),
    prior = sample(c(-1, 0, 0.5, 1, 3), n, replace = TRUE)
  )
  dt[sample.int(n)]
}

# 2. Comparison helper is strict -----

test_that("comparison helper detects type, attribute and order differences", {
  dt <- generate_test_data("overlapping_employment")
  base <- vecshift(dt)

  expect_true(compare_vecshift_results(vecshift(dt), vecshift(dt)))

  int_arco <- data.table::copy(base)
  int_arco[, arco := as.integer(arco)]
  expect_false(compare_vecshift_results(base, int_arco))

  reordered <- data.table::copy(base)
  data.table::setcolorder(reordered, rev(names(reordered)))
  expect_false(compare_vecshift_results(base, reordered))

  indexed <- data.table::copy(base)
  data.table::setindexv(indexed, "arco")
  expect_false(compare_vecshift_results(base, indexed))

  other_meta <- data.table::copy(base)
  meta <- attr(other_meta, "vecshift_metadata")
  meta$granularity <- "month"
  data.table::setattr(other_meta, "vecshift_metadata", meta)
  expect_false(compare_vecshift_results(base, other_meta))
})

test_that("generated_at is present in the metadata of both results", {
  dt <- generate_test_data("multiple_people")
  meta_slow <- attr(vecshift(dt), "vecshift_metadata")
  meta_fast <- attr(vecshift_fast(dt), "vecshift_metadata")

  expect_identical(names(meta_fast), names(meta_slow))
  expect_s3_class(meta_fast$generated_at, "POSIXct")
})

# 3. Standard scenarios -----

test_that("vecshift_fast is identical to vecshift on the standard scenarios", {
  scenarios <- c(
    "single_employment",
    "single_parttime",
    "employment_with_gap",
    "consecutive_employment",
    "overlapping_employment",
    "complex_overlapping",
    "single_day",
    "multiple_people",
    "edge_dates",
    "all_parttime_overlap",
    "all_fulltime_overlap",
    "negative_prior"
  )
  for (scenario in scenarios) {
    res <- expect_fast_identical(generate_test_data(scenario), label = scenario)
    expect_s3_class(res$fast, "vecshift_result")
  }
})

# 4. Random data -----

test_that("vecshift_fast is identical on random multi-block data (250 persons)", {
  for (seed in c(101L, 202L, 303L)) {
    dt <- make_block_contracts(250L, seed = seed)
    res <- expect_fast_identical(dt, label = paste("block data, seed", seed))

    # The data must exercise what the test is meant to be sensitive to.
    expect_gte(data.table::uniqueN(dt$cf), 200L)
    expect_true(is.unsorted(dt$cf))
    expect_gt(max(res$slow$over_id), data.table::uniqueN(dt$cf))
    expect_true(any(res$slow$arco == 0))
    expect_true(any(res$slow$arco >= 3))
  }
})

test_that("vecshift_fast is identical on dense data with same-day ties", {
  for (seed in 1:5) {
    dt <- make_dense_contracts(220L, seed = seed)
    res <- expect_fast_identical(dt, label = paste("dense data, seed", seed))
    expect_true(any(res$slow$arco >= 3))
  }
  # Ties between the end of a contract and the start of another one, and
  # one-day contracts, are present in the generated data.
  dt <- make_dense_contracts(220L, seed = 1L)
  expect_true(any(dt$inizio == dt$fine))
  ties <- dt[dt, on = list(cf, fine = inizio), nomatch = NULL]
  expect_gt(nrow(ties), 0L)
})

test_that("vecshift_fast is identical with both ordering strategies", {
  old_threads <- data.table::getDTthreads()
  on.exit(data.table::setDTthreads(old_threads), add = TRUE)
  dt <- make_dense_contracts(220L, seed = 42L)

  data.table::setDTthreads(1L)
  expect_fast_identical(dt, label = "1 data.table thread")

  data.table::setDTthreads(4L)
  skip_if(
    data.table::getDTthreads() < 4L,
    "fewer than 4 data.table threads available"
  )
  expect_fast_identical(dt, label = "4 data.table threads")
})

# 5. Exhaustive small inputs -----

test_that("vecshift_fast is identical on every pair of short contracts", {
  # Two contracts of one person, every combination of start and end in a
  # 4-day window (includes fine < inizio, identical contracts, same-day
  # start/end, adjacency and containment), followed by a second person.
  grid <- data.table::CJ(s1 = 1:4, e1 = 1:4, s2 = 1:4, e2 = 1:4)
  for (i in seq_len(nrow(grid))) {
    g <- grid[i]
    dt <- data.table::data.table(
      id = 1:3,
      cf = c("A", "A", "B"),
      inizio = as.Date(c(g$s1, g$s2, 2L), origin = "2024-01-01"),
      fine = as.Date(c(g$e1, g$e2, 3L), origin = "2024-01-01"),
      prior = c(1, 0, 1)
    )
    expect_fast_identical(dt, label = paste("pair", i))
  }
})

test_that("vecshift_fast is identical on single-person, single-contract inputs", {
  for (len in c(0L, 1L, 30L, -1L)) {
    dt <- data.table::data.table(
      id = 7L,
      cf = "A",
      inizio = as.Date("2024-03-01"),
      fine = as.Date("2024-03-01") + len,
      prior = 1
    )
    expect_fast_identical(dt, label = paste("one contract, length", len))
  }
})

test_that("vecshift_fast matches vecshift when data.table auto-index is off", {
  dt <- data.table::data.table(
    id = 1L,
    cf = "A",
    inizio = as.Date("2024-03-01"),
    fine = as.Date("2024-03-31"),
    prior = 1
  )
  old_options <- options(datatable.auto.index = FALSE)
  on.exit(options(old_options), add = TRUE)
  expect_fast_identical(dt, label = "auto.index = FALSE, one contract")
  expect_fast_identical(
    make_dense_contracts(30L, seed = 7L),
    label = "auto.index = FALSE, dense data"
  )
})

# 6. Targeted temporal patterns -----

test_that("vecshift_fast is identical with three or more overlapping contracts", {
  dt <- data.table::data.table(
    id = 1:5,
    cf = c("A", "A", "A", "A", "B"),
    inizio = as.Date(c(
      "2023-01-01",
      "2023-02-01",
      "2023-03-01",
      "2023-03-15",
      "2023-01-10"
    )),
    fine = as.Date(c(
      "2023-12-31",
      "2023-06-30",
      "2023-04-30",
      "2023-03-20",
      "2023-02-10"
    )),
    prior = c(1, 0, 1, -1, 1)
  )
  res <- expect_fast_identical(dt)
  expect_gte(max(res$slow$arco), 4)
})

test_that("vecshift_fast is identical when contracts start and end on the same day", {
  dt <- data.table::data.table(
    id = 1:6,
    cf = c("A", "A", "A", "B", "B", "B"),
    # A: same start for two contracts, third starts on the day the first ends
    # B: same end for two contracts, third is a one-day contract on that day
    inizio = as.Date(c(
      "2023-01-01",
      "2023-01-01",
      "2023-03-31",
      "2023-01-01",
      "2023-02-01",
      "2023-03-31"
    )),
    fine = as.Date(c(
      "2023-03-31",
      "2023-02-15",
      "2023-05-31",
      "2023-03-31",
      "2023-03-31",
      "2023-03-31"
    )),
    prior = c(1, 0, 1, 0, 1, 1)
  )
  expect_fast_identical(dt)
  expect_fast_identical(dt[c(6, 2, 4, 1, 5, 3)], label = "shuffled rows")
})

test_that("vecshift_fast is identical on one-day and adjacent contracts", {
  dt <- data.table::data.table(
    id = 1:8,
    cf = c("A", "A", "A", "B", "B", "C", "C", "C"),
    inizio = as.Date(c(
      # A: one-day contracts on consecutive days
      "2023-01-01",
      "2023-01-02",
      "2023-01-03",
      # B: fine == next inizio
      "2023-01-01",
      "2023-01-31",
      # C: fine + 1 == next inizio, then a one-day gap
      "2023-01-01",
      "2023-02-01",
      "2023-03-02"
    )),
    fine = as.Date(c(
      "2023-01-01",
      "2023-01-02",
      "2023-01-03",
      "2023-01-31",
      "2023-02-28",
      "2023-01-31",
      "2023-02-28",
      "2023-03-31"
    )),
    prior = c(1, 1, 0, 1, 0, 0, 1, 1)
  )
  expect_fast_identical(dt)
  expect_fast_identical(dt[8:1], label = "reversed rows")
})

test_that("vecshift_fast is identical on duplicated contracts", {
  dt <- data.table::data.table(
    id = c(1L, 1L, 2L, 3L),
    cf = c("A", "A", "A", "B"),
    inizio = as.Date(c("2023-01-01", "2023-01-01", "2023-01-01", "2023-01-01")),
    fine = as.Date(c("2023-01-31", "2023-01-31", "2023-01-31", "2023-01-01")),
    prior = c(1, 1, 0, 1)
  )
  expect_fast_identical(dt)
})

# 7. Column types -----

test_that("vecshift_fast is identical with whole-valued numeric dates", {
  dt <- make_block_contracts(40L, seed = 11L)

  dt_double <- data.table::copy(dt)
  dt_double[, `:=`(inizio = as.numeric(inizio), fine = as.numeric(fine))]
  res <- expect_fast_identical(dt_double, label = "double dates")
  expect_type(res$fast$inizio, "double")
  expect_false(inherits(res$fast$inizio, "Date"))

  dt_integer <- data.table::copy(dt)
  dt_integer[, `:=`(
    inizio = as.integer(as.numeric(inizio)),
    fine = as.integer(as.numeric(fine))
  )]
  res <- expect_fast_identical(dt_integer, label = "integer dates")
  expect_type(res$fast$inizio, "integer")

  dt_negative <- data.table::copy(dt_double)
  dt_negative[, `:=`(inizio = inizio - 30000, fine = fine - 30000)]
  expect_fast_identical(dt_negative, label = "negative numeric dates")
})

test_that("vecshift_fast is identical with Date columns stored as integer", {
  dt <- make_block_contracts(40L, seed = 12L)
  dt[, `:=`(
    inizio = structure(as.integer(as.numeric(inizio)), class = "Date"),
    fine = structure(as.integer(as.numeric(fine)), class = "Date")
  )]
  expect_type(dt$inizio, "integer")
  expect_fast_identical(dt)
})

test_that("vecshift_fast is identical with double and character id", {
  dt <- make_block_contracts(40L, seed = 13L)

  dt_double <- data.table::copy(dt)
  dt_double[, id := as.numeric(id) + 0.5]
  res <- expect_fast_identical(dt_double, label = "double id")
  expect_type(res$fast$id, "double")

  dt_character <- data.table::copy(dt)
  dt_character[, id := paste0("C", id)]
  res <- expect_fast_identical(dt_character, label = "character id")
  expect_type(res$fast$id, "character")
})

test_that("vecshift_fast is identical with integer and double prior", {
  dt <- make_block_contracts(40L, seed = 14L)
  n <- nrow(dt)

  dt_integer <- data.table::copy(dt)
  dt_integer[, prior := rep_len(c(-5L, -1L, 0L, 1L, 2L, NA), n)]
  expect_type(dt_integer$prior, "integer")
  expect_fast_identical(dt_integer, label = "integer prior")

  dt_double <- data.table::copy(dt)
  dt_double[,
    prior := rep_len(c(-2.5, -1, 0, 0.5, 1, 3, NA, Inf, -Inf, NaN), n)
  ]
  expect_fast_identical(dt_double, label = "double prior")
})

test_that("vecshift_fast is identical with missing and empty person identifiers", {
  dt <- data.table::data.table(
    id = 1:7,
    cf = c("A", NA, "B", NA, "", "A", ""),
    inizio = as.Date("2023-01-01") + c(0L, 5L, 10L, 40L, 3L, 60L, 50L),
    fine = as.Date("2023-01-01") + c(30L, 20L, 15L, 45L, 9L, 90L, 80L),
    prior = c(1, 0, 1, 1, 0, 1, 1)
  )
  expect_fast_identical(dt)
  expect_fast_identical(dt[c(2, 4, 1, 3, 5, 6, 7)], label = "NA person first")
  expect_fast_identical(dt[c(1, 3, 5, 6, 7, 2, 4)], label = "NA person last")
})

test_that("vecshift_fast is identical when the input has extra columns", {
  dt <- make_block_contracts(30L, seed = 15L)
  dt[, `:=`(azienda = paste0("AZ", id), retribuzione = id * 10.5)]
  expect_fast_identical(dt)
})

# 8. Custom column names -----

test_that("vecshift_fast is identical with custom column names", {
  dt <- make_block_contracts(40L, seed = 21L)
  data.table::setnames(
    dt,
    c("id", "cf", "inizio", "fine", "prior"),
    c("contract_id", "person", "start_date", "end_date", "ft")
  )
  expect_fast_identical(
    dt,
    person_col = "person",
    start_col = "start_date",
    end_col = "end_date",
    id_col = "contract_id",
    type_col = "ft"
  )

  # Only some of the columns renamed
  dt_partial <- make_block_contracts(40L, seed = 22L)
  data.table::setnames(dt_partial, c("cf", "prior"), c("person", "ft"))
  expect_fast_identical(dt_partial, person_col = "person", type_col = "ft")
})

# 9. Empty input -----

test_that("vecshift_fast is identical on empty input", {
  res <- expect_fast_identical(generate_test_data("empty"), label = "helper")
  expect_s3_class(res$fast, "vecshift_result")
  expect_identical(nrow(res$fast), 0L)

  empty_date <- data.table::data.table(
    id = integer(0),
    cf = character(0),
    inizio = as.Date(character(0)),
    fine = as.Date(character(0)),
    prior = numeric(0)
  )
  expect_fast_identical(empty_date, label = "empty Date")

  empty_numeric <- data.table::data.table(
    id = character(0),
    cf = character(0),
    inizio = numeric(0),
    fine = numeric(0),
    prior = integer(0)
  )
  expect_fast_identical(empty_numeric, label = "empty numeric")

  empty_custom <- data.table::copy(empty_date)
  data.table::setnames(empty_custom, c("cf", "inizio"), c("person", "start"))
  expect_fast_identical(
    empty_custom,
    person_col = "person",
    start_col = "start",
    label = "empty custom names"
  )
})

# 10. Records with fine < inizio -----

test_that("vecshift_fast gives the same warning and output when fine < inizio", {
  dt <- data.table::data.table(
    id = 1:5,
    cf = c("A", "A", "A", "B", "B"),
    inizio = as.Date(c(
      "2023-01-01",
      "2023-06-01",
      "2023-03-01",
      "2023-05-10",
      "2023-01-01"
    )),
    fine = as.Date(c(
      "2023-03-31",
      "2023-05-01",
      "2023-02-01",
      "2023-05-01",
      "2023-12-31"
    )),
    prior = c(1, 0, 1, 1, 0)
  )
  expect_warning(vecshift_fast(dt), "fine < inizio")
  expect_fast_identical(dt)

  dt_numeric <- data.table::copy(dt)
  dt_numeric[, `:=`(inizio = as.numeric(inizio), fine = as.numeric(fine))]
  expect_fast_identical(dt_numeric, label = "numeric dates")
})

test_that("vecshift_fast is identical on random data with fine < inizio", {
  for (seed in 1:5) {
    dt <- make_dense_contracts(210L, seed = seed, inverted = TRUE)
    expect_true(any(dt$fine < dt$inizio))
    expect_fast_identical(dt, label = paste("inverted data, seed", seed))
  }
})

# 11. Delegated inputs -----

test_that("vecshift_fast is identical on inputs delegated to vecshift", {
  base <- make_block_contracts(30L, seed = 31L)

  dt_na_start <- data.table::copy(base)
  dt_na_start[3L, inizio := NA]
  expect_fast_identical(dt_na_start, label = "NA in inizio")

  dt_na_end <- data.table::copy(base)
  dt_na_end[c(1L, nrow(dt_na_end)), fine := NA]
  expect_fast_identical(dt_na_end, label = "NA in fine")

  dt_fraction <- data.table::copy(base)
  dt_fraction[, `:=`(
    inizio = as.numeric(inizio) + 0.25,
    fine = as.numeric(fine) + 0.75
  )]
  expect_fast_identical(dt_fraction, label = "fractional numeric dates")

  dt_fraction_date <- data.table::copy(base)
  dt_fraction_date[, fine := fine + 0.5]
  expect_fast_identical(dt_fraction_date, label = "fractional Date")

  dt_idate <- data.table::copy(base)
  dt_idate[, `:=`(
    inizio = data.table::as.IDate(inizio),
    fine = data.table::as.IDate(fine)
  )]
  expect_fast_identical(dt_idate, label = "IDate")

  dt_mixed <- data.table::copy(base)
  dt_mixed[, fine := as.numeric(fine)]
  expect_fast_identical(dt_mixed, label = "Date start, numeric end")

  # A factor id is valid for vecshift() only when contracts never leave a
  # person without an active contract, not even between adjacent contracts
  # (the id of those segments is set to 0, which is not a factor level).
  dt_factor_id <- data.table::data.table(
    id = factor(c("C1", "C2", "C3")),
    cf = c("A", "A", "B"),
    inizio = as.Date(c("2023-01-01", "2023-01-15", "2023-01-01")),
    fine = as.Date(c("2023-01-31", "2023-03-31", "2023-06-30")),
    prior = c(1, 0, 1)
  )
  res <- expect_fast_identical(dt_factor_id, label = "factor id")
  expect_s3_class(res$fast$id, "factor")

  dt_huge <- data.table::copy(base)
  dt_huge[, `:=`(inizio = as.numeric(inizio), fine = as.numeric(fine))]
  dt_huge[1L, fine := 3e9]
  expect_fast_identical(dt_huge, label = "numeric date beyond integer range")
})

test_that("vecshift_fast fails like vecshift on inputs vecshift rejects", {
  expect_same_error <- function(dt, label) {
    error_slow <- tryCatch(vecshift(dt), error = conditionMessage)
    error_fast <- tryCatch(vecshift_fast(dt), error = conditionMessage)
    expect_type(error_slow, "character")
    expect_identical(error_fast, error_slow, label = label)
  }
  base <- data.table::data.table(
    id = 1:3,
    cf = c("A", "A", "B"),
    inizio = as.Date(c("2023-01-01", "2023-06-01", "2023-01-01")),
    fine = as.Date(c("2023-01-31", "2023-06-30", "2023-03-31")),
    prior = c(1, 0, 1)
  )

  # Factor id with an unemployment segment: 0 is not a factor level
  dt_factor_id <- data.table::copy(base)
  dt_factor_id[, id := factor(paste0("C", id))]
  expect_same_error(dt_factor_id, "factor id")

  # Person identifier of a type other than character
  dt_factor_cf <- data.table::copy(base)
  dt_factor_cf[, cf := factor(cf)]
  expect_same_error(dt_factor_cf, "factor cf")

  dt_integer_cf <- data.table::copy(base)
  dt_integer_cf[, cf := c(1L, 1L, 2L)]
  expect_same_error(dt_integer_cf, "integer cf")
})

test_that("delegated inputs with custom column names stay identical", {
  dt <- make_block_contracts(20L, seed = 32L)
  dt[2L, fine := NA]
  data.table::setnames(dt, c("cf", "fine"), c("person", "end_date"))
  expect_fast_identical(dt, person_col = "person", end_col = "end_date")
})

# 12. Input is not mutated -----

test_that("vecshift_fast does not mutate the input", {
  dt <- make_block_contracts(40L, seed = 41L)
  before <- data.table::copy(dt)
  vecshift_fast(dt)
  expect_identical(dt, before)

  # Delegated path
  dt_na <- data.table::copy(dt)
  dt_na[1L, inizio := NA]
  before_na <- data.table::copy(dt_na)
  vecshift_fast(dt_na)
  expect_identical(dt_na, before_na)

  # Custom column names
  dt_custom <- data.table::copy(dt)
  data.table::setnames(dt_custom, c("cf", "id"), c("person", "contract"))
  before_custom <- data.table::copy(dt_custom)
  vecshift_fast(dt_custom, person_col = "person", id_col = "contract")
  expect_identical(dt_custom, before_custom)
})

test_that("vecshift_fast does not mutate a keyed or indexed input", {
  dt_keyed <- make_block_contracts(40L, seed = 42L)
  data.table::setkeyv(dt_keyed, c("cf", "inizio"))
  before_keyed <- data.table::copy(dt_keyed)
  expect_fast_identical(dt_keyed, label = "keyed input")
  expect_identical(dt_keyed, before_keyed)
  expect_identical(data.table::key(dt_keyed), c("cf", "inizio"))

  dt_indexed <- make_block_contracts(40L, seed = 43L)
  data.table::setindexv(dt_indexed, "cf")
  data.table::setindexv(dt_indexed, c("cf", "fine"))
  before_indexed <- data.table::copy(dt_indexed)
  expect_fast_identical(dt_indexed, label = "indexed input")
  expect_identical(dt_indexed, before_indexed)
  expect_identical(data.table::indices(dt_indexed), c("cf", "cf__fine"))

  dt_keyed_custom <- make_block_contracts(40L, seed = 44L)
  data.table::setnames(dt_keyed_custom, "cf", "person")
  data.table::setkeyv(dt_keyed_custom, "person")
  before_keyed_custom <- data.table::copy(dt_keyed_custom)
  expect_fast_identical(
    dt_keyed_custom,
    person_col = "person",
    label = "keyed input, custom names"
  )
  expect_identical(dt_keyed_custom, before_keyed_custom)
})

# 13. Duration invariant against vecshift -----

test_that("per-person total duration is the same as in vecshift", {
  inputs <- list(
    blocks = make_block_contracts(250L, seed = 51L),
    dense = make_dense_contracts(220L, seed = 52L),
    numeric_dates = make_block_contracts(60L, seed = 53L)[, `:=`(
      inizio = as.numeric(inizio),
      fine = as.numeric(fine)
    )]
  )
  for (name in names(inputs)) {
    dt <- inputs[[name]]
    total_slow <- vecshift(dt)[,
      list(durata = sum(durata), segments = .N),
      by = cf
    ]
    total_fast <- vecshift_fast(dt)[,
      list(durata = sum(durata), segments = .N),
      by = cf
    ]
    # Durations are whole days in both implementations: the totals are
    # compared exactly, including type, units and person order.
    expect_identical(total_fast, total_slow, label = paste("totals:", name))
    expect_identical(total_fast$cf, unique(dt$cf))
  }
})

# 14. Downstream functions -----

test_that("vecshift_fast result works with classify_employment_status", {
  test_data <- generate_test_data("overlapping_employment")
  result_fast <- vecshift_fast(test_data)
  result_classified <- classify_employment_status(result_fast)

  expect_s3_class(result_classified, "data.table")
  expect_true("stato" %in% names(result_classified))
  expect_gt(nrow(result_classified), 0)
  expect_identical(
    result_classified$stato,
    classify_employment_status(vecshift(test_data))$stato
  )
})

test_that("vecshift_fast result works with merge_consecutive_employment", {
  test_data <- generate_test_data("overlapping_employment")
  result_fast <- vecshift_fast(test_data)
  result_merged <- merge_consecutive_employment(result_fast)

  expect_s3_class(result_merged, "data.table")
  expect_gt(nrow(result_merged), 0)
})
