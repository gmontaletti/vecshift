#' Fast Event-Based Temporal Transformation
#'
#' @description
#' A faster implementation of [vecshift()]. It applies the same event-based
#' logic and returns the same result (values, column types, column order and
#' row order), but it runs the computation on integer vectors and builds the
#' output table only once. [vecshift()] remains the reference implementation.
#'
#' @details
#' The date logic is the one documented in [vecshift()]: contracts include both
#' their start and end dates, each contract generates a start event (+1) and an
#' end event (-1), the running sum of the events gives the number of active
#' contracts (`arco`), and unemployment segments (`arco == 0`) are shifted to
#' `inizio + 1` and `fine - 1`.
#'
#' The implementation differs from [vecshift()] in how these steps are carried
#' out:
#' \enumerate{
#'   \item The person identifier is mapped to an integer key in one pass with
#'     `chmatch(cf, cf)` (the row of the first occurrence of each person, which
#'     sorts persons by first appearance as in [vecshift()]). Whole-valued
#'     dates are converted to integers.
#'   \item The `2n` events (all starts followed by all ends) are not stacked
#'     in a table with their attributes. A single permutation is computed with
#'     a stable radix ordering on the two integer keys (person, date).
#'     Stability keeps start events before end events on equal dates, as in
#'     [vecshift()]. The ordering uses data.table when at least four threads
#'     are available and the base radix sort otherwise; both return the same
#'     permutation.
#'   \item `arco`, `over_id` (a global counter of employment spells), the
#'     unemployment adjustment and the segment duration are computed as
#'     integer vector operations along that permutation. The segments that
#'     would cross from one person to the next are located from the number of
#'     contracts of each person, without comparing person identifiers.
#'   \item The segments to keep (positive duration, not crossing persons) are
#'     identified as one index vector and the output table is built once.
#'     `id` and `prior` are read from the input through that index, and `cf`
#'     is expanded by run length, so the character column is never sorted or
#'     gathered row by row.
#' }
#'
#' Inputs outside the scope of the vector implementation are passed to
#' [vecshift()] unchanged, so the result is the same but no speed-up is
#' obtained. This applies to: missing values in the date columns; dates with
#' fractional values or outside the integer range; date columns of a class
#' other than `Date` or plain numeric (for example `IDate`), or of two
#' different types; and `id`, `cf` or `prior` columns of a type other than
#' the usual ones (for example a factor `id`).
#'
#' @inheritParams vecshift
#'
#' @return A `vecshift_result` object (an S3 wrapper around a data.table) with
#'   the same columns, types and row order as the result of [vecshift()] on the
#'   same input.
#'
#' @note
#' Use [vecshift()] as the reference implementation and [vecshift_fast()] when
#' processing time matters. The two results differ only in the `generated_at`
#' element of the `vecshift_metadata` attribute.
#'
#' @seealso [vecshift()], [classify_employment_status()]
#'
#' @export
#' @importFrom data.table chmatch setDT shift
#'
#' @examples
#' library(data.table)
#' dt <- data.table(
#'   id = 1:3,
#'   cf = c("ABC123", "ABC123", "DEF456"),
#'   inizio = as.Date(c("2023-01-01", "2023-06-01", "2023-02-01")),
#'   fine = as.Date(c("2023-05-31", "2023-12-31", "2023-11-30")),
#'   prior = c(1, 0, 1)
#' )
#'
#' result <- vecshift_fast(dt)
#' print(result)
#'
#' # Same segments as the reference implementation
#' all.equal(
#'   as.data.frame(result),
#'   as.data.frame(vecshift(dt)),
#'   check.attributes = FALSE
#' )
vecshift_fast <- function(
  dt,
  person_col = "cf",
  start_col = "inizio",
  end_col = "fine",
  id_col = "id",
  type_col = "prior",
  granularity = "day"
) {
  # 1. Input validation (same checks and messages as vecshift) -----
  if (!inherits(dt, "data.table")) {
    stop(
      "Input 'dt' must be a data.table object. Use as.data.table() to convert."
    )
  }

  if (!is.character(granularity) || length(granularity) != 1L) {
    stop("'granularity' must be a single character string.")
  }
  if (!granularity %in% c("day", "month", "hour")) {
    stop(
      "Invalid 'granularity': '",
      granularity,
      "'. Must be one of: 'day', 'month', 'hour'."
    )
  }
  if (granularity == "month") {
    stop(
      "granularity = 'month' is not yet implemented. ",
      "The parameter is reserved for a future release; use 'day' for now."
    )
  }
  if (granularity == "hour") {
    stop(
      "granularity = 'hour' is not yet implemented. ",
      "The parameter is reserved for a future release; use 'day' for now."
    )
  }

  # 2. Column name resolution -----
  # A renamed copy is used so that the caller's data.table is never mutated.
  canonical <- c(
    cf = person_col,
    inizio = start_col,
    fine = end_col,
    id = id_col,
    prior = type_col
  )
  needs_rename <- canonical != names(canonical)
  if (any(needs_rename)) {
    missing_user_cols <- setdiff(canonical, names(dt))
    if (length(missing_user_cols) > 0L) {
      stop(
        "Missing required columns: ",
        paste(missing_user_cols, collapse = ", "),
        ". vecshift_fast() requires columns identified by ",
        "person_col, start_col, end_col, id_col, type_col."
      )
    }
    dt <- data.table::copy(dt)
    data.table::setnames(
      dt,
      old = unname(canonical[needs_rename]),
      new = names(canonical)[needs_rename]
    )
  }

  required_cols <- c("id", "cf", "inizio", "fine", "prior")
  missing_cols <- setdiff(required_cols, names(dt))
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", "),
      ". vecshift_fast() requires: id, cf, inizio, fine, prior. ",
      "Use the person_col / start_col / end_col / id_col / type_col ",
      "parameters to map alternative column names."
    )
  }

  # 3. Column type validation -----
  if (!is.numeric(dt$inizio) && !inherits(dt$inizio, "Date")) {
    stop(
      "Column 'inizio' must be Date or numeric, got: ",
      class(dt$inizio)[1],
      ". Use as.Date() to convert."
    )
  }
  if (!is.numeric(dt$fine) && !inherits(dt$fine, "Date")) {
    stop(
      "Column 'fine' must be Date or numeric, got: ",
      class(dt$fine)[1],
      ". Use as.Date() to convert."
    )
  }
  if (!is.numeric(dt$prior)) {
    stop(
      "Column 'prior' must be numeric, got: ",
      class(dt$prior)[1],
      ". Use as.numeric() to convert."
    )
  }

  n <- nrow(dt)

  # 4. Scope of the vector implementation -----
  # Inputs outside the supported types are delegated to vecshift(), which
  # also emits the consistency warning, so the result stays the same.
  keys <- if (n > 0L) vecshift_fast_keys(dt) else NULL
  if (n > 0L && is.null(keys)) {
    return(vecshift(dt, granularity = granularity))
  }

  # 5. Logical consistency check -----
  if (n > 0L && any(keys$fine < keys$inizio)) {
    warning(
      "Some records have fine < inizio. These may produce unexpected results."
    )
  }

  # 6. Early return for empty input -----
  if (n == 0L) {
    empty <- data.table::data.table(
      cf = character(0),
      inizio = dt$inizio[0],
      fine = dt$fine[0],
      arco = integer(0),
      prior = numeric(0),
      id = integer(0),
      durata = numeric(0),
      over_id = integer(0)
    )
    return(new_vecshift_result(
      empty,
      metadata = list(
        granularity = granularity,
        vecshift_version = utils::packageVersion("vecshift"),
        generated_at = Sys.time()
      )
    ))
  }

  # 7. Integer person key -----
  # chmatch(cf, cf) returns the row of the first occurrence of each person:
  # an integer key that sorts persons by first appearance, like the
  # chmatch(cf, unique(cf)) key of vecshift(), in a single pass.
  cf <- dt$cf
  person <- chmatch(cf, cf)

  # 8. Single permutation of the 2n events -----
  # Events are laid out as all starts (input order) followed by all ends.
  # The ordering is stable, so on equal person and date the starts come
  # first, as with setorder() on the stacked table used by vecshift().
  n_ev <- 2L * n
  dates <- c(keys$inizio, keys$fine)
  ord <- vecshift_fast_order(c(person, person), dates)
  date_sorted <- dates[ord]
  is_start <- ord <= n

  # 9. Segment scan on vectors (segment i runs from event i to event i + 1) -----
  arco <- cumsum(2L * is_start - 1L)
  # A spell starts where the count rises from 0 to 1. The counter is global,
  # as in vecshift().
  spell_start <- is_start & arco == 1L
  unemployed <- arco == 0L
  gap <- shift(date_sorted, 1L, type = "lead", fill = 0L) - date_sorted
  # Same value as 1 + fine - inizio + first_in_over in vecshift(), after the
  # unemployment adjustment (inizio + 1, fine - 1).
  durata <- gap + (spell_start - unemployed)

  # 10. Person boundaries and rows to keep -----
  # The sorted events form one block per person, of known size, so the last
  # event of each person (the segment that would cross to the next person)
  # is located without sorting or comparing the person key.
  n_contracts <- tabulate(person, nbins = n)
  first_row <- which(n_contracts > 0L)
  block_end <- cumsum(2L * n_contracts[first_row])
  durata[block_end] <- 0L
  n_candidates <- n_ev - length(block_end)
  if (anyNA(cf)) {
    # vecshift() drops every segment of a missing person identifier.
    na_block <- match(chmatch(NA_character_, cf), first_row)
    na_rows <- seq.int(
      to = block_end[na_block],
      length.out = 2L * n_contracts[first_row[na_block]]
    )
    durata[na_rows] <- 0L
    n_candidates <- n_candidates - length(na_rows) + 1L
  }
  kept <- durata > 0L
  keep <- which(kept)
  rows_per_person <- diff(c(0L, cumsum(kept)[block_end]))

  # 11. Single materialisation of the output -----
  unemployed <- unemployed[keep]
  event <- ord[keep]
  from_end <- event > n
  src <- event - n * from_end

  id <- dt$id[src]
  id[unemployed] <- if (is.character(id)) "0" else 0L
  prior <- keys$prior[src]
  prior[from_end] <- 0
  over_id <- cumsum(spell_start)[keep]
  over_id[unemployed] <- 0L
  inizio <- date_sorted[keep]
  fine <- inizio + gap[keep] - unemployed
  inizio <- inizio + unemployed
  durata <- as.numeric(durata[keep])
  if (keys$restore_double) {
    inizio <- as.numeric(inizio)
    fine <- as.numeric(fine)
  }
  if (keys$is_date) {
    data.table::setattr(inizio, "class", "Date")
    data.table::setattr(fine, "class", "Date")
    data.table::setattr(durata, "units", "days")
    data.table::setattr(durata, "class", "difftime")
  }

  result <- setDT(list(
    id = id,
    # Rows are grouped by person, so cf is expanded by run length instead
    # of being gathered row by row.
    cf = rep.int(cf[first_row], rows_per_person),
    prior = prior,
    arco = as.numeric(arco[keep]),
    fine = fine,
    inizio = inizio,
    over_id = over_id,
    durata = durata
  ))

  # 12. Secondary index parity with vecshift -----
  # In vecshift() the `arco == 0` subset creates a data.table auto-index on
  # `arco`, which survives the final filter only when that filter is a
  # length-one TRUE (one candidate segment, kept). The same attribute is set
  # here under the same data.table options.
  if (
    length(keep) == 1L &&
      n_candidates == 1L &&
      isTRUE(getOption("datatable.optimize") >= 3L) &&
      isTRUE(getOption("datatable.use.index")) &&
      isTRUE(getOption("datatable.auto.index"))
  ) {
    # One row is always sorted: the auto-index is an empty order vector.
    index <- integer(0)
    data.table::setattr(index, "__arco", integer(0))
    data.table::setattr(result, "index", index)
  }

  new_vecshift_result(
    result,
    metadata = list(
      granularity = granularity,
      vecshift_version = utils::packageVersion("vecshift"),
      generated_at = Sys.time()
    )
  )
}

#' Prepare sort keys for vecshift_fast
#'
#' Checks whether the input falls within the scope of the vector
#' implementation and, if so, returns the date keys and the normalised
#' employment type.
#'
#' @param dt A data.table with the canonical columns `id`, `cf`, `inizio`,
#'   `fine`, `prior`, already validated.
#'
#' @return `NULL` when the input must be delegated to [vecshift()]. Otherwise
#'   a list with `inizio` and `fine` (integer date keys), `prior` (double, 0
#'   for part-time and 1 for full-time), `is_date` (dates are of class `Date`)
#'   and `restore_double` (dates were stored as double and must be returned as
#'   double).
#' @keywords internal
#' @noRd
vecshift_fast_keys <- function(dt) {
  inizio <- dt$inizio
  fine <- dt$fine
  id <- dt$id
  prior <- dt$prior

  # 1. Column types -----
  plain_or_date <- function(x) {
    a <- attributes(x)
    is.null(a) || (identical(names(a), "class") && identical(a$class, "Date"))
  }
  supported <- is.character(dt$cf) &&
    !is.object(dt$cf) &&
    is.null(attributes(id)) &&
    typeof(id) %in% c("integer", "double", "character") &&
    !is.object(prior) &&
    typeof(prior) %in% c("integer", "double") &&
    typeof(inizio) %in% c("integer", "double") &&
    typeof(inizio) == typeof(fine) &&
    plain_or_date(inizio) &&
    plain_or_date(fine) &&
    identical(class(inizio), class(fine))
  if (!supported) {
    return(NULL)
  }

  # 2. Date keys -----
  is_date <- inherits(inizio, "Date")
  inizio <- unclass(inizio)
  fine <- unclass(fine)
  if (anyNA(inizio) || anyNA(fine)) {
    return(NULL)
  }
  restore_double <- is.double(inizio)
  if (restore_double) {
    # Out-of-range values become NA (with a warning) and are delegated.
    inizio_int <- suppressWarnings(as.integer(inizio))
    fine_int <- suppressWarnings(as.integer(fine))
    whole <- !anyNA(inizio_int) &&
      !anyNA(fine_int) &&
      all(inizio_int == inizio) &&
      all(fine_int == fine)
    if (!whole) {
      return(NULL)
    }
    inizio <- inizio_int
    fine <- fine_int
  }

  # 3. Employment type: 0 for part-time (prior <= 0), 1 otherwise -----
  part_time <- prior <= 0
  part_time[is.na(part_time)] <- FALSE

  list(
    inizio = inizio,
    fine = fine,
    prior = as.numeric(!part_time),
    is_date = is_date,
    restore_double = restore_double
  )
}

#' Stable ordering permutation on two integer keys
#'
#' Both branches return the same permutation. The data.table ordering is
#' multi-threaded and is faster than the single-threaded base radix sort from
#' about four threads upwards; below that the base sort is faster (measured
#' on 100k to 5M contracts).
#'
#' @param person Integer person key of the events.
#' @param date Integer date key of the events.
#'
#' @return The integer permutation that sorts the events by person and date,
#'   keeping the original order on ties.
#' @keywords internal
#' @noRd
vecshift_fast_order <- function(person, date) {
  if (data.table::getDTthreads() >= 4L) {
    events <- setDT(list(person = person, date = date))
    events[order(person, date), which = TRUE]
  } else {
    order(person, date, method = "radix")
  }
}
