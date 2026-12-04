#' Fast Event-Based Temporal Transformation (Per-Person Processing)
#'
#' @description
#' An optimised variant of [vecshift()] that processes events per-person instead of
#' globally.  By eliminating cross-person boundary events it avoids creating and
#' discarding roughly half of the intermediate rows, removes the global sort, and
#' simplifies the `over_id` computation.  The output is identical to [vecshift()]
#' for the same input.
#'
#' @details
#' The function implements precise date logic for temporal processing:
#' \itemize{
#'   \item Employment contracts are inclusive of both start and end dates
#'   \item A person works ON both inizio and fine dates
#'   \item End events are created at fine date
#'   \item Unemployment periods are identified (arco=0) and adjusted: inizio+1 and fine-1
#'   \item This ensures correct temporal boundaries for all segments
#' }
#'
#' The algorithm is identical to [vecshift()] but splits the input per-person
#' before event creation, which avoids cross-person boundary artefacts entirely.
#'
#' @inheritParams vecshift
#'
#' @return A `vecshift_result` object (an S3 wrapper around a data.table) with
#'   the same columns as [vecshift()].
#'
#' @note
#' This function is a performance optimisation of [vecshift()].  Both functions
#' produce identical output for the same input.  Use [vecshift()] when you need
#' the canonical reference implementation; use [vecshift_fast()] when processing
#' large datasets and performance is critical.
#'
#' @export
#' @importFrom data.table data.table setorder rbindlist fcase shift chmatch fifelse
#'
#' @examples
#' \dontrun{
#' library(data.table)
#' dt <- data.table(
#'   id = 1:3,
#'   cf = c("ABC123", "ABC123", "DEF456"),
#'   inizio = as.Date(c("2023-01-01", "2023-06-01", "2023-02-01")),
#'   fine = as.Date(c("2023-05-31", "2023-12-31", "2023-11-30")),
#'   prior = c(1, 0, 1)
#' )
#'
#' # Fast variant (identical output to vecshift)
#' result <- vecshift_fast(dt)
#' print(result)
#' }
vecshift_fast <- function(
  dt,
  person_col = "cf",
  start_col = "inizio",
  end_col = "fine",
  id_col = "id",
  type_col = "prior",
  granularity = "day"
) {
  # ---- Input validation (identical to vecshift) ----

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

  # Resolve user-supplied column names against canonical Italian names -----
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

  # Check for required columns (canonical names) -----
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

  # Validate column types -----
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

  # Check for logical consistency -----
  if (any(dt$fine < dt$inizio, na.rm = TRUE)) {
    warning(
      "Some records have fine < inizio. These may produce unexpected results."
    )
  }

  # Early return for empty input -----
  if (nrow(dt) == 0L) {
    empty <- data.table::data.table(
      id = integer(0),
      cf = character(0),
      prior = numeric(0),
      arco = numeric(0),
      fine = dt$fine[0],
      inizio = dt$inizio[0],
      over_id = integer(0),
      durata = numeric(0)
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

  # ---- Optimised per-person pipeline ----

  # 1. Split by person and process each group independently -----
  segments <- lapply(
    split(seq_len(nrow(dt)), dt$cf),
    function(rows) {
      person_dt <- dt[rows]

      # 2. Create start/end events for this person only -----
      events <- rbindlist(list(
        person_dt[, .(
          id,
          cf,
          cf_int = chmatch(cf, unique(cf)),
          cdata = inizio,
          value = 1L,
          prior
        )],
        person_dt[, .(
          id,
          cf,
          cf_int = chmatch(cf, unique(cf)),
          cdata = fine,
          value = -1L,
          prior = 0L
        )]
      ))

      # 3. Sort on integer key (radix O(n)) -----
      setorder(events, cf_int, cdata)
      events[, cf_int := NULL]

      # 4. Cumulative overlap count and prior normalisation -----
      events[, arco := as.numeric(cumsum(value))]
      events[, prior := as.numeric(fcase(prior <= 0L, 0L, default = 1L))]

      # 5. Create segments using shift -----
      events[, `:=`(
        fine = shift(cdata, 1L, type = "lead"),
        inizio = cdata,
        prior_seg = prior
      )]
      events <- events[!is.na(fine)]

      # 6. Unemployment adjustments -----
      events[arco == 0L, `:=`(id = 0L, inizio = inizio + 1L, fine = fine - 1L)]

      # 7. Duration and first-in-over adjustment -----
      events[, durata := as.difftime(1L + as.numeric(fine - inizio), units = "days")]

      # first_in_over: 0 for first row of person, -1 when employment follows
      # employment (same arco > 0), 0 otherwise — matches vecshift() fcase logic
      events[, first_in_over := fifelse(
        .I == 1L,
        yes = 0L,
        no = fifelse(
          arco > 0L & shift(arco, 1L, type = "lag") > 0L,
          yes = -1L,
          no = 0L
        )
      )]
      events[, durata := durata + first_in_over]

      # 8. Cleanup intermediate columns (keep first_in_over for global step) -----
      events[, c("cdata", "value", "prior") := NULL]
      setnames(events, "prior_seg", "prior")

      # Ensure canonical column order (over_id computed globally after rbindlist)
      setcolorder(
        events,
        c("id", "cf", "prior", "arco", "fine", "inizio", "durata", "first_in_over")
      )
      events
    }
  )

  result <- rbindlist(segments)

  # Sort final result by person and start date -----
  setorder(result, cf, inizio)

  # Global consolidation over_id (identical logic to vecshift) -----
  # The shift-lag zeros out the first TRUE in each run of TRUEs, so cumsum
  # assigns the same over_id to all rows in a run. The lag must be per-person
  # (by = cf) to avoid incorrectly zeroing out the first segment of the next
  # person at rbindlist boundaries. The cumsum remains global so over_id
  # values are unique across all persons.
  result[, over_id := as.integer(arco > 0L)]
  result[, shift_lag := shift(over_id, type = "lag"), by = cf]
  result[shift_lag == 1L, over_id := 0L]
  result[, shift_lag := NULL]
  result[, over_id := cumsum(over_id)]
  result[arco == 0L, over_id := 0L]

  # Duration filter: remove zero-duration rows (unemployment periods where
  # fine < inizio after the unemployment adjustment) — matches vecshift()
  # step 9 (line 303 of R/vecshift.R).
  result <- result[durata > 0]

  # Cleanup
  result[, first_in_over := NULL]

  # Ensure canonical column order
  setcolorder(
    result,
    c("id", "cf", "prior", "arco", "fine", "inizio", "over_id", "durata")
  )

  new_vecshift_result(
    result,
    metadata = list(
      granularity = granularity,
      vecshift_version = utils::packageVersion("vecshift"),
      generated_at = Sys.time()
    )
  )
}
