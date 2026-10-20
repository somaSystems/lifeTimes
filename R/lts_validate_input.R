#' Validate user input to lifeTimes
#'
#' Internal. Called by `lts_input()`. Stops with an informative error for input
#' that the pipeline would otherwise mis-handle silently or fail on cryptically.
#'
#' @param .lts_variables list produced inside `lts_input()`
#' @return `.lts_variables`, invisibly, if all checks pass
#' @keywords internal
#' @noRd
lts_validate_input <- function(.lts_variables) {

  d <- .lts_variables$lts_data
  time_col <- .lts_variables$lts_time
  id_col <- .lts_variables$lts_uniqueID_colname
  cats <- .lts_variables$lts_compare_by
  measured <- isTRUE(.lts_variables$lts_plot_measured_variables)
  pairs <- .lts_variables$lts_pariedComparisons

  stop_lts <- function(...) stop(paste0(...), call. = FALSE)
  first_few <- function(x, n = 5) {
    x <- unique(as.character(x))
    paste0(paste(utils::head(x, n), collapse = ", "), if (length(x) > n) ", ..." else "")
  }

  # --- arguments that must be single column names --------------------------
  for (arg in c("lts_time", "lts_uniqueID_colname")) {
    v <- .lts_variables[[arg]]
    if (!is.character(v) || length(v) != 1) {
      stop_lts("`", sub("^lts_", ".", arg), "` must be a single column name.")
    }
  }

  # --- variable pairs -------------------------------------------------------
  if (is.list(pairs) && length(pairs) == 2 &&
      all(vapply(pairs, function(v) is.character(v) && length(v) == 1, logical(1)))) {
    stop_lts("`.pairedComparisons` looks like a single pair. Wrap it in a list: ",
             "list(pair_1 = list(y = \"", pairs[[1]], "\", x = \"", pairs[[2]], "\")).")
  }
  if (!is.list(pairs) || length(pairs) == 0) {
    stop_lts("`.pairedComparisons` must be a non-empty list of pairs, e.g. ",
             "list(pair_1 = list(y = \"a\", x = \"b\")). See `lts_pairsMaker()`.")
  }
  for (i in seq_along(pairs)) {
    p <- pairs[[i]]
    if (length(p) != 2 || !all(vapply(p, function(v) is.character(v) && length(v) == 1, logical(1)))) {
      stop_lts("Pair ", i, " must contain exactly two column names.")
    }
    nm <- names(p)
    if (!is.null(nm) && any(nzchar(nm)) && !setequal(nm, c("x", "y"))) {
      stop_lts("Pair ", i, " has names ", paste(nm, collapse = ", "),
               ". Pairs must be unnamed (first = y, second = x) or named exactly `y` and `x`.")
    }
    if (identical(p[[1]], p[[2]])) {
      stop_lts("Pair ", i, " compares `", p[[1]], "` with itself.")
    }
  }
  pair_vars <- unique(unlist(pairs, use.names = FALSE))

  # --- categorical variables: the plotting design supports two "facets" -----
  if (measured && length(cats) != 1) {
    stop_lts("With `.plot_measured_variables = TRUE`, give exactly one categorical variable ",
             "(the variable pairs form the second dimension). Got ", length(cats), ".")
  }
  if (!measured && length(cats) != 2) {
    stop_lts("With `.plot_measured_variables = FALSE`, give exactly two categorical variables. Got ",
             length(cats), ". With one categorical variable, set `.plot_measured_variables = TRUE`.")
  }
  if (!measured && length(pairs) > 1) {
    stop_lts("With two categorical variables only one variable pair is supported ",
             "(", length(pairs), " were given). Summaries and plots would otherwise pool ",
             "different pairs together. Use one categorical variable with ",
             "`.plot_measured_variables = TRUE`, or call `lts_in()` once per pair.")
  }

  ts <- .lts_variables$lts_timeStep
  if (!is.null(ts) && !(is.numeric(ts) && length(ts) == 1 && is.finite(ts) && ts > 0)) {
    stop_lts("`.timeStep` must be NULL or a single positive number.")
  }
  overlap <- intersect(.lts_variables$lts_metaData, c(id_col, cats))
  if (length(overlap) > 0) {
    stop_lts("`.metaData` must not include the ID or categorical columns (", paste(overlap, collapse = ", "),
             "); they are added to the output already.")
  }

  # --- columns exist and have usable types ---------------------------------
  needed <- unique(c(time_col, id_col, cats, pair_vars, .lts_variables$lts_metaData))
  missing_cols <- setdiff(needed, names(d))
  if (length(missing_cols) > 0) {
    stop_lts("Column(s) not found in `.tsData`: ", first_few(missing_cols, 20), ".")
  }
  tcol <- d[[time_col]]
  if (!(is.numeric(tcol) || inherits(tcol, c("Date", "POSIXt", "difftime")))) {
    stop_lts("Time column `", time_col, "` must be numeric, Date, POSIXct or difftime ",
             "so that series can be ordered in time.")
  }
  if (anyNA(tcol)) {
    stop_lts("Time column `", time_col, "` contains NA values.")
  }
  if (any(!is.finite(as.numeric(tcol)))) {
    stop_lts("Time column `", time_col, "` contains non-finite values (Inf).")
  }
  non_numeric <- pair_vars[!vapply(d[pair_vars], function(v) is.numeric(v) || is.logical(v), logical(1))]
  if (length(non_numeric) > 0) {
    stop_lts("Measured variable(s) must be numeric: ", first_few(non_numeric, 20), ".")
  }
  if (anyNA(d[[id_col]])) {
    stop_lts("Unique ID column `", id_col, "` contains NA values.")
  }

  for (cc in cats) {
    if (any(as.character(d[[cc]]) %in% "", na.rm = TRUE)) {
      stop_lts("Categorical variable `", cc, "` has empty-string values; give them a name.")
    }
  }

  # --- each unit belongs to exactly one combination of categories -----------
  combos <- unique(d[, c(id_col, cats), drop = FALSE])
  dup_ids <- combos[[id_col]][duplicated(combos[[id_col]])]
  if (length(dup_ids) > 0) {
    stop_lts("Unique ID(s) appear under more than one combination of ",
             paste0("`", cats, "`", collapse = " / "), ": ", first_few(dup_ids), ". ",
             "IDs must be unique across the whole dataset (e.g. if track IDs restart per ",
             "condition, paste the condition into the ID).")
  }

  # --- metadata must describe the unit, not the time point -----------------
  meta <- setdiff(.lts_variables$lts_metaData, c(id_col, cats))
  if (length(meta) > 0) {
    meta_combos <- unique(d[, c(id_col, meta), drop = FALSE])
    varying <- meta_combos[[id_col]][duplicated(meta_combos[[id_col]])]
    if (length(varying) > 0) {
      stop_lts("`.metaData` columns must be constant within each unit (they are joined to every CCF ",
               "row of the unit); they vary for: ", first_few(varying), ".")
    }
  }

  # --- at most one observation per unit per time point ----------------------
  dup_obs <- duplicated(d[, c(id_col, time_col), drop = FALSE])
  if (any(dup_obs)) {
    stop_lts("Unit(s) have more than one row at the same time point: ",
             first_few(d[[id_col]][dup_obs]), ".")
  }

  invisible(.lts_variables)
}
