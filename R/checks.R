# Input checks and pair parsing (SPEC section 1)

#' Parse `pairs` into a data frame of (y, x) column names
#' @noRd
lt_parse_pairs <- function(pairs, data) {
  if (missing(pairs) || is.null(pairs)) {
    stop("`pairs` is required: a formula `y ~ x`, a string \"y ~ x\", or a list of these.", call. = FALSE)
  }
  is_old <- function(p) is.list(p) && !inherits(p, "formula") && setequal(names(p), c("x", "y"))
  if (is_old(pairs) || (is.list(pairs) && length(pairs) && all(vapply(pairs, is_old, logical(1))))) {
    stop("`pairs` looks like the 0.1 form list(x = ..., y = ...). Write formulas instead: `y ~ x` ",
         "(x leads y at positive lags).", call. = FALSE)
  }
  if (inherits(pairs, "formula") || is.character(pairs)) {
    pairs <- if (is.character(pairs) && length(pairs) > 1) as.list(pairs) else list(pairs)
  }
  if (!is.list(pairs) || length(pairs) == 0) {
    stop("`pairs` must be a formula `y ~ x`, a string \"y ~ x\", or a list of these.", call. = FALSE)
  }
  one <- function(p, i) {
    if (is.character(p)) {
      if (length(p) != 1) stop("Pair ", i, " must be a single string \"y ~ x\".", call. = FALSE)
      p <- tryCatch(stats::as.formula(p, env = baseenv()), error = function(e) NULL)
      if (is.null(p)) stop("Pair ", i, " could not be read as a formula `y ~ x`.", call. = FALSE)
    }
    if (!inherits(p, "formula")) {
      stop("Pair ", i, " is not a formula. Write pairs as `y ~ x` (x leads y at positive lags).", call. = FALSE)
    }
    if (length(p) != 3) stop("Pair ", i, " has no left-hand side: write `y ~ x`.", call. = FALSE)
    side <- function(e, what) {
      if (is.name(e)) return(as.character(e))
      stop("Pair ", i, " (", paste(deparse(p), collapse = " "), "): the ", what,
           " must be a single column name, not an expression or a sum of terms.", call. = FALSE)
    }
    c(y = side(p[[2]], "left-hand side"), x = side(p[[3]], "right-hand side"))
  }
  m <- do.call(rbind, lapply(seq_along(pairs), function(i) one(pairs[[i]], i)))
  out <- data.frame(y = m[, "y"], x = m[, "x"], stringsAsFactors = FALSE)
  out$pair <- paste(out$y, "~", out$x)
  if (any(out$y == out$x)) {
    stop("Pair ", out$pair[out$y == out$x][1], " has the same variable on both sides.", call. = FALSE)
  }
  if (anyDuplicated(out$pair)) {
    stop("Pair ", out$pair[duplicated(out$pair)][1], " is given more than once.", call. = FALSE)
  }
  vars <- unique(c(out$y, out$x))
  absent <- setdiff(vars, names(data))
  if (length(absent)) stop("Column(s) not found in `data`: ", paste(absent, collapse = ", "), call. = FALSE)
  bad <- vars[!vapply(vars, function(v) is.numeric(data[[v]]) || is.logical(data[[v]]), logical(1))]
  if (length(bad)) {
    stop("Measured variable(s) must be numeric or logical: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  rownames(out) <- NULL
  out
}

#' Check the unit, time and group columns; return the unit key and unit table
#' @noRd
lt_check_input <- function(data, unit, time, groups, vars) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (nrow(data) == 0) stop("`data` has no rows.", call. = FALSE)
  chk_names <- function(x, what, n = NULL) {
    if (!is.character(x) || (length(x) == 0 && is.null(n)) || anyNA(x)) {
      stop("`", what, "` must be column name(s) given as a character vector.", call. = FALSE)
    }
    if (!is.null(n) && length(x) != n) stop("`", what, "` must be one column name.", call. = FALSE)
    absent <- setdiff(x, names(data))
    if (length(absent)) stop("`", what, "` column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
  }
  chk_names(unit, "unit")
  chk_names(time, "time", 1)
  if (!is.null(groups) && length(groups)) chk_names(groups, "groups") else groups <- character(0)
  clash <- intersect(c(unit, time), vars)
  if (length(clash)) {
    stop("Column(s) used as unit or time cannot also be measured variables: ", paste(clash, collapse = ", "),
         call. = FALSE)
  }
  if (time %in% unit) stop("The time column cannot be a unit column.", call. = FALSE)
  for (u in unit) if (anyNA(data[[u]])) stop("Unit column `", u, "` has missing values.", call. = FALSE)

  tt <- data[[time]]
  if (!(is.numeric(tt) || inherits(tt, c("Date", "POSIXt", "difftime")))) {
    stop("`time` must be numeric, Date, POSIXct or difftime; `", time, "` is ", class(tt)[1], ".", call. = FALSE)
  }
  tn <- as.numeric(tt)
  if (any(!is.finite(tn))) stop("`time` has missing or non-finite values.", call. = FALSE)

  key <- lt_key(data, unit)
  dup <- duplicated(data.frame(key, tn))
  if (any(dup)) {
    stop("Unit ", lt_label(data[which(dup)[1], unit, drop = FALSE]), " has time ", format(tt[which(dup)[1]]),
         " more than once. Each (unit, time) must occur once: is `unit` missing a column (e.g. well or field)?",
         call. = FALSE)
  }
  first <- !duplicated(key)
  for (g in groups) {
    n_g <- tapply(as.character(data[[g]]), key, function(v) length(unique(v)))
    if (any(n_g > 1)) {
      k <- names(n_g)[n_g > 1][1]
      stop("Group column `", g, "` is not constant within unit ", lt_label(data[match(k, key), unit, drop = FALSE]),
           ". Groups describe whole units; add the varying column to `unit`, or drop it from `groups`.",
           call. = FALSE)
    }
  }
  units <- data[first, c(unit, setdiff(groups, unit)), drop = FALSE]
  units <- units[do.call(order, unname(as.list(units[unit]))), , drop = FALSE]
  rownames(units) <- NULL
  list(key = key, tnum = tn, units = units, unit_keys = lt_key(units, unit), unit = unit, groups = groups)
}

#' Unit key: one string per row from one or more columns
#' @noRd
lt_key <- function(df, cols) {
  if (length(cols) == 1) return(as.character(df[[cols]]))
  do.call(paste, c(lapply(cols, function(cc) as.character(df[[cc]])), sep = "\r"))
}

#' Readable unit label from a one-row data frame
#' @noRd
lt_label <- function(row) {
  paste(vapply(row, function(v) as.character(v[1]), character(1)), collapse = " / ")
}
