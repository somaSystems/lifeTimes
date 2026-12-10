# Shuffled-unit null and comparison (SPEC section 7)

#' Null features from shuffled units
#'
#' In each replicate, each unit's y is paired with the x of a different unit
#' (the donor) from the same stratum, and the features are recomputed. This
#' asks whether within-unit coupling is stronger than coupling between units
#' with the same history (same treatment, same imaging session...). Donors are
#' length-matched: drawn from units whose grid is at least as long as the
#' recipient's, using the donor's first n grid points, so null pairs have as
#' many time points as observed pairs. No unit is paired with itself.
#'
#' @inheritParams ccf_profiles
#' @param strata columns within which units are shuffled; default `groups`.
#'   Must be constant within units.
#' @param n_rep number of replicates
#' @param seed an integer for reproducibility; the caller's random number
#'   state is restored afterwards. `NULL` uses the current state.
#' @param ... `lag_max`, `method`, `transform`, `time_step`, `min_obs`, as in
#'   [ccf_profiles()]. Use the same values as for the observed profiles.
#' @return the features (as [ccf_features()]) of the shuffled pairs, with
#'   columns `rep`, `donor` (the donor unit) and `length_matched`.
#' @examples
#' nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                 groups = c("catchment", "season"), lag_max = 10,
#'                 n_rep = 5, seed = 1)
#' head(nul)
#' @export
ccf_null <- function(data, pairs, unit, time, groups = NULL, strata = groups, n_rep = 100, seed = NULL, ...) {
  args <- list(...)
  allowed <- c("lag_max", "method", "transform", "time_step", "min_obs")
  if (length(args) && (is.null(names(args)) || any(!names(args) %in% allowed))) {
    stop("Arguments in `...` must be named, from: ", paste(allowed, collapse = ", "), ".", call. = FALSE)
  }
  method <- match.arg(args$method, c("pearson", "ccf"))
  transform <- match.arg(args$transform, c("none", "detrend", "diff"))
  min_obs <- if (is.null(args$min_obs)) 10 else args$min_obs
  if (!is.numeric(n_rep) || length(n_rep) != 1 || n_rep < 1 || n_rep != round(n_rep)) {
    stop("`n_rep` must be one positive whole number.", call. = FALSE)
  }
  if (!is.null(strata)) {
    absent <- setdiff(strata, names(data))
    if (length(absent)) stop("`strata` column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
  }
  # observed preparation: checks, grids, lag_max as for the observed profiles
  prep <- suppressMessages(lt_prepare(data, pairs, unit, time, unique(c(groups, strata)), args$time_step,
                                      transform, min_obs, quiet = TRUE))
  obs_n <- vapply(prep$raw, nrow, integer(1))
  L <- suppressWarnings(lt_lag_max(args$lag_max, prep$n_grid)) # as in ccf_profiles()

  units <- prep$chk$units
  stratum <- if (is.null(strata) || !length(strata)) rep("all", nrow(units)) else lt_key(units, strata)
  pr <- prep$pairs
  alone <- table(stratum)[stratum] == 1
  if (any(alone)) {
    warning(sum(alone), " unit(s) are alone in their stratum and have no null.", call. = FALSE)
  }

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else
      rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }

  lags <- -L:L
  rows <- list()
  n_unmatched <- 0L
  for (rp in seq_len(n_rep)) {
    for (i in which(!alone)) {
      cand <- setdiff(which(stratum == stratum[i]), i)
      long <- cand[obs_n[cand] >= obs_n[i]]
      matched <- length(long) > 0
      if (matched) {
        d <- long[sample.int(length(long), 1)]
      } else {
        top <- cand[obs_n[cand] == max(obs_n[cand])]
        d <- top[sample.int(length(top), 1)]
        n_unmatched <- n_unmatched + 1L
      }
      n <- min(obs_n[i], obs_n[d])
      yi <- prep$raw[[i]][seq_len(n), , drop = FALSE]
      xd <- prep$raw[[d]][seq_len(n), , drop = FALSE]
      for (j in seq_len(nrow(pr))) {
        y <- lt_transform(yi[, pr$y[j]], transform)
        x <- lt_transform(xd[, pr$x[j]], transform)
        if (sum(!is.na(y) & !is.na(x)) < min_obs) next
        cc <- lt_ccf_pair(y, x, L, method)
        rows[[length(rows) + 1]] <- list(i = i, j = j, d = d, rep = rp, matched = matched, r = cc$r, n = cc$n)
      }
    }
  }
  if (n_unmatched > 0) {
    warning(n_unmatched, " null pairing(s) had no donor at least as long as the recipient; both series were ",
            "cut to the shorter length (length_matched = FALSE).", call. = FALSE)
  }
  if (!length(rows)) stop("No null pairs could be formed.", call. = FALSE)
  R <- do.call(rbind, lapply(rows, `[[`, "r"))
  N <- do.call(rbind, lapply(rows, `[[`, "n"))
  ui <- vapply(rows, `[[`, integer(1), "i")
  pj <- vapply(rows, `[[`, integer(1), "j")
  di <- vapply(rows, `[[`, integer(1), "d")
  meta <- units[ui, , drop = FALSE]
  meta$pair <- pr$pair[pj]
  meta$y <- pr$y[pj]
  meta$x <- pr$x[pj]
  out <- cbind(meta, lt_features_matrix(R, N, L, prep$step))
  out$rep <- vapply(rows, `[[`, integer(1), "rep")
  out$donor <- vapply(di, function(k) lt_label(units[k, unit, drop = FALSE]), character(1))
  out$length_matched <- vapply(rows, `[[`, logical(1), "matched")
  rownames(out) <- NULL
  attr(out, "unit") <- unit
  attr(out, "groups") <- prep$groups
  attr(out, "step") <- prep$step
  attr(out, "lag_max") <- L
  attr(out, "strata") <- strata
  out
}

#' Compare observed features with the null
#'
#' For each pair (and each combination of the `by` columns), computes a
#' summary of a feature over units (`stat`, default the mean), and the same
#' summary in each null replicate. Only units present in both `features` and
#' `null` are used, so both sides summarise the same units.
#'
#' @param features output of [ccf_features()]
#' @param null output of [ccf_null()] with the same data and settings
#' @param feature the feature to compare, e.g. `"peak_r"`, `"r0"`, `"asym"`
#' @param by group columns to summarise within (default: none, i.e. per pair)
#' @param stat a function of a numeric vector giving one number; missing
#'   values are removed first
#' @param alternative `"two.sided"` (distance from the null mean),
#'   `"greater"` or `"less"`
#' @return one row per (`by`, pair): `n_units`, `observed`, `null_mean`,
#'   `null_sd`, `z`, `p` = (1 + number of replicates at least as extreme) /
#'   (1 + number of replicates), and `n_rep`.
#' @examples
#' p <- ccf_profiles(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                   groups = c("catchment", "season"), lag_max = 10)
#' nul <- ccf_null(rivers, flow ~ rainfall, unit = "key", time = "day",
#'                 groups = c("catchment", "season"), lag_max = 10,
#'                 n_rep = 19, seed = 1)
#' ccf_compare(ccf_features(p), nul, "peak_r", by = "catchment")
#' @export
ccf_compare <- function(features, null, feature = "peak_r", by = NULL, stat = mean,
                        alternative = c("two.sided", "greater", "less")) {
  alternative <- match.arg(alternative)
  unit <- attr(features, "unit")
  if (is.null(unit) || is.null(null$rep)) {
    stop("`features` must come from ccf_features() and `null` from ccf_null().", call. = FALSE)
  }
  if (!identical(unit, attr(null, "unit"))) stop("`features` and `null` use different unit columns.", call. = FALSE)
  if (!identical(attr(features, "lag_max"), attr(null, "lag_max"))) {
    stop("`features` (lag_max ", attr(features, "lag_max"), ") and `null` (lag_max ", attr(null, "lag_max"),
         ") were computed with different lag_max.", call. = FALSE)
  }
  if (length(feature) != 1 || !feature %in% names(features) || !is.numeric(features[[feature]])) {
    stop("`feature` must name one numeric feature column.", call. = FALSE)
  }
  absent <- setdiff(by, intersect(names(features), names(null)))
  if (length(absent)) stop("`by` column(s) not in both inputs: ", paste(absent, collapse = ", "), call. = FALSE)

  fk <- paste(lt_key(features, unit), features$pair, sep = "\t")
  nk <- paste(lt_key(null, unit), null$pair, sep = "\t")
  features <- features[fk %in% nk, , drop = FALSE]
  null <- null[nk %in% fk, , drop = FALSE]
  if (!nrow(features)) stop("No (unit, pair) is in both `features` and `null`.", call. = FALSE)
  s <- function(v) {
    v <- v[!is.na(v)]
    if (!length(v)) return(NA_real_)
    as.numeric(stat(v))[1]
  }
  gcols <- c(by, "pair")
  fg <- lt_key(features, gcols)
  ng <- lt_key(null, gcols)
  levs <- unique(fg)
  res <- lapply(levs, function(g) {
    fo <- features[fg == g, , drop = FALSE]
    nu <- null[ng == g, , drop = FALSE]
    obs <- s(fo[[feature]])
    nd <- vapply(split(nu[[feature]], nu$rep), s, numeric(1))
    nd <- nd[!is.na(nd)]
    m <- if (length(nd)) mean(nd) else NA_real_
    sdv <- if (length(nd) > 1) stats::sd(nd) else NA_real_
    ext <- switch(alternative,
      two.sided = abs(nd - m) >= abs(obs - m) - 1e-12 * abs(obs - m),
      greater = nd >= obs,
      less = nd <= obs
    )
    out <- fo[1, gcols, drop = FALSE]
    out$feature <- feature
    out$n_units <- sum(!is.na(fo[[feature]]))
    out$observed <- obs
    out$null_mean <- m
    out$null_sd <- sdv
    out$z <- (obs - m) / sdv
    out$p <- if (length(nd) && !is.na(obs)) (1 + sum(ext)) / (1 + length(nd)) else NA_real_
    out$n_rep <- length(nd)
    out
  })
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  out
}
