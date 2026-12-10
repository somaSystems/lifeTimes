# Shuffled-unit null and comparison (SPEC section 7)

#' Null features from permuted units
#'
#' In each replicate, the x series are permuted among the units of each
#' stratum (a uniformly random permutation, so a unit can keep its own x),
#' each unit's y is paired with the x it received, and the features are
#' recomputed. The observed pairing is one of the permutations, so for units
#' that are exchangeable within strata, [ccf_compare()] gives an exact test of
#' whether within-unit coupling is stronger than coupling between units with
#' the same history (same treatment, same imaging session...).
#'
#' Pairs are aligned on real time: y of unit i at time t is paired with x of
#' unit j at the same time t, so a shared stimulus or drift is kept in the
#' null. Only the time range the two units share is used.
#'
#' @inheritParams ccf_profiles
#' @param strata columns within which units are permuted; default `groups`.
#'   Must be constant within units.
#' @param n_rep number of replicates
#' @param seed an integer for reproducibility; the caller's random number
#'   state is restored afterwards. `NULL` uses the current state.
#' @param ... `lag_max`, `method`, `transform`, `time_step`, `min_obs`, as in
#'   [ccf_profiles()]. Use the same values as for the observed profiles.
#' @return the features (as [ccf_features()]) of the permuted pairs, with
#'   columns `rep`, `donor` (the unit whose x was used), `self` (the unit
#'   kept its own x) and `n_overlap` (time points the two units share).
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
  # same checks, grid and lag_max as ccf_profiles(); warnings shown, messages not
  prep <- suppressMessages(lt_prepare(data, pairs, unit, time, unique(c(groups, strata)), args$time_step,
                                      transform, min_obs))
  L <- suppressWarnings(lt_lag_max(args$lag_max, prep$n_grid, min_obs))
  g <- suppressMessages(suppressWarnings(lt_grids(data, prep$chk, time, prep$vars, args$time_step)))
  t0 <- vapply(g$series, `[[`, numeric(1), "t0")
  start <- round((t0 - min(t0)) / prep$step) # grid start of each unit on a shared time axis
  len <- vapply(prep$raw, nrow, integer(1))

  units <- prep$chk$units
  stratum <- if (is.null(strata) || !length(strata)) rep("all", nrow(units)) else lt_key(units, strata)
  pr <- prep$pairs
  size <- table(stratum)[stratum]
  if (any(size == 1)) warning(sum(size == 1), " unit(s) are alone in their stratum and have no null.", call. = FALSE)
  if (any(size > 1 & size < 5)) {
    warning(sum(size > 1 & size < 5), " unit(s) are in strata of 2 to 4 units: their null has few distinct ",
            "permutations, so p-values cannot be small. Consider coarser strata.", call. = FALSE)
  }
  by_s <- split(which(size > 1), stratum[size > 1])

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else
      rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }

  rows <- list()
  n_fail <- 0L
  n_try <- 0L
  for (rp in seq_len(n_rep)) {
    for (s in by_s) {
      donor <- if (length(s) > 1) s[sample.int(length(s))] else s
      for (k in seq_along(s)) {
        i <- s[k]
        d <- donor[k]
        lo <- max(start[i], start[d])
        hi <- min(start[i] + len[i], start[d] + len[d]) - 1
        if (hi - lo + 1 < min_obs) {
          n_fail <- n_fail + nrow(pr)
          n_try <- n_try + nrow(pr)
          next
        }
        yi <- prep$raw[[i]][(lo - start[i] + 1):(hi - start[i] + 1), , drop = FALSE]
        xd <- prep$raw[[d]][(lo - start[d] + 1):(hi - start[d] + 1), , drop = FALSE]
        for (j in seq_len(nrow(pr))) {
          if (!prep$keep[i, j]) next
          n_try <- n_try + 1L
          y <- lt_transform(yi[, pr$y[j]], transform)
          x <- lt_transform(xd[, pr$x[j]], transform)
          if (sum(!is.na(y) & !is.na(x)) < min_obs) {
            n_fail <- n_fail + 1L
            next
          }
          cc <- lt_ccf_pair(y, x, L, method, min_obs)
          rows[[length(rows) + 1]] <- list(i = i, j = j, d = d, rep = rp, nov = as.integer(hi - lo + 1),
                                           r = cc$r, n = cc$n)
        }
      }
    }
  }
  if (!length(rows)) stop("No null pairs could be formed (do units share a time range?).", call. = FALSE)
  if (n_fail > 0) {
    warning(n_fail, " of ", n_try, " permuted pairing(s) shared fewer than min_obs = ", min_obs,
            " complete time points and were left out; units cover different time ranges. ",
            "ccf_compare() uses only units present in every replicate.", call. = FALSE)
  }
  R <- do.call(rbind, lapply(rows, `[[`, "r"))
  N <- do.call(rbind, lapply(rows, `[[`, "n"))
  ui <- vapply(rows, `[[`, integer(1), "i")
  pj <- vapply(rows, `[[`, integer(1), "j")
  di <- vapply(rows, `[[`, integer(1), "d")
  nov <- vapply(rows, `[[`, integer(1), "nov")
  ratio <- stats::median(nov[ui != di] / len[ui[ui != di]])
  if (any(ui != di) && ratio < 0.95) {
    warning("Units cover different time ranges: permuted pairs share a median of ", round(100 * ratio),
            "% of a unit's time points, while observed pairs use all of them. If a shared signal varies over ",
            "time, the null is then not exchangeable with the observed pairing and p-values can be too ",
            "small. Crop the data to a time window that all units cover, or align time (e.g. time since ",
            "stimulus).", call. = FALSE)
  }
  meta <- units[ui, , drop = FALSE]
  meta$pair <- pr$pair[pj]
  meta$y <- pr$y[pj]
  meta$x <- pr$x[pj]
  out <- cbind(meta, lt_features_matrix(R, N, L, prep$step, min_obs))
  out$rep <- vapply(rows, `[[`, integer(1), "rep")
  out$donor <- vapply(di, function(k) lt_label(units[k, unit, drop = FALSE]), character(1))
  out$self <- ui == di
  out$n_overlap <- nov
  rownames(out) <- NULL
  out <- lt_set_settings(out, list(unit = unit, groups = prep$groups, step = prep$step, lag_max = L,
                                   method = method, transform = transform, min_obs = min_obs,
                                   time_step = args$time_step))
  attr(out, "strata") <- strata
  attr(out, "n_rep") <- as.integer(n_rep)
  out
}

#' Compare observed features with the null
#'
#' For each pair (and each combination of the `by` columns), computes a
#' summary of a feature over units (`stat`, default the mean), and the same
#' summary in each null replicate. Only units present in `features` and in
#' every replicate of `null` are used, so all summaries are over the same
#' units. With [ccf_null()]'s permutations, the p-value is exact for units
#' that are exchangeable within strata.
#'
#' @param features output of [ccf_features()]
#' @param null output of [ccf_null()] with the same data and settings (a
#'   mismatch in `lag_max`, `method`, `transform`, `min_obs` or time step is
#'   an error)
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
  for (nm in c("lag_max", "method", "transform", "min_obs", "step")) {
    a <- attr(features, nm)
    b <- attr(null, nm)
    if (!is.null(a) && !is.null(b) && !isTRUE(all.equal(a, b))) {
      stop("`features` (", nm, " = ", format(a), ") and `null` (", nm, " = ", format(b),
           ") were computed with different ", nm, ".", call. = FALSE)
    }
  }
  if (length(feature) != 1 || !feature %in% names(features) || !is.numeric(features[[feature]])) {
    stop("`feature` must name one numeric feature column.", call. = FALSE)
  }
  absent <- setdiff(by, intersect(names(features), names(null)))
  if (length(absent)) stop("`by` column(s) not in both inputs: ", paste(absent, collapse = ", "), call. = FALSE)

  fk <- paste(lt_key(features, unit), features$pair, sep = "\t")
  nk <- paste(lt_key(null, unit), null$pair, sep = "\t")
  n_reps <- length(unique(null$rep))
  every <- names(which(tapply(null$rep, nk, function(r) length(unique(r))) == n_reps))
  both <- intersect(fk, every)
  dropped <- length(unique(fk)) - length(both)
  if (dropped > 0) {
    warning(dropped, " (unit, pair) are left out because they are missing from the null in at least one ",
            "replicate, or from `features`.", call. = FALSE)
  }
  features <- features[fk %in% both, , drop = FALSE]
  null <- null[nk %in% both, , drop = FALSE]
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
    out$z <- if (!is.na(sdv) && sdv > 0) (obs - m) / sdv else NA_real_
    out$p <- if (length(nd) && !is.na(obs)) (1 + sum(ext)) / (1 + length(nd)) else NA_real_
    out$n_rep <- length(nd)
    out
  })
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  out
}
