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
#' null. Only the time range the two units share is used. With
#' `remove_shared`, each unit's series is residualised first (as in
#' [ccf_profiles()]), and the null pairs residual y of one unit with residual
#' x of another.
#'
#' @inheritParams ccf_profiles
#' @param strata columns within which units are permuted; default `groups`.
#'   Must be constant within units.
#' @param n_rep number of replicates
#' @param seed an integer for reproducibility; the caller's random number
#'   state is restored afterwards. `NULL` uses the current state.
#' @param ... `lag_max`, `method`, `transform`, `time_step`, `min_obs`, `prewhiten`, `remove_shared`, as in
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
  allowed <- c("lag_max", "method", "transform", "time_step", "min_obs", "prewhiten", "remove_shared")
  if (length(args) && (is.null(names(args)) || any(!names(args) %in% allowed))) {
    stop("Arguments in `...` must be named, from: ", paste(allowed, collapse = ", "), ".", call. = FALSE)
  }
  method <- match.arg(args$method, c("pearson", "ccf"))
  transform <- match.arg(args$transform, c("none", "detrend", "diff"))
  min_obs <- if (is.null(args$min_obs)) 10 else args$min_obs
  prewhiten <- lt_check_prewhiten(if (is.null(args$prewhiten)) FALSE else args$prewhiten)
  remove_shared <- lt_check_remove_shared(args$remove_shared, data)
  if (!is.numeric(n_rep) || length(n_rep) != 1 || n_rep < 1 || n_rep != round(n_rep)) {
    stop("`n_rep` must be one positive whole number.", call. = FALSE)
  }
  if (!is.null(strata)) {
    absent <- setdiff(strata, names(data))
    if (length(absent)) stop("`strata` column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
    for (s in strata) if (anyNA(data[[s]])) stop("Strata column `", s, "` has missing values.", call. = FALSE)
  }
  # same checks, grid and lag_max as ccf_profiles(); warnings shown, messages not
  prep <- suppressMessages(lt_prepare(data, pairs, unit, time, unique(c(groups, strata, remove_shared)),
                                      args$time_step, transform, min_obs, remove_shared = remove_shared))
  L <- suppressWarnings(lt_lag_max(args$lag_max, prep$n_grid, min_obs))
  g <- suppressMessages(suppressWarnings(lt_grids(data, prep$chk, time, prep$vars, args$time_step)))
  t0 <- vapply(g$series, `[[`, numeric(1), "t0")
  off <- (t0 - min(t0)) / prep$step
  start <- round(off) # grid start of each unit on a shared time axis
  if (any(abs(off - start) > 0.25)) {
    warning(sum(abs(off - start) > 0.25), " unit(s) start more than a quarter step off the shared time grid; ",
            "their start was rounded to the nearest step for the null's time alignment.", call. = FALSE)
  }
  len <- vapply(prep$raw, nrow, integer(1))
  irregular <- vapply(g$series, `[[`, character(1), "status") == "irregular"
  if (any(irregular)) {
    warning(sum(irregular), " irregularly sampled unit(s) are left out of the null: they cannot be aligned ",
            "on real time. See ccf_grid().", call. = FALSE)
  }

  units <- prep$chk$units
  stratum <- if (is.null(strata) || !length(strata)) rep("all", nrow(units)) else lt_key(units, strata)
  pr <- prep$pairs
  size <- table(stratum[!irregular])[stratum]
  size[is.na(size) | irregular] <- 0
  if (any(size == 1)) warning(sum(size == 1), " unit(s) are alone in their stratum and have no null.", call. = FALSE)
  if (any(size > 1 & size < 5)) {
    warning(sum(size > 1 & size < 5), " unit(s) are in strata of 2 to 4 units: their null has few distinct ",
            "permutations, so p-values cannot be small. Consider coarser strata.", call. = FALSE)
  }

  # Eligible units per (stratum, pair), fixed before any draw: kept for the pair
  # by min_obs, regularly sampled, and sharing at least min_obs time points with
  # every other eligible unit of the stratum (greedy removal of the worst unit).
  pools <- list()
  n_excl <- 0L
  for (st in unique(stratum)) {
    s0 <- which(stratum == st & !irregular)
    for (j in seq_len(nrow(pr))) {
      s <- s0[prep$keep[s0, j]]
      if (length(s) >= 2) {
        short <- outer(start[s] + len[s], start[s] + len[s], pmin) - outer(start[s], start[s], pmax) < min_obs
        repeat {
          bad <- rowSums(short)
          if (all(bad == 0) || length(bad) < 2) break
          w <- which.max(bad)
          s <- s[-w]
          short <- short[-w, -w, drop = FALSE]
        }
      }
      n_excl <- n_excl + (sum(prep$keep[s0, j]) - length(s)) * (length(s) >= 2)
      if (length(s) >= 2) pools[[length(pools) + 1]] <- list(s = s, j = j)
    }
  }
  if (n_excl > 0) {
    warning(n_excl, " (unit, pair) are left out of the null because they share fewer than min_obs = ", min_obs,
            " time points with other units of their stratum.", call. = FALSE)
  }
  if (!length(pools)) stop("No null pairs could be formed: no stratum has two usable units.", call. = FALSE)

  if (!is.null(seed)) {
    had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had) old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(if (had) assign(".Random.seed", old, envir = globalenv()) else
      rm(".Random.seed", envir = globalenv()), add = TRUE)
    set.seed(seed)
  }

  lags <- -L:L
  rows <- list()
  n_na <- 0L
  for (rp in seq_len(n_rep)) {
    for (pl in pools) {
      s <- pl$s
      j <- pl$j
      donor <- s[sample.int(length(s))]
      for (k in seq_along(s)) {
        i <- s[k]
        d <- donor[k]
        lo <- max(start[i], start[d])
        hi <- min(start[i] + len[i], start[d] + len[d]) - 1
        if (is.null(remove_shared)) {
          y <- lt_transform(prep$raw[[i]][(lo - start[i] + 1):(hi - start[i] + 1), pr$y[j]], transform)
          x <- lt_transform(prep$raw[[d]][(lo - start[d] + 1):(hi - start[d] + 1), pr$x[j]], transform)
        } else { # residual series (already transformed); "diff" loses the first row of each unit
          sl <- function(u, v) {
            o <- nrow(prep$raw[[u]]) - nrow(prep$series[[u]])
            rr <- ((lo - start[u] + 1):(hi - start[u] + 1)) - o
            prep$series[[u]][rr[rr >= 1], v]
          }
          y <- sl(i, pr$y[j])
          x <- sl(d, pr$x[j])
          n <- min(length(y), length(x))
          y <- utils::tail(y, n)
          x <- utils::tail(x, n)
        }
        if (sum(!is.na(y) & !is.na(x)) >= min_obs) {
          pw <- lt_prewhiten(y, x, prewhiten)
          cc <- lt_ccf_pair(pw$y, pw$x, L, method, min_obs)
        } else { # too few complete points (missing values): kept as an NA row
          cc <- list(r = rep(NA_real_, length(lags)), n = integer(length(lags)))
          n_na <- n_na + 1L
        }
        rows[[length(rows) + 1]] <- list(i = i, j = j, d = d, rep = rp, nov = as.integer(hi - lo + 1),
                                         r = cc$r, n = cc$n)
      }
    }
  }
  if (n_na > 0) {
    warning(n_na, " of ", length(rows), " permuted pairing(s) had fewer than min_obs = ", min_obs,
            " complete time points (missing values) and have NA features.", call. = FALSE)
  }
  R <- do.call(rbind, lapply(rows, `[[`, "r"))
  N <- do.call(rbind, lapply(rows, `[[`, "n"))
  ui <- vapply(rows, `[[`, integer(1), "i")
  pj <- vapply(rows, `[[`, integer(1), "j")
  di <- vapply(rows, `[[`, integer(1), "d")
  nov <- vapply(rows, `[[`, integer(1), "nov")
  short <- (nov / len[ui] < 0.95)[ui != di]
  if (length(short) && mean(short) > 0.05) {
    warning("Units cover different time ranges: ", round(100 * mean(short)), "% of permuted pairs share less ",
            "than 95% of the recipient's time points, while observed pairs use all of them. If a shared signal ",
            "varies over time, the null is then not exchangeable with the observed pairing and p-values can ",
            "be too small. Crop the data to a time window that all units cover, or align time (e.g. time ",
            "since stimulus).", call. = FALSE)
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
                                   time_step = args$time_step, prewhiten = prewhiten,
                                   remove_shared = remove_shared))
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
#'   mismatch in `lag_max`, `method`, `transform`, `min_obs`, `prewhiten`,
#'   `remove_shared` or time step is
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
  for (nm in c("lag_max", "method", "transform", "min_obs", "step", "prewhiten", "remove_shared")) {
    a <- attr(features, nm)
    b <- attr(null, nm)
    if (nm == "remove_shared" && !identical(a, b)) {
      stop("`features` (remove_shared = ", if (is.null(a)) "NULL" else paste(a, collapse = "+"), ") and `null` (",
           "remove_shared = ", if (is.null(b)) "NULL" else paste(b, collapse = "+"),
           ") were computed with different remove_shared.", call. = FALSE)
    }
    if (nm != "remove_shared" && !is.null(a) && !is.null(b) &&
        (if (nm == "prewhiten") !identical(a, b) else !isTRUE(all.equal(a, b)))) {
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
  gcols <- c(by, "pair")
  template <- features[!duplicated(lt_key(features, gcols)), gcols, drop = FALSE] # every group gets a row
  features <- features[fk %in% both, , drop = FALSE]
  null <- null[nk %in% both, , drop = FALSE]
  s <- function(v) {
    v <- v[!is.na(v)]
    if (!length(v)) return(NA_real_)
    as.numeric(stat(v))[1]
  }
  fg <- lt_key(features, gcols)
  ng <- lt_key(null, gcols)
  levs <- lt_key(template, gcols)
  res <- lapply(seq_along(levs), function(k) {
    g <- levs[k]
    fo <- features[fg == g, , drop = FALSE]
    nu <- null[ng == g, , drop = FALSE]
    obs <- s(fo[[feature]])
    nd <- vapply(split(nu[[feature]], nu$rep), s, numeric(1))
    nd <- nd[!is.na(nd)]
    m <- if (length(nd)) mean(nd) else NA_real_
    sdv <- if (length(nd) > 1) stats::sd(nd) else NA_real_
    ext <- switch(alternative,
      two.sided = { # centred on all n_rep + 1 values, so the observed is treated like a replicate
        mc <- mean(c(obs, nd))
        abs(nd - mc) >= abs(obs - mc) - 1e-12 * abs(obs - mc)
      },
      greater = nd >= obs,
      less = nd <= obs
    )
    out <- template[k, gcols, drop = FALSE]
    out$feature <- feature
    out$n_units <- sum(!is.na(fo[[feature]]))
    out$observed <- obs
    out$null_mean <- m
    out$null_sd <- sdv
    out$z <- if (!is.na(sdv) && sdv > 0) (obs - m) / sdv else NA_real_
    out$p <- if (length(nd) && !is.na(obs)) (1 + sum(ext)) / (1 + length(nd)) else NA_real_
    out$n_rep <- length(nd)
    if (!nrow(fo)) out$n_units <- 0L
    out
  })
  out <- do.call(rbind, res)
  rownames(out) <- NULL
  out
}
