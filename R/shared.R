# Removing the shared (stratum-level) component (SPEC section 3a)

#' Check the remove_shared argument (internal)
#' @noRd
lt_check_remove_shared <- function(remove_shared, data) {
  if (is.null(remove_shared)) return(NULL)
  if (!is.character(remove_shared) || !length(remove_shared) || anyNA(remove_shared)) {
    stop("`remove_shared` must be NULL or column name(s) given as a character vector.", call. = FALSE)
  }
  absent <- setdiff(remove_shared, names(data))
  if (length(absent)) stop("`remove_shared` column(s) not found: ", paste(absent, collapse = ", "), call. = FALSE)
  for (s in remove_shared) {
    if (anyNA(data[[s]])) stop("`remove_shared` column `", s, "` has missing values.", call. = FALSE)
  }
  unique(remove_shared)
}

#' Regress each unit's series on the leave-one-out mean of its stratum (internal)
#'
#' `series`: list of matrices (time x variable), one per unit, already
#' transformed. `start`: each unit's first row on a shared time axis.
#' `offset`: rows lost at the start by the transform (1 for "diff").
#' Returns the residual series and a table of shared R^2 and slope per unit
#' and variable.
#' @noRd
lt_remove_shared <- function(series, units, strata, start, vars, quiet = FALSE) {
  stratum <- lt_key(units, strata)
  size <- table(stratum)[stratum]
  out <- series
  rows <- list()
  small <- which(size < 3)
  if (length(small) && !quiet) {
    warning(length(small), " unit(s) are in remove_shared strata with fewer than 3 units; ",
            "their shared component cannot be estimated and they get NA series.", call. = FALSE)
  }
  for (i in small) out[[i]][] <- NA_real_
  for (st in unique(stratum[size >= 3])) {
    s <- which(stratum == st)
    lo <- min(start[s])
    hi <- max(start[s] + vapply(series[s], nrow, integer(1))) - 1
    nt <- hi - lo + 1
    for (v in vars) {
      M <- matrix(NA_real_, nt, length(s))
      for (k in seq_along(s)) {
        m <- series[[s[k]]][, v]
        M[start[s[k]] - lo + seq_along(m), k] <- m
      }
      ok <- !is.na(M)
      tot <- rowSums(M, na.rm = TRUE)
      cnt <- rowSums(ok)
      for (k in seq_along(s)) {
        i <- s[k]
        idx <- start[i] - lo + seq_len(nrow(series[[i]]))
        own <- M[idx, k]
        nb <- cnt[idx] - ok[idx, k]
        loo <- (tot[idx] - ifelse(ok[idx, k], own, 0)) / nb
        loo[nb < 1] <- NA_real_
        cc <- !is.na(own) & !is.na(loo)
        res <- rep(NA_real_, length(own))
        r2 <- beta <- NA_real_
        if (sum(cc) >= 5 && stats::var(loo[cc]) > 0) {
          fit <- stats::lm.fit(cbind(1, loo[cc]), own[cc])
          res[cc] <- fit$residuals
          beta <- unname(fit$coefficients[2])
          tss <- sum((own[cc] - mean(own[cc]))^2)
          r2 <- if (tss > 0) 1 - sum(fit$residuals^2) / tss else NA_real_
        }
        out[[i]][, v] <- res
        rows[[length(rows) + 1]] <- data.frame(.i = i, variable = v, shared_r2 = r2, shared_beta = beta,
                                               n_stratum = length(s), stringsAsFactors = FALSE)
      }
    }
  }
  tab <- if (length(rows)) do.call(rbind, rows) else
    data.frame(.i = integer(0), variable = character(0), shared_r2 = numeric(0), shared_beta = numeric(0),
               n_stratum = integer(0))
  list(series = out, table = tab)
}

#' Shared-component columns for a features table (internal)
#' @noRd
lt_shared_columns <- function(features, a) {
  sh <- a$shared
  sc <- a$shared_coupling
  if (is.null(sh) || is.null(sc)) return(features)
  fk <- paste(lt_key(features, a$unit), features$pair, sep = "\t")
  ck <- paste(lt_key(sc, a$unit), sc$pair, sep = "\t")
  m <- match(fk, ck)
  features$raw_r0 <- sc$raw_r0[m]
  features$shared_r0 <- features$raw_r0 - features$r0
  features$raw_peak_r <- sc$raw_peak_r[m]
  uk <- lt_key(features, a$unit)
  sk <- lt_key(sh, a$unit)
  pick <- function(var, col) {
    v <- rep(NA_real_, nrow(features))
    hit <- match(paste(uk, var, sep = "\t"), paste(sk, sh$variable, sep = "\t"))
    v[!is.na(hit)] <- sh[[col]][hit[!is.na(hit)]]
    v
  }
  features$shared_r2_x <- pick(features$x, "shared_r2")
  features$shared_r2_y <- pick(features$y, "shared_r2")
  features$shared_beta_x <- pick(features$x, "shared_beta")
  features$shared_beta_y <- pick(features$y, "shared_beta")
  features
}
