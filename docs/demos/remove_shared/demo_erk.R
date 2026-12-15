suppressMessages({library(data.table); library(parallel); library(reverbr)})
# Run from the repository root or set REVERBR_DATA_DIR to the external data directory.
data_dir <- Sys.getenv("REVERBR_DATA_DIR", unset = "..")
erk_file <- file.path(data_dir, "data_erk_codex", "raw", "mendeley", "data_forCNN",
                      "ErkAkt_6GF_len240_repl2", "dataset.csv")
d <- fread(file = erk_file)
ids <- tstrsplit(d$ID, "_"); meta <- data.table(cell = d$ID, rep = ids[[1]], gf = ids[[2]], well = paste(ids[[1]], ids[[2]], ids[[3]], sep = "_"))
E <- as.matrix(d[, grep("^ERK_", names(d)), with = FALSE]); A <- as.matrix(d[, grep("^AKT_", names(d)), with = FALSE]); rm(d)
L <- data.table(cell = rep(meta$cell, each = 600), frame = rep(0:599, nrow(meta)), ERK = as.vector(t(E)), AKT = as.vector(t(A)))[!is.na(ERK) & !is.na(AKT)]
L <- meta[L, on = "cell"][frame >= 320 & frame <= 559]; keep <- L[, .N, by = cell][N == 240, cell]; L <- L[cell %in% keep]
cat(uniqueN(L$cell), "cells,", uniqueN(L$well), "wells\n")
res <- rbindlist(lapply(c(TRUE, FALSE), function(pw) rbindlist(mclapply(split(L, by = "gf"), function(x) {
  x <- as.data.frame(x)
  a <- list(x, AKT ~ ERK, unit = "cell", time = "frame", groups = c("gf", "rep", "well"), lag_max = 12, transform = "detrend", prewhiten = pw)
  fr <- suppressWarnings(suppressMessages(ccf_features(do.call(ccf_profiles, c(a, list(remove_shared = "well"))))))
  nu <- suppressWarnings(suppressMessages(do.call(ccf_null, c(a[-7], list(strata = "well", n_rep = 19, seed = 1, prewhiten = pw)))))
  data.table(gf = x$gf[1], prewhiten = pw, n = nrow(fr), raw_r0 = median(fr$raw_r0), r0_removed = median(fr$r0), shared_r0 = median(fr$shared_r0),
    swap_r0 = median(nu$r0[!nu$self]), excess = median(fr$raw_r0) - median(nu$r0[!nu$self]),
    R2_ERK = median(fr$shared_r2_x), R2_AKT = median(fr$shared_r2_y), beta_ERK = median(fr$shared_beta_x))
}, mc.cores = 7))))
print(res, digits = 2)
fwrite(res, "erk_remove_shared.csv")
