suppressMessages({library(data.table); library(reverbr)})
# Run from the repository root or set REVERBR_DATA_DIR to the external data directory.
data_dir <- Sys.getenv("REVERBR_DATA_DIR", unset = "..")
rain_flow_file <- file.path(data_dir, "data_river_nrfa", "combined.csv.gz")
d <- fread(cmd = paste("gzip -dc", shQuote(rain_flow_file)))
d <- d[(date >= as.IDate("2000-12-01") & date <= as.IDate("2001-02-28")) | (date >= as.IDate("2001-06-01") & date <= as.IDate("2001-08-31"))]
d[, season := fifelse(month(date) %in% c(12, 1, 2), "winter", "summer")][, syear := 2000L][, area := station %/% 1000]
d <- d[d[, .N, by = .(station, season)][N >= 80], on = .(station, season)]
d[, key := paste(station, season)][, day := as.integer(date - min(date)), by = key]
d <- as.data.frame(d)
out <- rbindlist(lapply(c(FALSE, TRUE), function(pw) {
  a <- list(d, flow_m3s ~ rain_mm, unit = "key", time = "date", groups = c("station", "season", "syear", "area"), lag_max = 10,
            transform = "detrend", prewhiten = pw)
  fr <- suppressWarnings(suppressMessages(ccf_features(do.call(ccf_profiles, c(a, list(remove_shared = c("season", "syear", "area")))))))
  nu <- suppressWarnings(suppressMessages(do.call(ccf_null, c(a[-8], list(strata = c("season", "syear", "area"), n_rep = 19, seed = 1, prewhiten = pw)))))
  fr <- as.data.table(fr); nu <- as.data.table(nu)
  fr[, .(prewhiten = pw, rivers = .N, raw_peak_r = mean(raw_peak_r, na.rm = TRUE), peak_r_removed = mean(peak_r, na.rm = TRUE),
         raw_r0 = mean(raw_r0, na.rm = TRUE), r0_removed = mean(r0, na.rm = TRUE),
         swap_peak_r = nu[self == FALSE & season == .BY$season, mean(peak_r, na.rm = TRUE)],
         R2_flow = median(shared_r2_y, na.rm = TRUE), R2_rain = median(shared_r2_x, na.rm = TRUE)), by = season]
}))
out[, excess_peak := raw_peak_r - swap_peak_r]
print(out, digits = 2); fwrite(out, "river_remove_shared.csv")
