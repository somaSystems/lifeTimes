suppressMessages({library(data.table); library(lifeTimes)})
d <- fread(cmd = "gzip -dc /Users/lucasdent/Documents/Untold_Labs/Collaborations/lifeTimes_claude/data_river_nrfa/combined.csv.gz")[station %in% c(50005, 39065)]
d <- d[date >= as.IDate("1990-12-01") & date <= as.IDate("2020-11-30")]
m <- month(d$date); d[, season := c("winter","winter","spring","spring","spring","summer","summer","summer","autumn","autumn","autumn","winter")[m]]
d[, syear := year(date) - (m %in% 1:2)][, key := paste(station, season, syear)][, day := as.integer(date - min(date)), by = key]
d <- d[d[, .N, by = key][N >= 80], on = "key"]
f <- suppressWarnings(suppressMessages(ccf_features(ccf_profiles(as.data.frame(d), flow_m3s ~ rain_mm, unit = "key", time = "day",
       groups = c("station", "season", "syear"), lag_max = 10, prewhiten = TRUE))))
print(ccf_test(f[f$station == 50005, ], "peak_r", contrast = "season", levels = c("winter", "summer"), pair_by = "syear", seed = 1))
print(ccf_test(f[f$station == 39065, ], "peak_r", contrast = "season", levels = c("winter", "summer"), pair_by = "syear", seed = 1))
st <- as.data.frame(fread("/Users/lucasdent/Documents/Untold_Labs/Collaborations/lifeTimes_claude/river_example/station_coupling.csv")[!is.na(bfihost) & !is.na(peak_r)])
st$groundwater <- ifelse(st$bfihost > 0.7, "yes", "no"); st$area <- st$ha
print(ccf_test(st, "peak_r", contrast = "groundwater", levels = c("yes", "no"), seed = 1))
print(ccf_test(st, "peak_r", contrast = "groundwater", levels = c("yes", "no"), block = "area", seed = 1))
