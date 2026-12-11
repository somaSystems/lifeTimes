# Builds data/rivers.rda from rain_flow_Thames_Ash.csv (the 0.1 default data).
# Run from the package root: Rscript data-raw/rivers.R
d <- read.csv("data-raw/rain_flow_Thames_Ash.csv", stringsAsFactors = FALSE)
d$date <- as.Date(d$date)
d <- d[order(d$catchmentRegion, d$date), ]
# year in which the season starts (winter = December to February spans two years)
start_year <- ave(d$year, d$key_num, FUN = min)
rivers <- data.frame(
  key = paste(d$catchmentRegion, d$season, start_year),
  catchment = d$catchmentRegion,
  season = factor(d$season, levels = c("spring", "summer", "autumn", "winter")),
  year = as.integer(start_year),
  date = d$date,
  day = as.integer(d$dayOfseason),
  rainfall = as.numeric(d$rainfall_cm),
  flow = d$flow_m3s,
  stringsAsFactors = FALSE
)
stopifnot(!anyDuplicated(rivers[c("key", "day")]),
          all(tapply(rivers$catchment, rivers$key, function(v) length(unique(v))) == 1),
          length(unique(rivers$key)) == length(unique(d$key_num)))
rownames(rivers) <- NULL
dir.create("data", showWarnings = FALSE)
save(rivers, file = "data/rivers.rda", compress = "xz")
