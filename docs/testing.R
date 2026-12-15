suppressMessages({library(data.table); library(reverbr)})
# Run from the repository root or set REVERBR_DATA_DIR to the external data directory.
data_dir <- Sys.getenv("REVERBR_DATA_DIR", unset = "..")
rain_flow_file <- file.path(data_dir, "data_river_nrfa", "combined.csv.gz")
d <- fread(cmd = paste("gzip -dc", shQuote(rain_flow_file)))[station %in% c(50005, 39065)]
d <- d[date >= as.IDate("1990-12-01") & date <= as.IDate("2020-11-30")]
m <- month(d$date); d[, season := c("winter","winter","spring","spring","spring","summer","summer","summer","autumn","autumn","autumn","winter")[m]]
d[, syear := year(date) - (m %in% 1:2)][, key := paste(station, season, syear)][, day := as.integer(date - min(date)), by = key]
d <- d[d[, .N, by = key][N >= 80], on = "key"]
f <- as.data.table(suppressWarnings(suppressMessages(ccf_features(ccf_profiles(as.data.frame(d), flow_m3s ~ rain_mm, unit = "key", time = "day",
       groups = c("station", "season", "syear"), lag_max = 10, prewhiten = TRUE)))))
for (s in c(50005, 39065)) {
  w <- dcast(f[station == s & season %in% c("winter", "summer")], syear ~ season, value.var = "r0")[complete.cases(winter, summer)]
  dz <- atanh(w$winter) - atanh(w$summer)
  cat(s, "years", nrow(w), "median r0 winter", round(median(w$winter), 2), "summer", round(median(w$summer), 2),
      "| paired t on Fisher z: p =", signif(t.test(dz)$p.value, 2), "| Wilcoxon signed-rank: p =", signif(wilcox.test(dz)$p.value, 2), "\n")
}
st <- fread(file = file.path(data_dir, "river_example", "station_coupling.csv"))[!is.na(bfihost) & !is.na(r0)]
st[, gw := bfihost > 0.7]; z <- atanh(st$r0)
obs <- mean(z[st$gw]) - mean(z[!st$gw])
cat("\ngroundwater (BFIHOST>0.7) n =", sum(st$gw), "vs other n =", sum(!st$gw), ": median r0", round(median(st$r0[st$gw]), 2), "vs", round(median(st$r0[!st$gw]), 2), "\n")
cat("Welch t:", signif(t.test(z ~ st$gw)$p.value, 2), " rank-sum:", signif(wilcox.test(z ~ st$gw)$p.value, 2), "\n")
# block permutation: shuffle the groundwater label only within hydrometric area, so neighbouring rivers stay together
set.seed(1); nb <- replicate(4999, { g <- st[, sample(gw), by = ha]$V1; o <- order(st$ha); zz <- z[o]; mean(zz[g]) - mean(zz[!g]) })
cat("within-area permutation p:", signif((1 + sum(abs(nb) >= abs(obs))) / 5000, 2), "\n")
cat("Spearman rho r0 vs BFIHOST:", round(cor(st$r0, st$bfihost, method = "spearman"), 2), "\n")

# figure: (a) one catchment, winter vs summer, paired by year; (b) groundwater vs other catchments
suppressMessages({library(ggplot2); library(patchwork)})
INK <- "#1A1A1A"; MID <- "#555555"; BLUE <- "#2563FF"; PINK <- "#C2417F"; NAVY <- "#0F1B33"
th <- theme_minimal(base_size = 12, base_family = "Charter") + theme(plot.background = element_rect(fill = "white", colour = NA),
  panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.y = element_line(colour = "#EEEEEE", linewidth = .3),
  text = element_text(colour = INK), axis.text = element_text(colour = MID), legend.position = "none", plot.margin = margin(8, 12, 8, 8))
w <- f[season %in% c("winter", "summer")]
w <- w[w[, .N, by = .(station, syear)][N == 2], on = .(station, syear)][, season := factor(season, c("winter", "summer"))]
w[, river := factor(fifelse(station == 50005, "West Okement at Vellake", "Ewelme Brook at Ewelme"), c("West Okement at Vellake", "Ewelme Brook at Ewelme"))]
pa <- ggplot(w, aes(season, r0)) +
  geom_violin(aes(fill = season), colour = NA, alpha = .18, width = .8) +
  geom_line(aes(group = syear), colour = "#BBBBBB", linewidth = .3) +
  geom_boxplot(width = .18, outlier.shape = NA, fill = NA, colour = INK, linewidth = .4) +
  geom_point(aes(colour = season), size = 1.6) + facet_wrap(~river) +
  scale_fill_manual(values = c(winter = NAVY, summer = PINK)) + scale_colour_manual(values = c(winter = NAVY, summer = PINK)) +
  labs(x = NULL, y = "same-day r (one point per season)") + th + theme(strip.text = element_text(colour = INK, size = 12, hjust = 0))
ggsave("river12_paired_seasons.png", pa, width = 8, height = 4.2, dpi = 130, bg = "white", device = ragg::agg_png)
st[, group := factor(fifelse(gw, "groundwater-fed", "other"), c("other", "groundwater-fed"))]
pb <- ggplot(st, aes(group, r0)) +
  geom_violin(aes(fill = group), colour = NA, alpha = .18, width = .8) +
  geom_jitter(aes(colour = group), width = .12, height = 0, size = .7, alpha = .45) +
  geom_boxplot(width = .18, outlier.shape = NA, fill = NA, colour = INK, linewidth = .4) +
  scale_fill_manual(values = c(other = BLUE, `groundwater-fed` = PINK)) + scale_colour_manual(values = c(other = BLUE, `groundwater-fed` = PINK)) +
  labs(x = NULL, y = "mean same-day r (one point per river)") + th
ggsave("river13_groundwater_test.png", pb, width = 5, height = 4.2, dpi = 130, bg = "white", device = ragg::agg_png)
