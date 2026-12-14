# README river figures 3-7 from prewhitened profiles: cluster profiles, cluster map, drivers, pyspi, clusters by season.
# Clusters: Ward.D2 (k = 5) on each river's mean prewhitened profile (ccf_profiles(prewhiten = TRUE), lag_max = 10,
# flow_m3s ~ rain_mm, season-long units 1990-2020), ordered C1 flashy same day, C2 next day, C3 next day weaker,
# C4 slow, C5 hardly at all.
# Usage: Rscript rivers_clusters.R <working folder> <out dir>
#   <working folder> holds social_pw/{features_pw.rds, station_pw.csv}, river_example/station_coupling.csv,
#   river_example/pyspi/station_pyspi_features.csv.gz and data_river_nrfa/stations.csv. maps and mapdata draw the coast.
suppressMessages({library(data.table); library(ggplot2); library(patchwork); library(maps); library(mapdata)})
a <- commandArgs(TRUE); B <- a[1]; OUT <- a[2]
FONT <- "Charter"; INK <- "#1A1A1A"; MID <- "#555555"; BLUE <- "#2563FF"; MOON <- "#7FA0FF"; RULE <- "#D0D0D0"; PINK <- "#C2417F"; COAST <- "#A8A8A8"
PAL <- c(C1 = "#0F1B33", C2 = BLUE, C3 = MOON, C4 = "#3F5A8C", C5 = PINK)
SPAL <- c(Winter = "#0F1B33", Spring = MOON, Summer = PINK, Autumn = BLUE)
th <- theme_minimal(base_size = 12, base_family = FONT) + theme(plot.background = element_rect(fill = "white", colour = NA),
  panel.grid.major = element_line(colour = "#EEEEEE", linewidth = .3), panel.grid.minor = element_blank(),
  text = element_text(colour = INK), axis.text = element_text(colour = MID), strip.text = element_text(colour = INK, size = 12),
  legend.position = "bottom", plot.margin = margin(8, 10, 8, 8))
mapth <- theme(axis.text = element_blank(), panel.grid.major = element_blank(), panel.grid.minor = element_blank())
save <- function(g, f, w, h) ggsave(file.path(OUT, f), g, width = w, height = h, dpi = 130, bg = "white", device = ragg::agg_png)
uk <- as.data.table(map_data("worldHires", region = c("UK", "Isle of Man")))
UK <- list(geom_polygon(data = uk, aes(long, lat, group = group), fill = NA, colour = COAST, linewidth = .25, inherit.aes = FALSE),
           coord_quickmap(xlim = c(-8.3, 2.0), ylim = c(49.85, 59.0), expand = FALSE), labs(x = NULL, y = NULL))
x <- readRDS(file.path(B, "social_pw/features_pw.rds"))
st <- fread(file.path(B, "social_pw/station_pw.csv"))[, .(station, cluster = cluster_pw, peak_r, mean_lag)]
meta <- fread(file.path(B, "river_example/station_coupling.csv"))[, .(station, lat, lon, area, bfihost)]
st <- meta[st, on = "station"]
# 3 cluster profiles
pr <- x$profs[, .(r = mean(r, na.rm = TRUE)), by = .(station, lag)][st[, .(station, cluster)], on = "station", nomatch = 0]
pm <- pr[, .(r = mean(r)), by = .(cluster, lag)]
g3 <- ggplot(pr, aes(lag, r, group = station)) + geom_hline(yintercept = 0, colour = RULE) + geom_line(colour = MID, alpha = .06) +
  geom_line(data = pm, aes(group = cluster, colour = cluster), linewidth = 1.3) + facet_wrap(~cluster, nrow = 1) +
  scale_colour_manual(values = PAL, guide = "none") + labs(x = "lag (days)", y = "r") + th
save(g3, "river3_clusters.png", 11, 3.4)
# 4 cluster map
g4 <- ggplot(st, aes(lon, lat)) + UK + geom_point(aes(colour = cluster), size = 1.1, alpha = .9, show.legend = FALSE) +
  facet_wrap(~cluster, nrow = 1) + scale_colour_manual(values = PAL) + th + mapth
save(g4, "river4_cluster_map.png", 12, 4.4)
# 5 drivers: peak r against BFIHOST, mean peak lag against area
g5a <- ggplot(st, aes(bfihost, peak_r, colour = cluster)) + geom_point(size = 1.4, alpha = .75) +
  scale_colour_manual(values = PAL, name = NULL) + labs(x = "BFIHOST", y = "peak r") + th
g5b <- ggplot(st, aes(area, mean_lag, colour = cluster)) + geom_point(size = 1.4, alpha = .75) + scale_x_log10(labels = scales::comma) +
  scale_colour_manual(values = PAL, name = NULL) + labs(x = expression(area~(km^2)), y = "peak lag (days)") + th
save((g5a | g5b) + plot_layout(guides = "collect") & theme(legend.position = "bottom"), "river5_drivers.png", 10, 4.6)
# 6 pyspi: first two principal components of the station-level pyspi features (as river_example/pyspi/analyse_spi.R)
D <- fread(cmd = paste("gzip -dc", shQuote(file.path(B, "river_example/pyspi/station_pyspi_features.csv.gz"))))
keep <- setdiff(names(D), c("station", "name", "cluster", "peak_r", "mean_lag", "r0", "asym", "area", "bfihost", "saar", "urban", "dpsbar", "propwet"))
Z <- scale(as.matrix(D[, ..keep])); Z[is.na(Z)] <- 0
pca <- prcomp(Z); ve <- round(100 * summary(pca)$importance[2, 1:2])
pp <- data.table(station = D$station, PC1 = pca$x[, 1], PC2 = pca$x[, 2])[st[, .(station, cluster)], on = "station", nomatch = 0]
g6 <- ggplot(pp, aes(PC1, PC2, colour = cluster)) + geom_point(size = 1.6, alpha = .8) + scale_colour_manual(values = PAL, name = NULL) +
  labs(x = paste0("PC1 (", ve[1], "%)"), y = paste0("PC2 (", ve[2], "%)")) + th
save(g6, "river6_pyspi.png", 7, 5.5)
# 7 clusters x seasons: median peak r per river and season, then the mean per cluster; season of strongest coupling
ss <- c("winter", "spring", "summer", "autumn"); SS <- c("Winter", "Spring", "Summer", "Autumn")
m <- x$feats[!is.na(peak_r), .(r = median(peak_r)), by = .(station, season)]
e <- m[, .(strongest = as.character(season[which.max(r)])), by = station][st[, .(station, cluster)], on = "station", nomatch = 0]
mm <- m[st[, .(station, cluster)], on = "station", nomatch = 0][, .(r = mean(r)), by = .(cluster, season)][, season := factor(SS[match(season, ss)], SS)]
ga <- ggplot(mm, aes(season, r, colour = cluster, group = cluster)) + geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_colour_manual(values = PAL, name = NULL) + labs(x = NULL, y = "mean peak r") + th
ct <- e[, .N, by = .(cluster, strongest)][, p := N / sum(N), by = cluster][, strongest := factor(strongest, ss, SS)]
gc <- ggplot(ct, aes(cluster, p, fill = strongest)) + geom_col(width = .7) + scale_fill_manual(values = SPAL, name = NULL) +
  scale_y_continuous(labels = scales::percent) + labs(x = NULL, y = "rivers by strongest season") + th
save(ga | gc, "river7_cluster_season.png", 10, 4.4)
# numbers quoted in the README
s <- fread(file.path(B, "data_river_nrfa/stations.csv"))[, .(station = id, fac = `factors-affecting-runoff`)]
c5 <- s[st[cluster == "C5"], on = "station"]
sp <- function(a, b) round(cor(a, b, method = "spearman", use = "complete.obs"), 2)
cat("cluster sizes:\n"); print(table(st$cluster))
cat("Spearman rho peak r ~ BFIHOST:", sp(st$peak_r, st$bfihost), "; mean lag ~ area:", sp(st$mean_lag, st$area), "\n")
cat("pyspi PCs:", ve, "%\n")
print(chisq.test(table(e$cluster, e$strongest)))
cat("strongest season by cluster (%):\n"); print(round(100 * prop.table(table(e$cluster, factor(e$strongest, ss)), 1)))
cat("mean peak r by cluster and season:\n"); print(dcast(mm, cluster ~ season, value.var = "r"), digits = 2)
cat("C5: BFIHOST > 0.7:", c5[bfihost > .7, .N], "; storage-affected (NRFA factor S) with BFIHOST <= 0.7:", c5[bfihost <= .7 & grepl("S", fac), .N], "\n")
nm <- fread(file.path(B, "social_pw/station_pw.csv"))[, .(station, name)]
print(nm[c5[bfihost <= .7, .(station, fac, bfihost)], on = "station"])
