# Copernicus Sentinel-2 L2A true colour, summer 2025 (via Microsoft Planetary Computer),
# with NRFA catchment outlines. Usage: Rscript aerial2.R <download dir> <out png>
suppressMessages({library(jsonlite); library(png); library(ggplot2); library(grid)})
a <- commandArgs(TRUE); dl <- a[1]; out <- a[2]
R <- 6378137; merc <- function(lon, lat) cbind(R * lon * pi / 180, R * log(tan(pi / 4 + lat * pi / 360)))
res <- 12 # mercator metres per pixel
st <- list(list(id = 50005, name = "West Okement at Vellake", lon = -4.04479, lat = 50.69463,
                items = "S2C_MSIL2A_20250712T112141_R037_T30UVB_20250712T145514"),
           list(id = 39065, name = "Ewelme Brook at Ewelme", lon = -1.07372, lat = 51.61968,
                items = c("S2C_MSIL2A_20250712T112141_R037_T30UXC_20250712T145316", "S2C_MSIL2A_20250619T110641_R137_T30UXC_20250619T151116")))
panel <- function(s) {
  g <- fromJSON(file.path(dl, paste0("c", s$id, ".json")), simplifyVector = FALSE)
  co <- g$features[[1]]$geometry$coordinates
  ring <- do.call(rbind, lapply(co[[1]], function(p) c(p[[1]], p[[2]])))
  xy <- merc(ring[, 1], ring[, 2]); gauge <- merc(s$lon, s$lat)
  pad <- 0.12 * max(diff(range(xy[, 1])), diff(range(xy[, 2])))
  xl <- range(xy[, 1]) + c(-pad, pad); yl <- range(xy[, 2]) + c(-pad, pad)
  w <- round(diff(xl) / res); h <- round(diff(yl) / res)
  best <- NULL
  for (it in s$items) {
    f <- file.path(dl, paste0("s2_", s$id, "_", substr(it, 12, 19), substr(it, 33, 38), ".png"))
    if (!file.exists(f)) download.file(sprintf("https://planetarycomputer.microsoft.com/api/data/v1/item/bbox/%.1f,%.1f,%.1f,%.1f/%dx%d.png?collection=sentinel-2-l2a&item=%s&assets=visual&coord_crs=epsg:3857&dst_crs=epsg:3857&nodata=0",
      xl[1], yl[1], xl[2], yl[2], w, h, it), f, quiet = TRUE, mode = "wb")
    M <- readPNG(f)
    if (is.null(best)) best <- list(M = M, it = it) else { # fill gaps from the next tile
      gap <- best$M[, , 4] == 0 & M[, , 4] > 0
      for (b in 1:4) { x <- best$M[, , b]; x[gap] <- M[, , b][gap]; best$M[, , b] <- x }
      best$it <- paste(best$it, it) }
    best$cover <- mean(best$M[, , 4] > 0)
    if (best$cover > 0.999) break
  }
  cat(s$id, best$it, "coverage", round(best$cover, 3), "\n")
  k <- 1000 / cos(s$lat * pi / 180)
  sb <- data.frame(x = xl[1] + 0.05 * diff(xl), y = yl[1] + 0.05 * diff(yl))
  p <- ggplot() + annotation_raster(best$M[, , 1:3], xl[1], xl[2], yl[1], yl[2]) +
    geom_path(aes(x, y), data.frame(x = xy[, 1], y = xy[, 2]), colour = "white", linewidth = 0.5) +
    geom_point(aes(x, y), data.frame(x = gauge[1], y = gauge[2]), shape = 21, size = 2.2, fill = "#C2417F", colour = "white", stroke = 0.6) +
    geom_segment(aes(x = x, xend = x + k, y = y, yend = y), sb, colour = "white", linewidth = 1.1) +
    coord_fixed(xlim = xl, ylim = yl, expand = FALSE) + theme_void(base_family = "Charter") +
    ggtitle(s$name) + theme(plot.title = element_text(size = 13, colour = "#1A1A1A", hjust = 0, margin = margin(0, 0, 6, 0)))
  list(p = p, w = diff(xl), h = diff(yl) * 1.1)
}
P <- lapply(st, panel)
H <- max(sapply(P, `[[`, "h")); W <- sum(sapply(P, `[[`, "w")); gap <- 0.03 * W
ragg::agg_png(out, width = 1600, height = ceiling(1600 * H / (W + gap)), res = 200, background = "white")
grid.newpage(); x0 <- 0
for (k in seq_along(P)) {
  print(P[[k]]$p, vp = viewport(x = (x0 + P[[k]]$w / 2) / (W + gap), y = 1, just = c("centre", "top"), width = P[[k]]$w / (W + gap), height = P[[k]]$h / H))
  x0 <- x0 + P[[k]]$w + gap
}
invisible(dev.off()); cat("written", out, "\n")
