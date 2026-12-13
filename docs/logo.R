library(grid)
H <- 2 / sqrt(3)
hexdraw <- function(bg, border, tri, trifill, wave, wavefill, word, s = 1) {
  pushViewport(viewport(width = unit(1, "snpc") / H, height = unit(1, "snpc"), xscale = c(-0.03, 1.03), yscale = c(-0.03, H + 0.03)))
  a <- seq(90, 450, by = 60) * pi / 180
  hx <- 0.5 + 0.5 * H * cos(a); hy <- 0.5 * H + 0.5 * H * sin(a)
  grid.polygon(hx, hy, default.units = "native", gp = gpar(fill = bg, col = border, lwd = 16 * s, linejoin = "round"))
  y0 <- 0.55; xs <- c(0.27, 0.58); hs <- c(0.30, 0.23); w <- 0.12
  for (i in 1:2) {
    tx <- c(xs[i] - w, xs[i], xs[i] + w); ty <- c(y0, y0 + hs[i], y0)
    gx <- seq(xs[i] - 0.07, xs[i] + 0.25, length.out = 200)
    gy <- y0 + hs[i] * 0.8 * exp(-((gx - xs[i] - 0.10)^2) / (2 * 0.045^2))
    grid.polygon(tx, ty, default.units = "native", gp = gpar(fill = trifill, col = NA))
    grid.polygon(c(gx, rev(range(gx))), c(gy, y0, y0), default.units = "native", gp = gpar(fill = wavefill, col = NA))
    grid.lines(tx, ty, default.units = "native", gp = gpar(col = tri, lwd = 9 * s, linejoin = "round", lineend = "round"))
    grid.lines(gx, gy, default.units = "native", gp = gpar(col = wave, lwd = 9 * s, lineend = "round"))
  }
  grid.text("reverbr", 0.5, 0.39, default.units = "native", gp = gpar(fontfamily = "Charter", fontsize = 52 * s, col = word))
  popViewport()
}
al <- function(col, a) grDevices::adjustcolor(col, alpha.f = a)
NAVY <- "#0F1B33"; BLUE <- "#2563FF"; MOON <- "#7FA0FF"; PINK <- "#C2417F"; CREAM <- "#F6F4EE"
v <- list(
  purple = list("#FFFFFF", NAVY, "#6C8EF5", "#DCE5FF", "#9B7BE0", al("#EDE5FB", .85), NAVY),
  pink   = list("#FFFFFF", NAVY, "#6C8EF5", "#DCE5FF", "#E8458B", al("#FCE1EC", .85), NAVY))
for (n in names(v)) {
  ragg::agg_png(paste0("reverb_", n, ".png"), width = 600, height = round(600 * H), background = "transparent", res = 144)
  do.call(hexdraw, v[[n]]); dev.off()
  svglite::svglite(paste0("reverb_", n, ".svg"), width = 600/144, height = 600 * H / 144, bg = "transparent")
  do.call(hexdraw, v[[n]]); dev.off()
}
ragg::agg_png("preview2.png", width = 1200, height = round(600 * H), background = "#E5E5E5", res = 144)
grid.newpage(); for (i in 1:2) { pushViewport(viewport(x = (i - .5) / 2, width = 1/2)); do.call(hexdraw, v[[i]]); popViewport() }
invisible(dev.off())
