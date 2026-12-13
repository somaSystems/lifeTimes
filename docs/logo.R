library(grid)
H <- 2 / sqrt(3)
hexdraw <- function(bg, border, tri, trifill, wave, wavefill, word, s = 1) {
  pushViewport(viewport(width = unit(1, "snpc") / H, height = unit(1, "snpc"), xscale = c(-0.03, 1.03), yscale = c(-0.03, H + 0.03)))
  a <- seq(90, 450, by = 60) * pi / 180
  hx <- 0.5 + 0.5 * H * cos(a); hy <- 0.5 * H + 0.5 * H * sin(a)
  grid.polygon(hx, hy, default.units = "native", gp = gpar(fill = bg, col = border, lwd = 16 * s, linejoin = "round"))
  y0 <- 0.60; xs <- c(0.22, 0.46, 0.70); hs <- c(0.24, 0.15, 0.20); w <- 0.09
  for (i in 1:3) {
    tx <- c(xs[i] - w, xs[i], xs[i] + w); ty <- c(y0, y0 + hs[i], y0)
    gx <- seq(xs[i] - 0.06, xs[i] + 0.19, length.out = 200)
    gy <- y0 + hs[i] * 0.8 * exp(-((gx - xs[i] - 0.07)^2) / (2 * 0.035^2))
    grid.polygon(tx, ty, default.units = "native", gp = gpar(fill = trifill, col = NA))
    grid.polygon(c(gx, rev(range(gx))), c(gy, y0, y0), default.units = "native", gp = gpar(fill = wavefill, col = NA))
    grid.lines(tx, ty, default.units = "native", gp = gpar(col = tri, lwd = 7 * s, linejoin = "round", lineend = "round"))
    grid.lines(gx, gy, default.units = "native", gp = gpar(col = wave, lwd = 7 * s, lineend = "round"))
  }
  grid.text("reverb", 0.5, 0.36, default.units = "native", gp = gpar(fontfamily = "Charter", fontsize = 50 * s, col = word))
  popViewport()
}
al <- function(col, a) grDevices::adjustcolor(col, alpha.f = a)
NAVY <- "#0F1B33"; BLUE <- "#2563FF"; MOON <- "#7FA0FF"; PINK <- "#C2417F"; CREAM <- "#F6F4EE"
v <- list(
  A = list(CREAM, NAVY, BLUE, al(MOON, .25), PINK, al(PINK, .20), NAVY),
  B = list(NAVY, NAVY, MOON, al("#FFFFFF", .12), "#E26AA0", al(PINK, .30), CREAM),
  C = list("#FFFFFF", NAVY, NAVY, al(NAVY, .10), BLUE, al(BLUE, .15), NAVY))
for (n in names(v)) {
  ragg::agg_png(paste0("reverb_", n, ".png"), width = 600, height = round(600 * H), background = "transparent", res = 144)
  do.call(hexdraw, v[[n]]); dev.off()
  svglite::svglite(paste0("reverb_", n, ".svg"), width = 600/144, height = 600 * H / 144, bg = "transparent")
  do.call(hexdraw, v[[n]]); dev.off()
}
ragg::agg_png("preview.png", width = 1800, height = round(600 * H), background = "#E5E5E5", res = 144)
grid.newpage(); for (i in 1:3) { pushViewport(viewport(x = (i - .5) / 3, width = 1/3)); do.call(hexdraw, v[[i]]); popViewport() }
invisible(dev.off())
