# Rain and flow over winter 2000-01, and their cross-correlation profiles, for a size-matched pair.
# Usage: Rscript concept.R <examples csv> <out png>
suppressMessages({library(data.table); library(ggplot2); library(patchwork); library(reverbr)})
a <- commandArgs(TRUE)
FONT <- "Charter"; INK <- "#1A1A1A"; MID <- "#555555"; BLUE <- "#2563FF"; MOON <- "#7FA0FF"; RULE <- "#D0D0D0"
th <- theme_minimal(base_size = 12, base_family = FONT) + theme(plot.background = element_rect(fill = "white", colour = NA),
  panel.grid.major = element_line(colour = "#EEEEEE", linewidth = .3), panel.grid.minor = element_blank(),
  text = element_text(colour = INK), axis.text = element_text(colour = MID), strip.text = element_text(colour = INK, size = 12, hjust = 0),
  plot.margin = margin(8, 10, 8, 8), plot.title = element_text(family = FONT, size = 14, colour = INK, hjust = 0))
ex <- fread(a[1])[station == 50005]
ex[, river := factor(fifelse(station == 50005, "West Okement at Vellake", "Ewelme Brook at Ewelme"), c("West Okement at Vellake", "Ewelme Brook at Ewelme"))]
ex[, day := as.integer(date - min(date)), by = station]
ex[, flow_s := flow_m3s / max(flow_m3s), by = station][, rain_s := rain_mm / max(rain_mm), by = station]
g1a <- ggplot(ex, aes(day)) + geom_col(aes(y = rain_s), fill = MOON, width = .9) + geom_line(aes(y = flow_s), colour = INK, linewidth = .7) +
  labs(x = "day, winter 2000–01", y = "rain (bars) and flow (line), scaled") + ggtitle("Two time series") + th
p <- suppressMessages(ccf_profiles(as.data.frame(ex), flow_m3s ~ rain_mm, unit = "river", time = "day", lag_max = 10))
g1b <- ggplot(as.data.table(p), aes(lag, r)) + geom_hline(yintercept = 0, colour = RULE) + geom_col(fill = BLUE, width = .7) +
  labs(x = "lag k (days)", y = "r(k)") + ggtitle("Their coupling at each time lag") + th
arr <- ggplot() + annotate("text", x = 0, y = 0, label = "\u2192", size = 12, family = FONT, colour = INK) + theme_void()
ggsave(a[2], (g1a | arr | g1b) + plot_layout(widths = c(1.35, .22, 1)), width = 9, height = 3.2, dpi = 130, bg = "white", device = ragg::agg_png)
