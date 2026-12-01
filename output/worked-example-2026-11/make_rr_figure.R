# make_rr_figure.R: the risk-curve figure for the worked example
# (docs/methodology/worked-example-2026-11/worked-example.tex): relative risk of death from
# ischemic heart disease by daily temperature in the two temperature zones of the example
# cells (zone 15, the Bogota cell; zone 28, the Barranquilla cell). Each of the 500 draws of
# the curve is divided by its value at that draw's own TMREL (Colombia, 2022), which is the
# rescaled RR that enters the PAF; the figure shows the mean over draws and the 2.5th to
# 97.5th percentile band, the draw-0 TMREL, and the range of the cell's daily temperatures in
# 2022 under ACCESS-CM2, SSP2-4.5.
# Usage (repo root, emacs-r distrobox):
#   Rscript output/worked-example-2026-11/make_rr_figure.R <run root> <out pdf>
#   run root: as for trace_colombia_2022.R (data/erf/cache, data/tmrel/derived_cache,
#             data/temperature/cckp)
suppressPackageStartupMessages({library(data.table); library(ggplot2)})
a <- commandArgs(TRUE); R <- a[1]; OUT <- a[2]
CAUSE <- "cvd_ihd"; MODEL <- "access-cm2-r1i1p1f1"
PIX <- c("546184" = 15L, "582181" = 28L)   # Bogota cell, Barranquilla cell (trace_colombia_2022.txt)
LAB <- c("15" = "Zone 15 (Bogotá cell)", "28" = "Zone 28 (Barranquilla cell)")

erf <- setDT(readRDS(file.path(R, "data/erf/cache/erf_curves_draws_N500.rds")))[acause == CAUSE & zone %in% PIX]
tm <- setDT(readRDS(file.path(R, "data/tmrel/derived_cache/125_2022_N500.rds"))$tmrel)[zone %in% PIX]
stopifnot(tm[zone == 15 & draw == 0, tmrel] == 230, tm[zone == 28 & draw == 0, tmrel] == 269)
ref <- merge(erf, tm, by.x = c("zone", "draw", "daily_temp"), by.y = c("zone", "draw", "tmrel"))[, .(zone, draw, rr_ref = rr)]
e <- merge(erf, ref, by = c("zone", "draw"))[, rrs := rr / rr_ref]
s <- e[, .(mean = mean(rrs), lo = quantile(rrs, 0.025, names = FALSE), hi = quantile(rrs, 0.975, names = FALSE)), by = .(zone, daily_temp)]
s[, `:=`(T = daily_temp / 10, Z = factor(LAB[as.character(zone)], LAB))]

t <- setDT(readRDS(file.path(R, sprintf("data/temperature/cckp/125/%s-ssp245/daily_temp_2022.rds", MODEL))))[pixel_id %in% as.integer(names(PIX))]
rng <- t[, .(tmin = min(daily_temp), tmax = max(daily_temp)), by = pixel_id][, zone := PIX[as.character(pixel_id)]]
rng[, Z := factor(LAB[as.character(zone)], LAB)]
tz <- tm[draw == 0][, `:=`(T = tmrel / 10, Z = factor(LAB[as.character(zone)], LAB))]
print(rng); print(tz)
s <- s[T >= 4 & T <= 36]

navy <- "#002244"; blue <- "#004A77"; band <- "#9CC3DA"; grey <- "#D5DAE0"
g <- ggplot(s) +
  geom_rect(data = rng, aes(xmin = tmin, xmax = tmax, ymin = -Inf, ymax = Inf), fill = grey, alpha = 0.6, inherit.aes = FALSE) +
  geom_hline(yintercept = 1, color = "#6B7480", linewidth = 0.3) +
  geom_ribbon(aes(T, ymin = lo, ymax = hi), fill = band, alpha = 0.7) +
  geom_line(aes(T, mean), color = navy, linewidth = 0.7) +
  geom_vline(data = tz, aes(xintercept = T), linetype = "dashed", color = blue, linewidth = 0.4) +
  facet_wrap(~Z, nrow = 1) +
  scale_x_continuous(breaks = seq(5, 35, 5)) +
  labs(x = "Daily mean temperature (°C)", y = "Relative risk, ischemic heart disease") +
  theme_minimal(base_size = 9, base_family = "sans") +
  theme(panel.grid.minor = element_blank(), strip.text = element_text(hjust = 0, face = "bold", color = navy),
        plot.margin = margin(4, 8, 4, 4))
dir.create(dirname(OUT), recursive = TRUE, showWarnings = FALSE)
ggsave(OUT, g, width = 6.3, height = 2.6, device = cairo_pdf)
cat("wrote", OUT, "\n")
