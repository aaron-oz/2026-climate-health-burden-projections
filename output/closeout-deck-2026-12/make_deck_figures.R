# make_deck_figures.R: the simplified figures for the close-out summary deck
# (docs/meetings/closeout-2026-12/closeout-summary-slides.tex), for a non-technical
# audience. Every number comes from the final summary tables (final pass of 2026-11-22),
# through the report's tidy file (output/report-multimodel-2026-11/final_to_tidy.R)
# and, for age-standardized rates, the final asr.csv.gz directly.
# Heat and cold colors are the report's light-theme pair (checked with the dataviz
# validator on 2026-11-06 against #ffffff). Figures are saved at the size they are shown
# on a 16:9 beamer slide, so fonts print at true size.
# Usage (repo root, emacs-r distrobox):
#   Rscript output/closeout-deck-2026-12/make_deck_figures.R <tidy_common.rds> <final_tables dir> <shapefile.shp> <out dir>
suppressPackageStartupMessages({library(data.table); library(ggplot2); library(patchwork); library(sf); library(scales)})
setDTthreads(4)
a <- commandArgs(TRUE); TIDY <- a[1]; FT <- a[2]; SHP <- a[3]; OUT <- a[4]
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
x <- readRDS(TIDY); tot <- x$tot; age <- x$age

INK <- "#1A1A1A"; SOFT <- "#4D5560"; GRID <- "#E3E7EC"; HEAT <- "#C2410C"; COLD <- "#2563EB"; ZERO <- "#8A93A0"
DEC3 <- c("2022-2030", "2031-2040", "2041-2050")
th <- theme_minimal(base_size = 8, base_family = "sans") + theme(
  text = element_text(color = INK), axis.text = element_text(color = SOFT), strip.text = element_text(color = INK, hjust = 0, size = rel(1.05)),
  panel.grid.major = element_line(color = GRID, linewidth = 0.3), panel.grid.minor = element_blank(),
  legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.margin = margin(0, 0, 0, 0),
  plot.margin = margin(4, 8, 4, 4), panel.spacing = unit(14, "pt"))
sv <- function(name, g, w, h) ggsave(file.path(OUT, paste0(name, ".pdf")), g, width = w, height = h, device = cairo_pdf, bg = "white")
HC <- c(deaths_heat = "Heat", deaths_cold = "Cold")

# 1. World deaths per year by decade, SSP2-4.5, heat and cold, mean and 95% interval
d1 <- tot[unit == "World" & scenario == "ssp245" & period %in% DEC3 & measure %in% names(HC)]
d1[, M := factor(HC[measure], HC)]
g1 <- ggplot(d1, aes(period, mean, fill = M)) +
  geom_col(width = 0.6) + geom_errorbar(aes(ymin = lower95, ymax = upper95), width = 0.12, linewidth = 0.4, color = INK) +
  geom_text(aes(y = upper95, label = comma(mean / 1e3, accuracy = 1)), vjust = -0.6, size = 2.6, color = INK) +
  facet_wrap(~M, scales = "free_y") + scale_fill_manual(values = c(Heat = HEAT, Cold = COLD), guide = "none") +
  scale_y_continuous(labels = label_number(scale = 1e-3, big.mark = ","), expand = expansion(mult = c(0, 0.12)), limits = c(0, NA)) +
  scale_x_discrete(labels = function(v) sub("-20(\\d\\d)$", "-\\1", v)) +
  labs(x = NULL, y = "Deaths per year (thousands)") + th + theme(panel.grid.major.x = element_blank())
sv("deck_world_decades", g1, 4.9, 1.95)

# 2. Crude against age-standardized rate, world, SSP2-4.5, by decade
asr <- fread(cmd = paste0("zcat ", file.path(FT, "asr.csv.gz"), " | grep -E '^(source|projection,ssp245,group,World,)'"))
asr <- asr[sex == "both" & cause == "all" & measure %in% names(HC) & period %in% DEC3, .(period, measure, rate = mean, kind = "Age-standardized")]
cr <- d1[, .(period, measure, rate = rate_mean, kind = "Crude (as counted)")]
d2 <- rbind(cr, asr)[, `:=`(M = factor(HC[measure], HC), kind = factor(kind, c("Crude (as counted)", "Age-standardized")))]
g2 <- ggplot(d2, aes(period, rate, group = kind, linetype = kind, color = M)) +
  geom_line(linewidth = 0.7) + geom_point(aes(shape = kind), size = 2.2, fill = "white") +
  geom_text(data = d2[period == "2041-2050"], aes(label = sprintf("%.1f", rate)), hjust = -0.35, size = 2.5, color = INK, show.legend = FALSE) +
  facet_wrap(~M, scales = "free_y") + scale_color_manual(values = c(Heat = HEAT, Cold = COLD), guide = "none") +
  scale_shape_manual(values = c(16, 21)) + scale_linetype_manual(values = c("solid", "22")) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  scale_x_discrete(labels = function(v) sub("-20(\\d\\d)$", "-\\1", v), expand = expansion(add = c(0.4, 0.7))) +
  guides(shape = guide_legend(override.aes = list(color = INK, linetype = c("solid", "22"))), linetype = "none") +
  labs(x = NULL, y = "Per 100,000 people per year") + th + theme(panel.grid.major.x = element_blank())
sv("deck_crude_vs_asr", g2, 4.9, 1.95)

# 3. Difference from SSP2-4.5, world, 2041-2050, heat, cold and both, mean and 95% interval
SC <- c(ssp126 = "SSP1-2.6 (lower emissions)", ssp370 = "SSP3-7.0 (higher)", ssp585 = "SSP5-8.5 (highest)")
M3 <- c(deaths_heat = "Heat", deaths_cold = "Cold", deaths_nonopt = "Heat + cold")
d3 <- tot[unit == "World" & period == "2041-2050" & scenario %in% names(SC) & measure %in% names(M3)]
d3[, `:=`(S = factor(SC[scenario], rev(SC)), M = factor(M3[measure], M3))]
g3 <- ggplot(d3, aes(diff_mean, S, color = M)) + geom_vline(xintercept = 0, color = ZERO, linewidth = 0.4) +
  geom_errorbar(aes(xmin = diff_lower95, xmax = diff_upper95), width = 0, linewidth = 0.6, orientation = "y") + geom_point(size = 2.2) +
  facet_wrap(~M) + scale_color_manual(values = c(Heat = HEAT, Cold = COLD, `Heat + cold` = INK), guide = "none") +
  scale_x_continuous(labels = label_number(scale = 1e-3, big.mark = ",", style_positive = "plus")) +
  labs(x = "Deaths per year compared with SSP2-4.5, 2041-2050 (thousands)", y = NULL) + th + theme(panel.grid.major.y = element_blank())
sv("deck_scenario_diff", g3, 4.9, 1.65)

# 4. Crude rates by World Bank region, SSP2-4.5, 2041-2050
REG <- c("South Asia", "Middle East, North Africa, Afghanistan & Pakistan", "East Asia & Pacific", "Latin America & Caribbean",
         "Sub-Saharan Africa", "Europe & Central Asia", "North America")
SHORT <- c("Middle East, North Africa, Afghanistan & Pakistan" = "Middle East, N. Africa,\nAfghanistan & Pakistan")
d4 <- tot[unit %in% REG & scenario == "ssp245" & period == "2041-2050" & measure %in% names(HC)]
d4[, `:=`(M = factor(HC[measure], HC), R = factor(ifelse(unit %in% names(SHORT), SHORT[unit], unit),
                                                   rev(ifelse(REG %in% names(SHORT), SHORT[REG], REG))))]
g4 <- ggplot(d4, aes(rate_mean, R, fill = M)) + geom_col(width = 0.62) +
  geom_errorbar(aes(xmin = rate_lower95, xmax = rate_upper95), width = 0.18, linewidth = 0.35, color = INK, orientation = "y") +
  facet_wrap(~M, scales = "free_x") + scale_fill_manual(values = c(Heat = HEAT, Cold = COLD), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.05)), limits = c(0, NA)) +
  labs(x = "Deaths per 100,000 people per year, SSP2-4.5, 2041-2050", y = NULL) + th + theme(panel.grid.major.y = element_blank())
sv("deck_regions", g4, 4.9, 1.95)

# 5. Maps of crude rates, SSP2-4.5, 2041-2050, side by side
s <- st_read(SHP, quiet = TRUE); s <- s[s$level == 3, c("loc_id")]
s <- suppressWarnings(st_simplify(st_transform(s, "+proj=robin"), dTolerance = 15000, preserveTopology = TRUE))
r <- tot[unit_type == "location" & scenario == "ssp245" & period == "2041-2050" & measure %in% names(HC), .(loc_id = location_id, measure, rate = rate_mean)]
sm <- merge(s, as.data.frame(dcast(r, loc_id ~ measure, value.var = "rate")), by = "loc_id", all.x = TRUE)
one_map <- function(col, hue, ttl) ggplot(sm) + geom_sf(aes(fill = .data[[col]]), color = "white", linewidth = 0.05) +
  scale_fill_gradient(low = "#F4F5F8", high = hue, na.value = "#D8DCE2", name = NULL, limits = c(0, NA)) + labs(title = ttl) +
  th + theme(panel.grid.major = element_blank(), axis.text = element_blank(), legend.position = "bottom", legend.justification = "center",
             legend.key.width = unit(28, "pt"), legend.key.height = unit(6, "pt"), plot.title = element_text(size = rel(1.05)))
g5 <- one_map("deaths_heat", HEAT, "Heat deaths per 100,000 per year") + one_map("deaths_cold", COLD, "Cold deaths per 100,000 per year")
ggsave(file.path(OUT, "deck_maps.png"), g5, width = 5.4, height = 2.0, dpi = 330, bg = "white")

# numbers quoted on the slides, for checking against the slide text
age_sh <- merge(age[unit == "World" & scenario == "ssp245" & period %in% DEC3 & grepl("^a65plus", slice) & measure %in% names(HC), .(s65 = sum(mean)), by = .(period, measure)],
                d1[, .(period, measure, all = mean)])[, share65 := s65 / all]
sink(file.path(OUT, "deck_numbers.txt"))
cat("World, SSP2-4.5, deaths per year (mean, 95%):\n"); print(d1[, .(period, measure, mean, lower95, upper95, rate_mean)])
cat("\nWorld, SSP2-4.5, age-standardized rates:\n"); print(asr)
cat("\nWorld, 2041-2050, difference from SSP2-4.5:\n"); print(d3[, .(scenario, measure, ratio, diff_mean, diff_lower95, diff_upper95, models_above_ref)])
cat("\nRegions, SSP2-4.5, 2041-2050, crude rates:\n"); print(d4[, .(unit, measure, rate_mean, rate_lower95, rate_upper95, mean)])
cat("\nWorld, SSP2-4.5, share of deaths at ages 65+:\n"); print(age_sh)
sink()
cat("deck figures done\n")
