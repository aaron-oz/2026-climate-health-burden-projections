# guide_facts.R: facts about the final summary tables quoted in the tables guide
# (docs/closeout-2026-12/summary-tables-guide.tex): file sizes, row counts, the values of
# every code column, and the worked examples. Output: guide_facts.txt beside the guide.
# Usage (repo root, emacs-r distrobox):
#   Rscript output/closeout-deck-2026-12/guide_facts.R <final_tables dir> <out file>
suppressPackageStartupMessages(library(data.table))
a <- commandArgs(TRUE); FT <- a[1]; OUT <- a[2]
rd <- function(p) fread(cmd = paste("zcat", shQuote(file.path(FT, p))))
sink(OUT)
cat("final tables:", FT, "\n\n")
fs <- list.files(FT, recursive = TRUE, full.names = TRUE)
sz <- data.table(file = sub(paste0(FT, "/"), "", fs), mb = file.size(fs) / 1e6)
sz[, dir := ifelse(grepl("/", file), sub("/.*", "", file), file)]
print(sz[, .(n_files = .N, total_mb = round(sum(mb), 1)), by = dir])
u <- fread(file.path(FT, "units.csv")); cat("\nunits.csv:\n"); print(head(u, 3)); print(u[unit_type == "location"][1:3]); print(u[unit_type == "group", .(unit, n_locations)])
cat("\nmain file names (first 3 of each type):\n"); print(head(list.files(file.path(FT, "main"), "^group_"), 3)); print(head(list.files(file.path(FT, "main"), "^location_"), 3))

m <- rd("main/group_World.csv.gz")
cat("\nmain/group_World rows:", nrow(m), " columns:", paste(names(m), collapse = ", "), "\n")
cat("ihme_deaths identical across scenarios (World, all, all, both)? ",
    m[cause == "all" & age == "all" & sex == "both" & measure == "deaths_heat", uniqueN(ihme_deaths), by = period][, all(V1 == 1)], "\n")
cat("diff_mean empty for ssp245? ", m[scenario == "ssp245", all(is.na(diff_mean))], "\n")
cat("n_years by period:\n"); print(unique(m[, .(period, n_years)]))
cat("ihme_deaths same for deaths and yll rows? ", m[cause == "all" & age == "all" & sex == "both" & scenario == "ssp245", uniqueN(ihme_deaths), by = period][, all(V1 == 1)], "\n")

# example 1: Sub-Saharan Africa, 65+, heat deaths, SSP5-8.5, 2041-2050
ssa <- rd("main/group_Sub-Saharan_Africa.csv.gz")
cat("\nExample 1, Sub-Saharan Africa, a65plus, both, all causes, deaths_heat, 2041-2050:\n")
print(ssa[period == "2041-2050" & cause == "all" & age == "a65plus" & sex == "both" & measure == "deaths_heat",
          .(scenario, mean, lower95, upper95, diff_mean, diff_lower95, diff_upper95, pop, rate = mean / pop * 1e5)])
# example 2: India heat difference (location 163)
cat("\nunits row for India:\n"); print(u[name == "India"])
ind <- rd(paste0("main/location_", u[name == "India"]$unit, ".csv.gz"))
cat("Example 2, India, all, all, both, deaths_heat, 2041-2050:\n")
print(ind[period == "2041-2050" & cause == "all" & age == "all" & sex == "both" & measure == "deaths_heat", .(scenario, mean, lower95, upper95, diff_mean, diff_lower95, diff_upper95)])

an <- rd("annual.csv.gz"); cat("\nannual rows:", nrow(an), " columns:", paste(names(an), collapse = ", "), "\n")
as <- rd("asr.csv.gz"); cat("asr rows:", nrow(as), " columns:", paste(names(as), collapse = ", "), "\n")
cat("Example 3, Colombia ASR cold, female, all causes, SSP2-4.5:\n"); col <- u[name == "Colombia"]$unit
print(as[unit == col & sex == "female" & cause == "all" & measure == "deaths_cold" & scenario == "ssp245", .(period, mean, lower95, upper95)])
h <- rd("historical.csv.gz"); cat("\nhistorical rows:", nrow(h), " columns:", paste(names(h), collapse = ", "), "\n")
print(h[, .(n = .N, with_interval = sum(!is.na(lower95))), by = .(unit_type, metric)])
print(h[unit == "World" & period == 2019 & metric == "count"])
v <- rd("vetting.csv.gz"); cat("\nvetting rows:", nrow(v), " columns:", paste(names(v), collapse = ", "), "\n")
cr <- rd("crossing.csv.gz"); cat("crossing rows:", nrow(cr), " columns:", paste(names(cr), collapse = ", "), "\n")
cat("crossing: rows where shares sum above 1:", cr[share_above_at_start + share_crossing_within + share_below_at_end > 1 + 1e-9, .N], "\n")
t <- rd("temperature.csv.gz"); cat("temperature rows:", nrow(t), " models:", uniqueN(t$model), " scenarios:", paste(unique(t$scenario), collapse = ","), " years:", paste(unique(t$year), collapse = ","), "\n")
print(t[, .(n_models = uniqueN(model)), by = scenario])
cat("\nrun_info.txt:\n"); cat(readLines(file.path(FT, "run_info.txt")), sep = "\n")
sink()
