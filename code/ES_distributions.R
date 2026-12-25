# =============================================================================
# How patchy is each ecosystem service (ES)?
# Rachel Neugarten
#
# For each ES raster: a histogram of its values, and a few numbers describing how
# much of the total value is packed into a small part of the mapped area.
# It only reads the rasters. Results go to a new folder (out_dir).
#
# HOW TO RUN: check the paths in section 1, then run the whole script.
# Needs about 8 GB of free memory.
# =============================================================================


# 1. SETTINGS -----------------------------------------------------------------

library(terra)   # the only package needed

es_dir  <- "C:/Users/rneugarten/OneDrive - Wildlife Conservation Society/_WCS/GIS_WCS/EcosystemServices_ChaplinKramer/EcosystemServices_2km"
pa_out  <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/PA_ES_2026"
out_dir <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/ES_distributions"

# Left out because it is the same data as coastalprotection_norm_onshore
drop_layers <- c("realized_coastalprotection_norm")

# Marine fish uses sea cells only, as in the main results. The land and sea map was
# made in section 8 of the PA script (2 = sea).
fish      <- "realized_marinefish_watson_2010_2014"
zone_file <- file.path(pa_out, "land_sea_zones.tif")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(zone_file)) stop("land_sea_zones.tif not found. Check pa_out")


# 2. FUNCTION: describe one raster --------------------------------------------

# Histogram bars: value divided by the layer's own average, 4 bars per factor of 10
breaks <- 10^seq(-3, 4, by = 0.25)

describe_layer <- function(file) {
  name <- tools::file_path_sans_ext(basename(file))
  message(name, " ...")
  r <- rast(file)
  x <- as.numeric(values(r, mat = FALSE))
  ok <- is.finite(x)
  if (name == fish) {
    zone <- rast(zone_file)
    compareGeom(r, zone)
    ok <- ok & values(zone, mat = FALSE) %in% 2
  }
  x <- sort(x[ok], decreasing = TRUE)      # richest cells first
  n <- length(x)
  if (n == 0 || sum(x) <= 0) stop("No values above 0 in ", name)
  running <- cumsum(x) / sum(x)            # share of value in the richest cells so far
  area_for <- function(p) 100 * which(running >= p)[1] / n

  stats <- data.frame(
    service = name,
    mapped_cells = n,
    pct_zero = 100 * mean(x == 0),
    mean = mean(x),
    median = median(x),
    max_div_mean = x[1] / mean(x),
    sd_div_mean = sqrt(mean((x - mean(x))^2)) / mean(x),
    pct_area_with_half_of_value = area_for(0.5),
    pct_area_with_90pct_of_value = area_for(0.9),
    pct_value_in_richest_1pct_of_area = 100 * running[ceiling(n / 100)])

  # Share of the area, and share of the value, in each histogram bar (zeros left out).
  # Values beyond either end of the axis are counted in the end bars.
  above0 <- x[x > 0]
  bar <- factor(findInterval(above0 / mean(x), breaks, all.inside = TRUE),
                levels = seq_len(length(breaks) - 1))
  area <- 100 * tabulate(bar, nlevels(bar)) / n
  value <- tapply(above0, bar, sum)
  value[is.na(value)] <- 0
  list(stats = stats, area = area, value = 100 * as.numeric(value) / sum(x))
}


# 3. RUN ALL THE RASTERS ------------------------------------------------------

es_files <- list.files(es_dir, pattern = "\\.tif$", ignore.case = TRUE, full.names = TRUE)
es_files <- es_files[!tools::file_path_sans_ext(basename(es_files)) %in% drop_layers]
message(length(es_files), " ES rasters found (expected 23)")
if (length(es_files) == 0) stop("No .tif files found. Check es_dir")

results <- lapply(es_files, function(f) { out <- describe_layer(f); gc(); out })

# Table, patchiest first
stats <- do.call(rbind, lapply(results, function(d) d$stats))
o <- order(stats$pct_area_with_90pct_of_value)
stats <- stats[o, ]
results <- results[o]
write.csv(stats, file.path(out_dir, "ES_patchiness.csv"), row.names = FALSE)
print(stats[, c("service", "pct_zero", "sd_div_mean", "pct_area_with_90pct_of_value",
                "pct_value_in_richest_1pct_of_area")], digits = 3, row.names = FALSE)


# 4. FIGURES ------------------------------------------------------------------

label <- sub("_Modelled_Total_Dollar_Value", " (deciles)", sub("^realized_", "", stats$service))
blue <- "#257de0"; orange <- "#f47230"; grey <- "#666666"

# Figure 1: one histogram per service, patchiest first
n_col <- 4
n_row <- ceiling((length(results) + 1) / n_col)   # one extra panel for the key
png(file.path(out_dir, "ES_histograms.png"), width = 3000, height = 560 * n_row, res = 200)
par(mfrow = c(n_row, n_col), mar = c(3.6, 3.6, 3, 0.8), mgp = c(2.2, 0.6, 0),
    las = 1, col.axis = grey, col.lab = grey, fg = "grey80")
left <- log10(breaks[-length(breaks)]); right <- log10(breaks[-1])
for (i in seq_along(results)) {
  d <- results[[i]]
  plot(NA, xlim = c(-3, 4), ylim = c(0, max(d$area, d$value) * 1.05), xaxt = "n", bty = "l",
       xlab = "value / average", ylab = "% of area or value")
  axis(1, at = c(-2, 0, 2, 4), labels = c("0.01", "1", "100", "10,000"))
  rect(left, 0, right, d$area, col = blue, border = "white")
  lines(c(-3, left, 4), c(0, d$value, tail(d$value, 1)), type = "s", col = orange, lwd = 2)
  title(main = paste0(label[i], "\n", round(stats$pct_zero[i]), "% of area is zero (not drawn)"),
        cex.main = 0.95, font.main = 1)
}
plot.new()
legend("center", bty = "n", cex = 1.2, text.col = "grey20", legend = c("share of mapped area", "share of total value"),
       fill = c(blue, NA), border = NA, col = c(NA, orange), lty = c(NA, 1), lwd = c(NA, 2))
dev.off()

# Figure 2: all services compared
y <- rev(seq_along(label))
pct <- stats$pct_area_with_90pct_of_value
png(file.path(out_dir, "ES_patchiness.png"), width = 2000, height = 1500, res = 200)
par(mar = c(4.5, 16, 2.5, 2), mgp = c(2.8, 0.7, 0), las = 1, col.axis = "grey20", col.lab = grey, fg = "grey80")
plot(pct, y, xlim = c(0, 100), yaxt = "n", ylab = "", bty = "n", pch = 19, col = blue, cex = 1.3,
     xlab = "% of the mapped area that holds 90% of the value")
segments(0, y, pct, y, col = blue, lwd = 2)
text(pct, y, ifelse(pct < 10, signif(pct, 2), round(pct)), pos = 4, cex = 0.8, col = "grey20")
axis(2, at = y, labels = label, tick = FALSE, cex.axis = 0.8)
title(main = "Shorter line = patchier service", font.main = 1, cex.main = 1, adj = 0)
dev.off()

message("Finished. The table and two figures are in ", out_dir)


# HOW TO READ THE RESULTS
# * pct_area_with_90pct_of_value is the main number. If a service were spread evenly,
#   90% of its value would need 90% of the area. The smaller it is, the patchier.
# * Histograms: blue is where the area is, orange is where the value is. If they
#   overlap, most places matter. If orange sits far to the right of blue, a few very
#   rich cells hold most of the value. The horizontal axis goes up in multiples,
#   because on an ordinary axis most of these layers would be a single bar.
# * Every number uses only the cells where that service is mapped, zeros included.
# * Reef tourism is in deciles (ranks), not dollars, so it looks less patchy than it
#   really is. Do not compare it with the others.
# * None of this shows WHERE the rich cells are. Rich cells in one cluster make the
#   randomization test vary much more than the same cells scattered around the world.
