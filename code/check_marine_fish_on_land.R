# =============================================================================
# How much of the marine fish value is on land cells?
# Rachel Neugarten
#
# Run this in a fresh R session, after section 8 of PA_ES_analysis.R. It only reads
# files that are already in the output folders, and changes none of them.
# It writes two small tables for each layer, and prints them:
#   1  where the global value and the PA (or KBA) value are: land or sea
#   2  the section 7 numbers, first for all cells and then (fish) for sea cells only
# =============================================================================

library(terra)

# Copy these paths from section 1 of the main scripts if you changed them
es_dir  <- "C:/Users/rneugarten/OneDrive - Wildlife Conservation Society/_WCS/GIS_WCS/EcosystemServices_ChaplinKramer/EcosystemServices_2km"
pa_out  <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/PA_ES_2026"
kba_out <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/KBA_ES_2026"

fish     <- "realized_marinefish_watson_2010_2014"
offshore <- "realized_coastalprotection_norm_offshore"

# The land and sea map made in section 8 of the PA script. It is used for the KBAs
# too, because it depends only on the ES rasters.
zone_file <- file.path(pa_out, "land_sea_zones.tif")

# Mark "inland" cells: those in a 10 x 10 km block where every cell is land. Fish value
# there cannot be real sea catch that is only slightly misplaced at the shoreline.
make_inland <- function() {
  z <- rast(zone_file)
  land <- classify(z, cbind(c(0, 1, 2, 3), c(0, 1, 0, 0)))
  blocks <- aggregate(land, 5, "min", na.rm = TRUE)
  crop(disagg(blocks, 5), z, filename = tempfile(fileext = ".tif"), datatype = "INT1U")
}

# layer          name of the ES raster
# frac_file      coverage raster from section 5 (all PAs or all KBAs)
# sea_test_file  coverage raster for the sea test, from section 8. If it does not exist
#                yet, sea cells are not divided into "in the test" and "left out".
check_layer <- function(layer, frac_file, sea_test_file, label) {
  message(label, ": ", layer, " ...")
  es <- rast(file.path(es_dir, paste0(layer, ".tif")))
  zone <- rast(zone_file)
  frac <- rast(frac_file)
  has_test <- file.exists(sea_test_file)
  in_test <- if (has_test) rast(sea_test_file) else frac
  for (r in list(zone, frac, in_test, inland)) compareGeom(es, r)

  # Add up area (n), value (x) and squared value (xx) in each kind of place, a strip
  # of rows at a time, for all cells and for the part inside sites
  places <- c("land, more than a shoreline error", "land, near the shore", "sea")
  g <- s <- t <- matrix(0, 3, 3, dimnames = list(places, c("n", "x", "xx")))
  for (row in seq(1, nrow(es), by = 200)) {
    n <- min(200, nrow(es) - row + 1)
    get <- function(r) values(r, mat = FALSE, row = row, nrows = n)
    x <- get(es)
    ok <- which(is.finite(x))
    if (length(ok) == 0) next
    x <- x[ok]
    w <- get(frac)[ok]
    wt <- pmin(get(in_test)[ok], w)
    place <- ifelse(get(zone)[ok] == 2, 3, ifelse(get(inland)[ok] == 1, 1, 2))
    for (p in unique(place)) {
      i <- place == p
      g[p, ] <- g[p, ] + c(sum(i), sum(x[i]), sum(x[i]^2))
      s[p, ] <- s[p, ] + c(sum(w[i]), sum(w[i] * x[i]), sum(w[i] * x[i]^2))
      t[p, ] <- t[p, ] + c(sum(wt[i]), sum(wt[i] * x[i]), sum(wt[i] * x[i]^2))
    }
  }

  # Table 1: where is the value?
  where <- data.frame(place = places,
                      pct_of_global_area = 100 * g[, "n"] / sum(g[, "n"]),
                      pct_of_global_value = 100 * g[, "x"] / sum(g[, "x"]),
                      pct_of_site_area = 100 * s[, "n"] / sum(s[, "n"]),
                      pct_of_site_value = 100 * s[, "x"] / sum(s[, "x"]))
  if (has_test) {
    # The test uses only sea cells for fish, but every mapped cell for the other layer
    rows <- if (layer == fish) 3 else 1:3
    used <- colSums(t[rows, , drop = FALSE])
    at_sea <- rbind(used, colSums(s[rows, , drop = FALSE]) - used)
    cells <- if (layer == fish) "sea" else "all cells"
    where <- rbind(where, data.frame(
      place = paste0("   ", cells, c(": sites used in the test", ": sites left out (Terrestrial)")),
      pct_of_global_area = NA, pct_of_global_value = NA,
      pct_of_site_area = 100 * at_sea[, 1] / sum(s[, "n"]),
      pct_of_site_value = 100 * at_sea[, 2] / sum(s[, "x"])))
  }

  # Table 2: the section 7 numbers
  numbers <- function(cells, rows) {
    a <- colSums(g[rows, , drop = FALSE]); b <- colSums(s[rows, , drop = FALSE])
    mean_a <- a[["x"]] / a[["n"]]; mean_b <- b[["x"]] / b[["n"]]
    data.frame(cells = cells,
               pct_of_global_ES_in_sites = 100 * b[["x"]] / a[["x"]],
               pct_of_service_area_in_sites = 100 * b[["n"]] / a[["n"]],
               ratio = mean_b / mean_a, global_mean = mean_a, site_mean = mean_b,
               global_sd = sqrt(a[["xx"]] / a[["n"]] - mean_a^2),
               site_sd = sqrt(b[["xx"]] / b[["n"]] - mean_b^2))
  }
  section_7 <- numbers("all cells (as in section 7)", 1:3)
  # The offshore layer is only mapped along coasts, so its shore cells belong there
  if (layer == fish) section_7 <- rbind(section_7, numbers("sea cells only", 3))

  row.names(where) <- NULL
  where[-1] <- round(where[-1], 2)
  cat("\n=====", label, "-", layer, "\n")
  print(where); cat("\n"); print(section_7, digits = 4)
  write.csv(where, file.path(pa_out, paste0("check_land_sea_", label, "_", layer, "_where.csv")), row.names = FALSE)
  write.csv(section_7, file.path(pa_out, paste0("check_land_sea_", label, "_", layer, "_numbers.csv")), row.names = FALSE)
  invisible(list(where = where, section_7 = section_7))
}

inland <- make_inland()

# Protected areas and OECMs
pa_frac <- file.path(pa_out, "PA_fraction.tif")
pa_sea  <- file.path(pa_out, "PA_fraction_sea_test.tif")
check_layer(fish, pa_frac, pa_sea, "PA")
check_layer(offshore, pa_frac, pa_sea, "PA")

# KBAs. This works before the new KBA section 8 has been run. Run it again afterwards
# to see the sea cells divided into "in the test" and "left out".
kba_frac <- file.path(kba_out, "KBA_fraction_grid1.tif")
kba_sea  <- file.path(kba_out, "KBA_fraction_sea_test.tif")
check_layer(fish, kba_frac, kba_sea, "KBA")
check_layer(offshore, kba_frac, kba_sea, "KBA")
