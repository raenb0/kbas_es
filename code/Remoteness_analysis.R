# =============================================================================
# Are KBAs and protected areas / OECMs ("PAs" below) in more remote places?
# Rachel Neugarten
#
# THEORY: KBAs and PAs hold less of the services people use directly (pollination,
# grazing, fuelwood ...) because they are in more remote places.
# The script asks two questions, for land only:
#   A. Are there fewer people IN and NEAR KBAs and PAs than elsewhere?   (sections 5-6)
#   B. Compared with land that has a similar number of people, do they still hold
#      less of each service? If not, population can account for the gap.  (section 7)
#
# HOW TO RUN: work down the file one section at a time.
#   Section 1  Settings               edit paths here, nowhere else
#   Section 2  Functions              run once per R session, no output
#   Section 3  Load sites and land    a few minutes
#   Section 4  Population maps        slow, once only (results are saved)
#   Section 5  Compare populations    a few minutes
#   Section 6  Randomization test     slow; four runs (each result is saved)
#   Section 7  Services at equal population   a few minutes
# If you close R, run sections 1-4 again and carry on from where you were. Finished
# steps are loaded from disk. If you change an input, or a setting other than
# nearby_km, delete the files in out_dir first (or use a new out_dir).
# Needs about 10 GB of free memory: close other programs, and start with a fresh R session.
#
# IT USES FILES MADE BY SECTION 8 of KBA_ES_analysis.R and PA_ES_analysis.R. They are
# only read, never changed.
#
# METHOD
# * LandScan holds the NUMBER of people in each cell of about 1 km. The numbers are
#   added up (not averaged) into the 2 km cells of the ES rasters, so that no one is
#   lost or counted twice. Section 4 checks the world total before and after.
# * Few people INSIDE a site does not make it remote: a park beside a city also has
#   few residents. So people within `nearby_km` of each cell are counted as well.
#   This is the better measure of remoteness. Distances are true distances on the
#   globe, and the count includes people inside the site.
# * A few city cells hold a large part of the people, so averages say little about a
#   typical place. Medians and the % of area that is sparsely populated are given too.
# * "Service land" = cells where at least one land service has data. This is the land
#   the ES results are based on. It leaves out most cities and farmland, which would
#   make almost any natural area look remote. "All land" is shown for information.
# =============================================================================


# 1. SETTINGS -----------------------------------------------------------------

library(terra)   # the only package needed

gis_dir <- "C:/Users/rneugarten/OneDrive - Wildlife Conservation Society/_WCS/GIS_WCS"
pop_dir <- file.path(gis_dir, "Population_Landscan")
pop_name <- "lspop2017"      # a .tif, or an Esri grid folder with this name
es_dir  <- file.path(gis_dir, "EcosystemServices_ChaplinKramer/EcosystemServices_2km")

# Results folders of the two earlier scripts, and a new one for this script
kba_out <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/KBA_ES_2026"
pa_out  <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/PA_ES_2026"
out_dir <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/Remoteness"

nearby_km <- 50         # "near" = within this distance (25 or more)
sparse_per_km2 <- 1     # "sparsely populated" = fewer people per km2 than this
n_random <- 999         # number of random maps in section 6
region_km <- 1000       # size of the regions in sections 6 and 7

# Layers left out of section 7: a duplicate, and the marine layers
skip_layers <- c("realized_coastalprotection_norm",
                 "realized_marinefish_watson_2010_2014",
                 "realized_coastalprotection_barrierreef",
                 "realized_coastalprotection_norm_offshore",
                 "realized_reeftourism_Modelled_Total_Dollar_Value")
# Layers made WITHOUT population data or distance to towns (Chaplin-Kramer et al. 2022,
# Supplementary Note 1). All the others use one or the other. Parts of names are enough.
no_population_inside <- "pollination|grazing|Vulnerable_C|moisture"

zone_file   <- file.path(pa_out, "land_sea_zones.tif")
group_files <- c(KBAs = file.path(kba_out, "KBA_groups_land.rds"),
                 PAs  = file.path(pa_out, "PA_groups_land.rds"))
test_dir <- file.path(out_dir, "random_tests")
dir.create(test_dir, recursive = TRUE, showWarnings = FALSE)
terraOptions(progress = 0)


# 2. FUNCTIONS ----------------------------------------------------------------

# Find LandScan, whether it is a .tif or an Esri grid (a folder of .adf files)
find_population <- function(folder, name) {
  if (!dir.exists(folder)) stop("Folder not found: ", folder)
  all <- list.files(folder, recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
  stem <- tolower(sub("\\.tiff?$", "", basename(all), ignore.case = TRUE))
  is_tif  <- grepl("\\.tiff?$", all, ignore.case = TRUE)
  is_grid <- file.exists(file.path(all, "hdr.adf"))
  hit <- c(all[is_tif & stem == tolower(name)], all[is_grid & stem == tolower(name)])
  if (length(hit) == 0) {
    stop("No raster called ", name, " in ", folder, ". Rasters found there: ",
         paste(basename(all[is_tif | is_grid]), collapse = ", "))
  }
  message("Population raster: ", hit[1])
  hit[1]
}

# Add people up into the cells of `template`, in strips to save memory
add_up_people <- function(pop, filename, strip = 200) {
  starts <- seq(1, nrow(template), by = strip)
  files <- file.path(tempdir(), paste0("people_strip_", seq_along(starts), ".tif"))
  pb <- txtProgressBar(max = length(starts), style = 3)
  for (i in seq_along(starts)) {
    last <- min(starts[i] + strip - 1, nrow(template))
    e <- ext(xmin(template), xmax(template),
             yFromRow(template, last) - yres(template) / 2, yFromRow(template, starts[i]) + yres(template) / 2)
    tile <- rast(e, nrows = last - starts[i] + 1, ncols = ncol(template), crs = crs(template))
    project(pop, tile, method = "sum", filename = files[i], datatype = "FLT4S", overwrite = TRUE)
    setTxtProgressBar(pb, i)
  }
  close(pb)
  merge(sprc(files), filename = filename, datatype = "FLT4S", overwrite = TRUE)
  unlink(files)
}

# Number of people within `km` of the centre of each cell. `m` is a matrix of people in
# lon/lat cells (north at the top), `lat` the latitude of each row, `deg` the cell size.
people_within <- function(m, lat, deg, km, wraps) {
  rad <- pi / 180
  nc <- ncol(m)
  reach <- ceiling(km / (deg * 111)) + 1          # rows to look up and down
  out <- matrix(0, nrow(m), nc)
  # Running totals along each row, with the row repeated on both sides so that the
  # count carries on across the 180 degree line
  running <- function(j) {
    side <- if (wraps) m[j, ] else numeric(nc)
    cumsum(c(0, side, m[j, ], side))
  }
  for (j in seq_len(nrow(m))) {                   # row the people are in
    if (!any(m[j, ] > 0)) next
    total <- running(j)
    for (i in max(1, j - reach):min(nrow(m), j + reach)) {   # row the cell is in
      a <- lat[i] * rad; b <- lat[j] * rad
      cos_dlon <- (cos(km / 6371) - sin(a) * sin(b)) / (cos(a) * cos(b))
      if (cos_dlon > 1) next                      # this row is too far away
      half <- min(floor(acos(max(cos_dlon, -1)) / (deg * rad) + 1e-9), (nc - 1) %/% 2)
      centre <- nc + seq_len(nc)
      out[i, ] <- out[i, ] + total[centre + half + 1] - total[centre - half]
    }
  }
  out
}

# Median of x where each cell counts in proportion to w. `o` is order(x).
weighted_median <- function(x, w, o) {
  running <- cumsum(w[o])
  x[o][which(running >= running[length(running)] / 2)[1]]
}

# The four measures, for the cells in `population`
measures <- function(d) {
  cbind(people_per_km2 = d$here,
        pct_area_sparse = 100 * (d$here < sparse_per_km2),
        people_nearby = d$near,
        pct_area_sparse_nearby = 100 * (d$near < sparse_nearby))
}

# Randomization test. The same method as run_random_test() in the KBA and PA scripts:
# each group of touching site cells keeps its size and shape and is moved to a random
# place on service land. Here the four population measures are compared, all using the
# same 999 random maps.
#   max_move_km = Inf   sites can go anywhere on service land
#   max_move_km = 1000  each group stays within 1000 km of its real place
run_remoteness_test <- function(set, max_move_km = Inf) {
  label <- if (is.finite(max_move_km)) paste0("within_", max_move_km, "km") else "anywhere"
  out_file <- file.path(test_dir, paste0(set, "__", label, "__", nearby_km, "km.csv"))
  if (file.exists(out_file)) {
    message(set, " (", label, "): already done")
    return(invisible(read.csv(out_file)))
  }
  message(set, " (", label, "): running ...")
  set.seed(1)   # so that a repeat gives the same answer

  nr <- nrow(template); nc <- ncol(template)
  steps <- round(max_move_km / cell_km)
  mapped <- land
  is_mapped <- logical(ncell(template))
  is_mapped[mapped] <- TRUE
  x <- measures(population)
  global_mean <- colMeans(x)

  # Site cells on service land, sorted by group
  k <- readRDS(group_files[[set]])
  k <- k[is_mapped[k$cell], ]
  k <- k[order(k$group), ]
  g <- match(k$group, unique(k$group))
  size <- tabulate(g)
  first <- cumsum(c(1, size))[seq_along(size)]
  group_area <- rowsum(k$w, g)[, 1]
  total_area <- sum(group_area)
  site_mean <- colSums(k$w * x[match(k$cell, mapped), ]) / total_area

  # Runs: neighbouring cells in the same row and group with the same coverage
  cell <- k$cell
  n <- length(cell)
  new_run <- c(TRUE, diff(cell) != 1 | diff(g) != 0 | diff(k$w) != 0) | (cell - 1) %% nc == 0
  run_start <- which(new_run)
  run_len <- diff(c(run_start, n + 1))
  run_g <- g[run_start]
  run_w <- k$w[run_start]
  run_row <- (cell[run_start] - 1) %/% nc + 1
  run_col <- (cell[run_start] - 1) %% nc + 1
  rm(k, g, new_run, run_start)

  # Running totals: service land cells so far, and each measure over those cells
  total_n <- c(0L, cumsum(is_mapped))
  total_x <- lapply(seq_len(ncol(x)), function(j) c(0, cumsum(x[, j])))
  names(total_x) <- colnames(x)
  rm(x); invisible(gc())

  random_mean <- matrix(NA_real_, n_random, length(total_x), dimnames = list(NULL, names(total_x)))
  kept <- numeric(n_random)
  pb <- txtProgressBar(max = n_random, style = 3)
  for (b in seq_len(n_random)) {
    # Choose one cell of each group, and the service land cell it will move to
    from <- cell[first + floor(runif(length(size)) * size)]
    from_row <- (from - 1) %/% nc + 1
    from_col <- (from - 1) %% nc + 1
    if (is.infinite(steps)) {
      to <- mapped[sample.int(length(mapped), length(size), replace = TRUE)]
    } else {
      # Put a square window at random over each group's real place, then pick a random
      # service land cell in it
      to <- from
      top  <- from_row - floor(runif(length(size)) * (steps + 1))
      left <- from_col - floor(runif(length(size)) * (steps + 1))
      todo <- seq_along(to)
      for (attempt in 1:200) {
        r <- top[todo] + floor(runif(length(todo)) * (steps + 1))
        c <- left[todo] + floor(runif(length(todo)) * (steps + 1))
        on_map <- r >= 1 & r <= nr & c >= 1 & c <= nc
        new <- (r - 1) * nc + c
        good <- on_map
        good[on_map] <- is_mapped[new[on_map]]
        to[todo[good]] <- new[good]
        todo <- todo[!good]
        if (length(todo) == 0) break
      }
    }
    # Move every run of the group by the same distance, cutting off anything that
    # falls outside the map
    r <- run_row + ((to - 1) %/% nc + 1 - from_row)[run_g]
    c1 <- run_col + ((to - 1) %% nc + 1 - from_col)[run_g]
    c2 <- pmin(c1 + run_len - 1, nc)
    c1 <- pmax(c1, 1)
    ok <- which(r >= 1 & r <= nr & c1 <= c2)
    before <- total_n[(r[ok] - 1) * nc + c1[ok]]        # land cells before the run ...
    after  <- total_n[(r[ok] - 1) * nc + c2[ok] + 1]    # ... and up to its end
    on <- after > before
    ok <- ok[on]; before <- before[on]; after <- after[on]
    area <- run_w[ok] * (after - before)
    kept[b] <- sum(area) / total_area
    # Average within each group first, then across groups using their full area
    value <- vapply(total_x, function(t) run_w[ok] * (t[after + 1] - t[before + 1]), numeric(length(ok)))
    sums <- rowsum(cbind(area, value), run_g[ok], reorder = FALSE)
    random_mean[b, ] <- colSums(group_area * sums[, -1, drop = FALSE] / sums[, 1]) / total_area
    setTxtProgressBar(pb, b)
  }
  close(pb)

  real <- rep(site_mean, each = n_random)
  p_high <- (1 + colSums(random_mean >= real)) / (n_random + 1)
  p_low  <- (1 + colSums(random_mean <= real)) / (n_random + 1)
  res <- data.frame(
    sites = set, test = label, measure = names(total_x),
    service_land = global_mean, inside_sites = site_mean,
    random_average = colMeans(random_mean),
    random_low_2.5pct = apply(random_mean, 2, quantile, 0.025),
    random_high_97.5pct = apply(random_mean, 2, quantile, 0.975),
    p_value = pmin(1, 2 * pmin(p_high, p_low)),
    groups = length(size), pct_area_in_largest_group = 100 * max(group_area) / total_area,
    pct_area_kept = 100 * mean(kept), n_random = n_random, row.names = NULL)
  write.csv(res, out_file, row.names = FALSE)
  print(res[, c("measure", "inside_sites", "random_low_2.5pct", "random_high_97.5pct", "p_value")])
  invisible(res)
}

# Section 7, for one service and one set of sites. Compares service per unit area
# INSIDE the sites with land OUTSIDE them:
#   (1) anywhere in the world
#   (2) in the same region (squares of region_km)
#   (3) in the same region AND with similar numbers of people in the cell and nearby
# In (2) and (3) each region or class of outside land is weighted by the area the sites
# have there, so only the service per unit area differs, not the mix of places.
compare_service <- function(name, set, min_cells = 10) {
  w <- coverage[[set]][mapped_here]
  x <- es_values
  s <- class_id[mapped_here]
  sums <- rowsum(cbind(in_area = w, in_value = w * x, out_area = 1 - w, out_value = (1 - w) * x), s)
  d <- as.data.frame(sums)
  d$region <- as.integer(rownames(sums)) %/% 10000L

  region <- rowsum(d[, c("out_area", "out_value")], d$region)
  region_mean <- (region$out_value / region$out_area)[match(d$region, rownames(region))]
  world_mean <- sum(d$out_value) / sum(d$out_area)
  # Leave out site area with (almost) no similar land outside, from all three comparisons
  use <- d$in_area > 0 & d$out_area >= min_cells
  area_used <- 100 * sum(d$in_area[use]) / sum(d$in_area)
  d <- d[use, ]; region_mean <- region_mean[use]

  # Service in the sites, and what they would hold if they were like the outside land
  per_region <- rowsum(cbind(real = d$in_value,
                             world = d$in_area * world_mean,
                             same_region = d$in_area * region_mean,
                             same_people = d$in_area * d$out_value / d$out_area), d$region)
  total <- colSums(per_region)

  # Uncertainty: pick whole regions at random, with repeats, 999 times
  set.seed(1)
  n <- nrow(per_region)
  boot <- t(replicate(999, colSums(per_region[sample.int(n, n, replace = TRUE), , drop = FALSE])))
  limits <- function(col) unname(quantile(boot[, "real"] / boot[, col], c(0.025, 0.975), na.rm = TRUE))
  region_ci <- limits("same_region"); people_ci <- limits("same_people")
  gap <- total[["same_region"]] - total[["real"]]
  gap_left <- total[["same_people"]] - total[["real"]]
  # Clearly lower = the whole 95% range is below 1, and the gap is at least 5%
  lower <- isTRUE(region_ci[2] < 1) && gap / total[["same_region"]] >= 0.05
  explained <- if (lower) 100 * (1 - gap_left / gap) else NA

  data.frame(
    sites = set, service = name,
    population_built_in = !grepl(no_population_inside, name, ignore.case = TRUE),
    inside_div_world = total[["real"]] / total[["world"]],
    inside_div_same_region = total[["real"]] / total[["same_region"]],
    region_low = region_ci[1], region_high = region_ci[2],
    inside_div_same_region_and_people = total[["real"]] / total[["same_people"]],
    people_low = people_ci[1], people_high = people_ci[2],
    pct_of_gap_explained_by_population = explained,
    reading = if (!lower) "not clearly lower than its region"
              else if (explained >= 75) "lower, mostly explained by population"
              else if (explained >= 25) "lower, partly explained by population"
              else "lower, little explained by population",
    pct_of_site_area_compared = area_used, regions = n)
}


# 3. LOAD THE SITES AND THE LAND ----------------------------------------------

needed <- c(zone_file, group_files)
if (!all(file.exists(needed))) {
  stop("Not found (made by section 8 of the KBA and PA scripts): ",
       paste(needed[!file.exists(needed)], collapse = ", "))
}
template <- rast(rast(zone_file))
cell_km <- xres(template) * linearUnits(template) / 1000
cell_km2 <- cell_km^2

zone <- values(rast(zone_file), mat = FALSE)
land <- which(zone %in% c(1, 3))          # service land: 1 = land, 3 = shore
other_land <- which(zone == 0)            # no service data: farmland, cities, desert, ice, or off the globe
rm(zone); invisible(gc())
message("Service land: ", format(round(length(land) * cell_km2), big.mark = ","), " km2")

# Share (0-1) of each cell inside the sites, for service land and for other land
load_coverage <- function(cells) {
  lapply(group_files, function(f) {
    k <- readRDS(f)
    w <- pmin(k$w[match(cells, k$cell)], 1)
    w[is.na(w)] <- 0
    w
  })
}
coverage <- load_coverage(land)
for (s in names(coverage)) {
  message(s, " cover ", round(100 * mean(coverage[[s]]), 1), "% of service land")
}


# 4. POPULATION MAPS ----------------------------------------------------------
# Warnings such as "Point outside of projection domain" or "failed transformations" can
# be ignored: they are the corners of the map, which are not on the globe.

pop_2km_file <- file.path(out_dir, "people_per_2km_cell.tif")
near_file <- file.path(out_dir, paste0("people_within_", nearby_km, "km.tif"))
if (nearby_km < 25) stop("nearby_km must be 25 or more: the search uses cells of about 5 km")
sparse_nearby <- sparse_per_km2 * pi * nearby_km^2    # same density, over the whole circle

if (!file.exists(pop_2km_file) || !file.exists(near_file)) {
  pop <- rast(find_population(pop_dir, pop_name))
  if (nlyr(pop) != 1) stop("The population raster has more than one layer")
  if (crs(pop) == "") crs(pop) <- "EPSG:4326"
  if (!is.lonlat(pop)) stop("Expected LandScan in longitude/latitude")
  message("Reading the population raster (takes a few minutes) ...")
  # Leave out Antarctica, and turn any negative "no data" codes into real no data.
  # Saved as decimals, because people are divided between cells when it is projected.
  pop <- crop(pop, ext(xmin(pop), xmax(pop), max(-60, ymin(pop)), ymax(pop)))
  pop <- clamp(pop, lower = 0, values = FALSE, filename = tempfile(fileext = ".tif"), datatype = "FLT8S")
  world <- global(pop, "sum", na.rm = TRUE)[[1]]
  message("World population in the raster: ", round(world / 1e9, 2), " billion (expected about 7.5)")
  if (world < 6.5e9 || world > 8.5e9) {
    stop("The world total is not close to 7.5 billion, so this may not be the LandScan count of ",
         "people per cell. Please check the file before going on")
  }

  if (!file.exists(pop_2km_file)) {
    message("Adding people up into 2 km cells (slow) ...")
    part <- sub("\\.tif$", "_unfinished.tif", pop_2km_file)
    add_up_people(pop, part)
    p2 <- rast(part)
    after <- global(p2, "sum", na.rm = TRUE)[[1]]
    message("World population after: ", round(after / 1e9, 2), " billion (",
            round(100 * (after / world - 1), 2), "% different)")
    if (abs(after / world - 1) > 0.01) stop("More than 1% of people were lost or added")
    rm(p2); invisible(gc())
    file.rename(part, pop_2km_file)
  }

  if (!file.exists(near_file)) {
    message("Counting people within ", nearby_km, " km ...")
    coarse <- aggregate(pop, round(0.05 / xres(pop)), "sum", na.rm = TRUE)
    m <- as.matrix(coarse, wide = TRUE)
    m[is.na(m)] <- 0
    m <- people_within(m, yFromRow(coarse, seq_len(nrow(coarse))), xres(coarse), nearby_km,
                       wraps = abs(xmax(coarse) - xmin(coarse) - 360) < 0.01)
    near <- setValues(rast(coarse), as.vector(t(m)))
    part <- sub("\\.tif$", "_unfinished.tif", near_file)
    near <- project(near, template, method = "bilinear", filename = part, datatype = "FLT4S", overwrite = TRUE)
    rm(near, m); invisible(gc())
    file.rename(part, near_file)
  }
}

read_population <- function(cells) {
  here <- values(rast(pop_2km_file), mat = FALSE)[cells] / cell_km2    # people per km2
  near <- values(rast(near_file), mat = FALSE)[cells]
  data.frame(here = here, near = near)
}
population <- read_population(land)
message(round(100 * mean(is.na(population$here)), 1),
        "% of service land has no data in LandScan (counted as nobody; expect a few % at most, on shores)")
population[is.na(population)] <- 0

# Look at the map. Cities should be in the right places.
plot(log10(1 + rast(near_file)), main = paste("People within", nearby_km, "km (log10)"))


# 5. COMPARE POPULATIONS ------------------------------------------------------

describe <- function(where, cells_population, w) {
  d <- cells_population
  o_here <- order(d$here); o_near <- order(d$near)
  one <- function(label, w) {
    m <- colSums(w * measures(d)) / sum(w)
    data.frame(land = where, area = label, km2 = sum(w) * cell_km2,
               pct_of_land = 100 * sum(w) / length(w),
               pct_of_people = 100 * sum(w * d$here) / sum(d$here),
               mean_people_per_km2 = m[["people_per_km2"]],
               median_people_per_km2 = weighted_median(d$here, w, o_here),
               pct_area_sparse = m[["pct_area_sparse"]],
               mean_people_nearby = m[["people_nearby"]],
               median_people_nearby = weighted_median(d$near, w, o_near),
               pct_area_sparse_nearby = m[["pct_area_sparse_nearby"]])
  }
  rbind(one("everywhere", rep(1, nrow(d))),
        one("inside KBAs", w$KBAs), one("outside KBAs", 1 - w$KBAs),
        one("inside PAs", w$PAs), one("outside PAs", 1 - w$PAs))
}
summary_table <- describe("service land", population, coverage)

# The same for all land, including farmland, cities and deserts
all_pop <- read_population(other_land)
is_land <- !is.na(all_pop$here)
all_km2 <- (sum(is_land) + length(land)) * cell_km2
message("All land: ", format(round(all_km2), big.mark = ","), " km2 (expected roughly 130-150 million)")
if (all_km2 < 160e6) {
  all_pop <- all_pop[is_land, ]
  all_pop[is.na(all_pop)] <- 0
  other_coverage <- load_coverage(other_land[is_land])
  summary_table <- rbind(summary_table,
    describe("all land", rbind(population, all_pop), Map(c, coverage, other_coverage)))
  rm(other_coverage)
} else {
  message("LandScan seems to have 0 instead of no data at sea, so all land is left out of the table")
}
rm(all_pop, is_land); invisible(gc())
write.csv(summary_table, file.path(out_dir, "Population_summary.csv"), row.names = FALSE)
print(summary_table[, c("land", "area", "pct_of_land", "pct_of_people", "median_people_per_km2",
                        "pct_area_sparse", "median_people_nearby", "pct_area_sparse_nearby")], digits = 3)

# Figure: % of area with fewer than a given number of people. A HIGHER line = MORE remote.
blue <- "#257de0"; orange <- "#f47230"; grey <- "#666666"
draw_lines <- function(x, title, xlab, cut) {
  at <- 10^seq(-2, 4, by = 0.05)
  class <- findInterval(x, at) + 1      # 1 = below the first value
  share <- function(w) {
    sums <- rowsum(w, class)
    a <- numeric(length(at) + 1)
    a[as.integer(rownames(sums))] <- sums
    100 * cumsum(a)[seq_along(at)] / sum(w)
  }
  plot(NA, xlim = c(-2, 4), ylim = c(0, 100), xaxt = "n", bty = "l", xlab = xlab,
       ylab = "% of area with fewer people")
  axis(1, at = -2:4, labels = c("0.01", "0.1", "1", "10", "100", "1,000", "10,000"))
  abline(v = log10(cut), col = "grey80", lty = 3)
  lines(log10(at), share(rep(1, length(x))), col = grey, lwd = 2, lty = 2)
  lines(log10(at), share(coverage$KBAs), col = blue, lwd = 2)
  lines(log10(at), share(coverage$PAs), col = orange, lwd = 2)
  title(main = title, font.main = 1, cex.main = 1.1, adj = 0)
  legend("bottomright", c("all service land", "KBAs", "PAs and OECMs"), bty = "n", text.col = "grey20",
         col = c(grey, blue, orange), lwd = 2, lty = c(2, 1, 1))
}
png(file.path(out_dir, "Population_lines.png"), width = 2400, height = 1100, res = 200)
par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.5, 1), mgp = c(2.6, 0.7, 0), las = 1,
    col.axis = "grey20", col.lab = "grey20", fg = "grey60")
draw_lines(population$here, "In the same 2 km cell", "people per km2", sparse_per_km2)
draw_lines(population$near / (pi * nearby_km^2), paste("Within", nearby_km, "km"),
           "people per km2, averaged over the circle", sparse_per_km2)
dev.off()


# 6. RANDOMIZATION TEST -------------------------------------------------------
# Are KBAs and PAs more remote than sites of the same sizes and shapes placed at random
# on service land? Run one first to see how long it takes ...

run_remoteness_test("KBAs")

# ... then the others:

run_remoteness_test("PAs")
run_remoteness_test("KBAs", max_move_km = region_km)
run_remoteness_test("PAs", max_move_km = region_km)

test_files <- list.files(test_dir, pattern = paste0("__", nearby_km, "km\\.csv$"), full.names = TRUE)
tests <- do.call(rbind, lapply(test_files, read.csv))
# Adjust for making several comparisons (Benjamini-Hochberg), separately for each test
tests$p_adjusted <- ave(tests$p_value, tests$test, FUN = function(p) p.adjust(p, "BH"))
# More remote = fewer people, or MORE area that is sparsely populated
more_remote <- (tests$inside_sites < tests$random_average) != grepl("sparse", tests$measure)
tests$result <- ifelse(tests$p_adjusted >= 0.05, "no different from chance",
                       ifelse(more_remote, "MORE REMOTE than expected", "LESS REMOTE than expected"))
tests <- tests[order(tests$test, tests$sites), ]
write.csv(tests, file.path(out_dir, "Remoteness_random_tests.csv"), row.names = FALSE)
print(tests[, c("sites", "test", "measure", "inside_sites", "random_low_2.5pct", "random_high_97.5pct",
                "p_adjusted", "result")], digits = 3)


# 7. SERVICES AT EQUAL POPULATION ---------------------------------------------

# Put every service land cell in a class: its region, the people per km2 in the cell,
# and the people per km2 within nearby_km (two classes for every factor of 10)
steps <- round(region_km / cell_km)
region_id <- ((land - 1) %/% ncol(template)) %/% steps * 1000L + ((land - 1) %% ncol(template)) %/% steps
people_here <- findInterval(population$here, 10^seq(-1, 3, by = 0.5))
people_near <- findInterval(population$near / (pi * nearby_km^2), 10^seq(-2, 3, by = 0.5))
class_id <- as.integer(region_id * 10000 + people_here * 100 + people_near)
rm(region_id, people_here, people_near); invisible(gc())

es_files <- list.files(es_dir, pattern = "\\.tif$", ignore.case = TRUE, full.names = TRUE)
if (length(es_files) == 0) stop("No .tif files found. Check es_dir")
es_names <- tools::file_path_sans_ext(basename(es_files))
es_files <- es_files[!es_names %in% skip_layers]
es_names <- es_names[!es_names %in% skip_layers]
message(length(es_files), " land services (expected 19)")

comparison <- NULL
for (i in seq_along(es_files)) {
  message(i, " ", es_names[i], " ...")
  es <- rast(es_files[i])
  compareGeom(es, template)
  es_values <- values(es, mat = FALSE)[land]
  mapped_here <- which(is.finite(es_values))
  es_values <- es_values[mapped_here]
  for (set in names(coverage)) comparison <- rbind(comparison, compare_service(es_names[i], set))
}
comparison <- comparison[order(comparison$sites, comparison$inside_div_same_region), ]
write.csv(comparison, file.path(out_dir, "Services_at_equal_population.csv"), row.names = FALSE)
print(comparison[, c("sites", "service", "population_built_in", "inside_div_same_region",
                     "inside_div_same_region_and_people", "pct_of_gap_explained_by_population", "reading")],
      digits = 2, row.names = FALSE)

# Figure: open circle = compared with the same region, filled = same region and people
png(file.path(out_dir, "Services_at_equal_population.png"), width = 2800, height = 1500, res = 200)
par(mfrow = c(1, 2), oma = c(0, 13, 2.5, 0), mar = c(4.2, 1, 2, 1), mgp = c(2.6, 0.7, 0), las = 1,
    col.axis = "grey20", col.lab = "grey20", fg = "grey60")
order_kba <- comparison$service[comparison$sites == "KBAs"]     # lowest first
short <- sub("^realized_", "", order_kba)
short <- ifelse(comparison$population_built_in[comparison$sites == "KBAs"], paste0(short, " *"), short)
span <- range(comparison[, c("region_low", "region_high", "people_low", "people_high")], 1, na.rm = TRUE)
span <- pmin(pmax(span, 0.05), 5)     # anything beyond is drawn at the edge
for (set in names(coverage)) {
  d <- comparison[comparison$sites == set, ]
  d <- d[match(order_kba, d$service), ]
  ratios <- c("inside_div_same_region", "region_low", "region_high",
              "inside_div_same_region_and_people", "people_low", "people_high")
  d[ratios] <- lapply(d[ratios], function(v) pmin(pmax(v, span[1]), span[2]))
  y <- rev(seq_along(order_kba))
  col <- if (set == "KBAs") blue else orange
  plot(NA, xlim = span, ylim = c(0.5, length(y) + 0.5), log = "x", yaxt = "n", bty = "n", ylab = "",
       xlab = "service per km2: inside / outside")
  abline(v = 1, col = "grey60")
  segments(d$region_low, y + 0.17, d$region_high, y + 0.17, col = col)
  segments(d$people_low, y - 0.17, d$people_high, y - 0.17, col = col)
  points(d$inside_div_same_region, y + 0.17, pch = 21, bg = "white", col = col, lwd = 2, cex = 1.2)
  points(d$inside_div_same_region_and_people, y - 0.17, pch = 21, bg = col, col = col, lwd = 2, cex = 1.2)
  if (set == "KBAs") axis(2, at = y, labels = short, tick = FALSE, cex.axis = 0.8, xpd = NA)
  title(main = if (set == "PAs") "PAs and OECMs" else set, font.main = 1, cex.main = 1.1, adj = 0)
}
mtext("Open = compared with the same region. Filled = same region and similar population. * = layer made using population or distance to towns",
      outer = TRUE, side = 3, line = 1, adj = 1, cex = 0.8, col = "grey20")
dev.off()
message("Finished. Tables and figures are in ", out_dir)


# READING THE RESULTS
# A. Are they remote? (Population_summary.csv, Remoteness_random_tests.csv)
# * The theory needs FEWER people and MORE sparsely populated area inside KBAs and PAs.
#   Give most weight to the "nearby" measures. Few people inside but average numbers
#   nearby means "few residents", not "remote".
# * In the random tests, "within_1000km" is the version to set beside the ES results,
#   as that is where most services came out lower than expected.
# * If the averages and the "sparse" measures disagree, a few cities near the sites
#   are the likely reason. Look at the medians.
# B. Could that be why they hold less? (Services_at_equal_population.csv)
# * inside_div_same_region: below 1 = less service per km2 than land outside the sites
#   in the same region. These are not the ratios of the earlier results, which compared
#   sites with ALL land in the world, the sites included.
# * inside_div_same_region_and_people: the same, against outside land with similar
#   population. If this moves up to about 1, population accounts for the gap. If it
#   stays well below 1, something else matters (climate, soil, distance to farmland).
# * pct_of_gap_explained_by_population: 0 = none of the gap, 100 = all. Only given when
#   the sites are clearly lower than their region (by at least 5%). It can be below 0 or above 100.
#   The matching is in classes, so even a gap that is entirely due to population can
#   come out a little under 100. The cut-offs in `reading` (25 and 75) are a judgement call.
# * low / high: 95% range from re-drawing regions at random. Few regions = unreliable.
# * population_built_in = TRUE: the service layer was made using population or distance
#   to towns, so fewer people means less service almost by definition. For these, a
#   large % explained is expected and is weak evidence. Pollination and grazing are the
#   fairer test, as they were not (they use cropland and livestock maps instead).
# * This can support the theory but not prove cause. Population is a stand-in for
#   remoteness: roads, terrain and travel time are not included.
