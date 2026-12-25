# =============================================================================
# Ecosystem services (ES) provided by Key Biodiversity Areas (KBAs)
# Rachel Neugarten
#
# For each ES raster this script calculates the sum, mean and standard deviation
#   (a) globally, and (b) inside KBAs,
# and from those: the % of global ES value in KBAs, and how the KBA mean and SD
# compare with the global mean and SD.
#
# HOW TO RUN: work down the file one section at a time.
#   Section 1  Settings               edit paths here, nowhere else
#   Section 2  Functions              run once per R session, no output
#   Section 3  Check the ES rasters   quick; READ THE TABLE before going on
#   Section 4  Prepare the KBAs       slow, once only (result is saved)
#   Section 5  KBA coverage raster    slow, once only (result is saved)
#   Section 6  ES statistics          one raster at a time (each result is saved)
#   Section 7  Combine the results    quick
#   Section 8  Land and sea groups    once only (results are saved)
#   Section 9  Randomization test     slow; one raster at a time (results are saved)
#   Section 10 Combine the tests      quick
# If R stops or you close it, run sections 1-3 again and carry on from where you
# were. Finished steps are loaded from disk, not recalculated. (Section 8 also needs
# sections 4 and 5, which are quick when they are finished.) If you change an
# input or a setting, delete the matching files in out_dir (or use a new one).
#
# METHOD
# * KBAs are converted to a raster holding the FRACTION (0-1) of each 2 km cell
#   that is inside any KBA. Small KBAs therefore count in proportion to their
#   area, and places where KBAs overlap are counted once, not twice.
# * KBA sum  = sum(fraction * ES)
#   KBA mean = sum(fraction * ES) / sum(fraction)
#   KBA SD   = sqrt(sum(fraction * (ES - KBA mean)^2) / sum(fraction))
#   The global values use the same formulas with fraction = 1 in every cell.
# * Terrestrial, marine and habitat-specific services: each service is analysed
#   only over the cells where its own raster has data, both globally and inside
#   KBAs. Land cells never dilute a marine mean, or the reverse. A KBA that spans
#   land and sea contributes its land part to terrestrial services and its sea
#   part to marine ones, with no need to classify KBAs.
# =============================================================================


# 1. SETTINGS -----------------------------------------------------------------

library(terra)   # the only package needed. install.packages("terra")

gis_dir  <- "C:/Users/rneugarten/OneDrive - Wildlife Conservation Society/_WCS/GIS_WCS"
es_dir   <- file.path(gis_dir, "EcosystemServices_ChaplinKramer/EcosystemServices_2km")
kba_file <- file.path(gis_dir, "KBAs/KBA_Data_2026_September/KBAsGlobal_2026_September_02_POL.shp")
out_dir  <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/KBA_ES_2026"

# Column with the unique KBA ID
kba_id_field <- "SitRecID"

# Rasters in which 0 means "service not applicable here" rather than "none".
# List file names (without .tif) to have their zeros ignored. Section 3 explains.
# Example: zero_is_nodata <- c("realized_marinefish_watson_2010_2014")
zero_is_nodata <- c()

# Rasters to leave out. coastalprotection_norm is the same data as
# coastalprotection_norm_onshore.
drop_layers <- c("realized_coastalprotection_norm")

# Reef tourism is stored as deciles (1-10) of dollar value, not dollars. An extra
# layer, 1 = top decile and 0 = any other mapped cell, is made from it. For that
# layer "pct_of_global_ES_in_KBAs" is the % of top-decile cells inside KBAs.
reef_tourism_layer <- "realized_reeftourism_Modelled_Total_Dollar_Value"

# Randomization test (section 9): number of random maps
n_random <- 999

# Land and sea rule for the randomization test, the same as for protected areas.
# KBAs have no REALM column, so it is worked out from the map: a KBA with at least this
# share of its area at sea counts as marine, and one with at least this share on land
# as terrestrial. The others are divided at the shore.
mostly <- 0.9

# Marine layers. In the randomization test KBAs are moved only at sea for these, and
# only on land for all the other layers.
# * ocean_layer is the one that covers the whole ocean. It is used to find the sea.
# * coastal_sea_layers cover only reefs or shallow water.
ocean_layer <- "realized_marinefish_watson_2010_2014"
coastal_sea_layers <- c("realized_coastalprotection_barrierreef",
                        "realized_coastalprotection_norm_offshore",
                        "realized_reeftourism_Modelled_Total_Dollar_Value",
                        "reef_tourism_top_decile")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_dir, "by_service"), showWarnings = FALSE)
# Files and folder for the land and sea version of the test. The results of the
# earlier version (random_tests_v2, KBA_ES_random_tests_v2.csv) are not touched.
zone_file      <- file.path(out_dir, "land_sea_zones.tif")
kba_side_file  <- file.path(out_dir, "KBA_land_or_sea.csv")
zone_frac_files <- c(land = file.path(out_dir, "KBA_fraction_land_test.tif"),
                     sea  = file.path(out_dir, "KBA_fraction_sea_test.tif"))
group_files <- c(land = file.path(out_dir, "KBA_groups_land.rds"),
                 sea  = file.path(out_dir, "KBA_groups_sea.rds"))
test_dir <- file.path(out_dir, "random_tests_land_sea")
dir.create(test_dir, showWarnings = FALSE)
terraOptions(progress = 0)


# 2. FUNCTIONS ----------------------------------------------------------------

# Is this projection equal-area? Draws a 10 km square at several places and
# compares its true size on the globe with its size on the map. The 3% tolerance is
# needed because Eckert projections treat the Earth as a sphere (about 1% error).
is_equal_area <- function(r) {
  if (is.lonlat(r)) return(FALSE)
  lonlat <- cbind(lon = c(0, 0, 0, 60, -100, 140), lat = c(0, 35, 65, -30, 50, -10))
  xy <- crds(project(vect(lonlat, crs = "EPSG:4326"), crs(r)))
  half <- 5000 / linearUnits(r)
  ratio <- apply(xy, 1, function(p) {
    sq <- as.polygons(ext(p[1] - half, p[1] + half, p[2] - half, p[2] + half), crs = crs(r))
    expanse(sq, transform = TRUE) / 1e8
  })
  all(is.finite(ratio)) && diff(range(ratio)) / mean(ratio) < 0.03
}

# Repair geometry, then re-project to the CRS of `template`.
prepare_kbas <- function(kba_file, template, id_field, out_dir) {
  message("Reading KBAs ...")
  v <- vect(kba_file)
  if (!id_field %in% names(v)) stop("No column called ", id_field, " in the KBA file. Columns: ",
                                    paste(names(v), collapse = ", "))
  v <- v[, id_field]
  n_start <- nrow(v)

  message("Repairing geometry ...")
  bad <- !is.valid(v)
  message("  ", sum(bad), " of ", n_start, " KBAs have invalid geometry")
  if (any(bad)) v <- rbind(v[!bad], makeValid(v[bad]))

  if (!is.lonlat(v)) v <- project(v, "EPSG:4326")
  # Trim a sliver (about 1 m) at the 180 degree line and the poles. Points that sit
  # on or just past 180 can jump to the other side of the map when projected, which
  # smears the polygon across the whole globe.
  e <- 1e-5
  v <- crop(v, ext(-180 + e, 180 - e, -90 + e, 90 - e))
  # Add points along long straight edges so that they curve correctly
  v <- densify(v, interval = 0.1, flat = TRUE)  # 0.1 degrees
  area_before <- expanse(v, unit = "km", transform = TRUE)

  message("Projecting ...")
  v <- project(v, crs(template))
  bad <- !is.valid(v)
  if (any(bad)) {
    fixed <- makeValid(v[bad])
    area_before <- c(area_before[!bad], area_before[bad])
    v <- rbind(v[!bad], fixed)
  }

  # Check: in an equal-area projection no KBA should change size
  check <- data.frame(id = values(v)[[id_field]],
                      km2_before = area_before,
                      km2_after = expanse(v, unit = "km", transform = FALSE))
  check$pct_change <- 100 * (check$km2_after / check$km2_before - 1)
  check$problem <- !is.finite(check$pct_change) |
    (abs(check$pct_change) > 2 & abs(check$km2_after - check$km2_before) > 1)
  write.csv(check, file.path(out_dir, "check_KBA_areas.csv"), row.names = FALSE)

  message("  KBAs in: ", n_start, ", KBAs out: ", nrow(v))
  message("  Summed KBA area: ", format(round(sum(check$km2_after)), big.mark = ","),
          " km2 (overlaps counted more than once)")
  if (nrow(v) != n_start) warning(n_start - nrow(v), " KBAs were lost during repair")
  if (any(check$problem)) warning(sum(check$problem), " KBAs changed size when projected. ",
                                  "See problem = TRUE in check_KBA_areas.csv")
  v
}

# Fraction of each cell of `template` that is inside any KBA. Works through the
# world in tiles so that it does not run out of memory.
make_kba_fraction <- function(kbas, template, filename, tile_cells = 1000) {
  template <- rast(template)
  tile_dir <- file.path(tempdir(), "kba_tiles")
  unlink(tile_dir, recursive = TRUE)
  dir.create(tile_dir)

  rows <- seq(1, nrow(template), by = tile_cells)
  cols <- seq(1, ncol(template), by = tile_cells)
  tiles <- expand.grid(col = cols, row = rows)

  # Bounding box of each KBA, to find quickly which ones touch a tile
  g <- geom(kbas, df = TRUE)[, c("geom", "x", "y")]
  xmn <- tapply(g$x, g$geom, min); xmx <- tapply(g$x, g$geom, max)
  ymn <- tapply(g$y, g$geom, min); ymx <- tapply(g$y, g$geom, max)
  rm(g)

  files <- character(nrow(tiles))
  pb <- txtProgressBar(max = nrow(tiles), style = 3)
  for (i in seq_len(nrow(tiles))) {
    r1 <- tiles$row[i]; r2 <- min(r1 + tile_cells - 1, nrow(template))
    c1 <- tiles$col[i]; c2 <- min(c1 + tile_cells - 1, ncol(template))
    e <- ext(xFromCol(template, c1) - xres(template) / 2, xFromCol(template, c2) + xres(template) / 2,
             yFromRow(template, r2) - yres(template) / 2, yFromRow(template, r1) + yres(template) / 2)
    tile <- rast(e, nrows = r2 - r1 + 1, ncols = c2 - c1 + 1, crs = crs(template))
    hit <- xmx > xmin(e) & xmn < xmax(e) & ymx > ymin(e) & ymn < ymax(e)
    files[i] <- file.path(tile_dir, paste0("tile_", i, ".tif"))
    if (any(hit)) {
      # cover = TRUE splits each cell into 10 x 10 and counts those inside a KBA
      out <- rasterize(kbas[which(hit)], tile, cover = TRUE, background = 0)
    } else {
      out <- init(tile, 0)
    }
    writeRaster(out, files[i], datatype = "FLT4S", overwrite = TRUE)
    setTxtProgressBar(pb, i)
  }
  close(pb)
  # Write under a temporary name first, so an interrupted run is never mistaken
  # for a finished one
  part <- sub("\\.tif$", "_unfinished.tif", filename)
  merge(sprc(files), filename = part, datatype = "FLT4S", overwrite = TRUE)
  file.rename(part, filename)
  unlink(tile_dir, recursive = TRUE)
  rast(filename)
}

# Sum, mean and SD of one ES raster, globally and inside KBAs. Reads the rasters
# a strip at a time, twice: first for the sums and means, then for the SDs.
es_stats <- function(es, frac, zero_as_na = FALSE) {
  if (!compareGeom(es, frac, stopOnError = FALSE)) stop("ES raster and KBA raster do not line up")
  strip <- 200
  starts <- seq(1, nrow(es), by = strip)
  readStart(es); readStart(frac)
  on.exit({ readStop(es); readStop(frac) })

  read_strip <- function(s) {
    n <- min(strip, nrow(es) - s + 1)
    x <- readValues(es, row = s, nrows = n)
    w <- readValues(frac, row = s, nrows = n)
    ok <- is.finite(x)
    if (zero_as_na) ok <- ok & x != 0
    list(x = x[ok], w = w[ok])
  }

  n <- n_zero <- sum_g <- sum_w <- sum_k <- 0
  lo <- Inf; hi <- -Inf
  for (s in starts) {
    d <- read_strip(s)
    if (length(d$x) == 0) next
    n      <- n + length(d$x)
    n_zero <- n_zero + sum(d$x == 0)
    sum_g  <- sum_g + sum(d$x)
    sum_w  <- sum_w + sum(d$w)
    sum_k  <- sum_k + sum(d$w * d$x)
    lo <- min(lo, d$x); hi <- max(hi, d$x)
  }
  mean_g <- sum_g / n
  mean_k <- sum_k / sum_w

  ss_g <- ss_k <- 0
  for (s in starts) {
    d <- read_strip(s)
    ss_g <- ss_g + sum((d$x - mean_g)^2)
    if (sum_w > 0) ss_k <- ss_k + sum(d$w * (d$x - mean_k)^2)
  }
  sd_g <- sqrt(ss_g / n)
  sd_k <- sqrt(ss_k / sum_w)

  data.frame(
    global_sum = sum_g, kba_sum = sum_k,
    pct_of_global_ES_in_KBAs = 100 * sum_k / sum_g,
    pct_of_service_area_in_KBAs = 100 * sum_w / n,
    global_mean = mean_g, kba_mean = mean_k,
    kba_mean_vs_global_pct_diff = 100 * (mean_k - mean_g) / mean_g,
    global_sd = sd_g, kba_sd = sd_k,
    kba_sd_vs_global_ratio = sd_k / sd_g,
    global_cells = n, kba_cells = sum_w,
    pct_zero_cells = 100 * n_zero / n,
    global_min = lo, global_max = hi)
}

# Run one raster by its number in `es_table`, save the result, skip if done.
run_service <- function(i) {
  name <- es_table$service[i]
  out_file <- file.path(out_dir, "by_service", paste0(name, ".csv"))
  if (file.exists(out_file)) {
    message(i, " ", name, ": already done")
    return(invisible(read.csv(out_file)))
  }
  message(i, " ", name, ": running ...")
  res <- es_stats(rast(es_files[i]), rast(frac_files[es_table$grid[i]]),
                  zero_as_na = name %in% zero_is_nodata)
  res <- cbind(service = name, zeros_ignored = name %in% zero_is_nodata, res)
  write.csv(res, out_file, row.names = FALSE)
  message("   ", round(res$pct_of_global_ES_in_KBAs, 1), "% of global value is in KBAs")
  invisible(res)
}


# Find groups of touching KBA cells, for the randomization test. KBAs that overlap
# or touch belong to one group and are moved together, because they are not
# independent of each other. Returns one row per KBA cell.
# (terra::patches does the same job but is very slow on a raster of this size.)
group_kba_cells <- function(frac) {
  nc <- ncol(frac)
  w <- values(frac, mat = FALSE)
  n_cells <- length(w)
  cell <- which(w > 0)
  w <- w[cell]
  col <- (cell - 1) %% nc + 1

  # Step 1: unbroken runs of KBA cells along each row
  run <- cumsum(c(TRUE, diff(cell) != 1) | col == 1)

  # Step 2: which runs touch a run in the row below (including diagonally)?
  run_at <- integer(n_cells)
  run_at[cell] <- run
  links <- NULL
  for (shift in -1:1) {
    below <- cell + nc + shift
    ok <- below <= n_cells & col + shift >= 1 & col + shift <= nc
    a <- run[ok]; b <- run_at[below[ok]]
    keep <- b > 0
    keep[keep] <- !duplicated(a[keep] * (max(run) + 1) + b[keep])  # each pair once
    links <- rbind(links, cbind(a[keep], b[keep]))
  }
  rm(run_at)

  # Step 3: give linked runs the same label, until nothing changes
  label <- seq_len(max(run))
  repeat {
    l1 <- label[links[, 1]]; l2 <- label[links[, 2]]
    differ <- l1 != l2
    if (!any(differ)) break
    low <- pmin(l1, l2)[differ]; high <- pmax(l1, l2)[differ]
    o <- order(low, decreasing = TRUE)
    label[high[o]] <- low[o]
    while (!identical(label, label[label])) label <- label[label]
  }
  data.frame(cell = cell, w = w, group = label[run])
}

# Share of each KBA's area that is at sea (0-1), using the land and sea map of section 8.
# Cells with no data in any layer (such as deserts) count as land. Shore cells that are
# both land and sea are ignored. NA = the KBA has only such shore cells.
# Small KBAs (under 1000 km2) use the exact area of each cell that is inside the KBA.
# For larger ones that is slow and makes no real difference, so cell centres are used.
sea_share <- function(kbas, zones, batch = 200) {
  out <- rep(NA_real_, nrow(kbas))
  small <- expanse(kbas, unit = "km", transform = FALSE) < 1000
  batches <- c(split(which(small), (seq_len(sum(small)) - 1) %/% batch),
               split(which(!small), (seq_len(sum(!small)) - 1) %/% batch))
  pb <- txtProgressBar(max = nrow(kbas), style = 3)
  done <- 0
  for (rows in batches) {
    if (small[rows[1]]) {
      e <- extract(zones, kbas[rows], exact = TRUE, ID = TRUE)
    } else {
      e <- cbind(extract(zones, kbas[rows], ID = TRUE), 1)
    }
    names(e) <- c("id", "zone", "w")
    e <- e[!is.na(e$zone) & e$zone != 3, ]
    if (nrow(e) > 0) {
      sums <- rowsum(cbind(e$w * (e$zone == 2), e$w), e$id)
      out[rows[as.integer(rownames(sums))]] <- sums[, 1] / sums[, 2]
    }
    done <- done + length(rows)
    setTxtProgressBar(pb, done)
  }
  close(pb)
  out
}

# Randomization test for one raster. Each group of KBA cells keeps its size and
# shape but is moved to a random place where the service is mapped. The mean ES
# value inside the moved KBAs is recorded, and this is repeated n_random times.
# If the real KBA mean is higher (or lower) than nearly all the random ones, the
# result is unlikely to be due to chance.
#   max_move_km = Inf   KBAs can go anywhere the service is mapped
#   max_move_km = 1000  each group stays within 1000 km (east-west and north-south)
#                       of its real place, so regions are compared with themselves
# LAND AND SEA ARE KEPT APART (prepared in section 8)
# * For marine services, marine KBAs and the sea part of divided KBAs are moved around
#   the sea.
# * For land services, terrestrial KBAs and the land part of divided KBAs are moved
#   around the land.
# * If part of a moved group falls outside the area where the service is mapped (for
#   example, off the coast for a land service), that part is ignored.
#
# This is the same function as in PA_ES_analysis.R. To save time, neighbouring cells in
# a row with equal coverage are handled as one "run", and the ES total of a run is
# looked up from running totals of the raster.
run_random_test <- function(i, max_move_km = Inf) {
  name <- es_table$service[i]
  label <- if (is.finite(max_move_km)) paste0("within_", max_move_km, "km") else "anywhere"
  zone <- if (name %in% c(ocean_layer, coastal_sea_layers)) "sea" else "land"
  out_file <- file.path(test_dir, paste0(name, "__", label, ".csv"))
  if (file.exists(out_file)) {
    message(i, " ", name, " (", label, "): already done")
    return(invisible(read.csv(out_file)))
  }
  message(i, " ", name, " (", label, ", ", zone, "): running ...")
  set.seed(1)   # so that a repeat gives the same answer

  es <- rast(es_files[i])
  nr <- nrow(es); nc <- ncol(es)
  steps <- round(max_move_km * 1000 / (xres(es) * linearUnits(es)))
  x <- values(es, mat = FALSE)
  if (name %in% zero_is_nodata) x[x == 0] <- NA
  # The ocean layer has coarse edges that spill onto the coast. Keep only the sea.
  if (name == ocean_layer) x[values(rast(zone_file), mat = FALSE) %in% c(1, 3)] <- NA
  is_mapped <- !is.na(x)
  mapped <- which(is_mapped)
  global_mean <- mean(x[mapped])

  # KBA cells where this service is mapped, sorted by group
  k <- readRDS(group_files[[zone]])
  k <- k[is_mapped[k$cell], ]
  if (nrow(k) == 0) stop("No KBA cells where this service is mapped")
  k <- k[order(k$group), ]
  g <- match(k$group, unique(k$group))
  size <- tabulate(g)
  first <- cumsum(c(1, size))[seq_along(size)]
  kba_mean <- sum(k$w * x[k$cell]) / sum(k$w)
  group_area <- rowsum(k$w, g)[, 1]
  total_area <- sum(group_area)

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

  # Running totals of the ES values and of the number of mapped cells
  x[!is_mapped] <- 0
  total_x <- c(0, cumsum(x))
  total_n <- c(0L, cumsum(is_mapped))
  rm(x); gc()

  random_mean <- kept <- numeric(n_random)
  pb <- txtProgressBar(max = n_random, style = 3)
  for (b in seq_len(n_random)) {
    # Choose one cell of each group, and the mapped cell it will move to
    from <- cell[first + floor(runif(length(size)) * size)]
    from_row <- (from - 1) %/% nc + 1
    from_col <- (from - 1) %% nc + 1
    if (is.infinite(steps)) {
      to <- mapped[sample.int(length(mapped), length(size), replace = TRUE)]
    } else {
      # Put a square window, max_move_km wide, at random over each group's real
      # place, then pick a random mapped cell in it. (Simply trying cells around the
      # real place would favour inland cells over coasts and edges.)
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
    before <- (r[ok] - 1) * nc + c1[ok]          # position just before the run ...
    after  <- (r[ok] - 1) * nc + c2[ok] + 1      # ... and at its end, in the totals
    n_ok <- total_n[after] - total_n[before]
    on <- n_ok > 0
    ok <- ok[on]
    area <- run_w[ok] * n_ok[on]
    value <- run_w[ok] * (total_x[after[on]] - total_x[before[on]])
    kept[b] <- sum(area) / total_area
    # Average within each group first, then across groups using their full area. If
    # groups were weighted by the area left after the move, large unbroken habitat
    # would count too much and fragmented habitat too little. (Every group is present,
    # and in order, because the cell it was moved by always lands on a mapped cell.)
    sums <- rowsum(cbind(value, area), run_g[ok], reorder = FALSE)
    random_mean[b] <- sum(group_area * sums[, 1] / sums[, 2]) / total_area
    setTxtProgressBar(pb, b)
  }
  close(pb)

  section_7 <- run_service(i)   # loaded from disk if section 6 is finished
  p_high <- (1 + sum(random_mean >= kba_mean)) / (n_random + 1)
  p_low  <- (1 + sum(random_mean <= kba_mean)) / (n_random + 1)
  res <- data.frame(
    service = name, test = label, moved_on = zone, kba_groups = length(size),
    pct_area_in_largest_group = 100 * max(group_area) / total_area,
    kba_mean_div_global_mean = kba_mean / global_mean,
    ratio_in_section_7 = section_7$kba_mean / section_7$global_mean,
    pct_of_kba_area_in_test = 100 * total_area / section_7$kba_cells,
    random_average = mean(random_mean) / global_mean,
    random_low_2.5pct = quantile(random_mean, 0.025, names = FALSE) / global_mean,
    random_high_97.5pct = quantile(random_mean, 0.975, names = FALSE) / global_mean,
    z_score = (kba_mean - mean(random_mean)) / sd(random_mean),
    p_value = min(1, 2 * min(p_high, p_low)),
    pct_kba_area_kept = 100 * mean(kept),
    n_random = n_random)
  write.csv(res, out_file, row.names = FALSE)
  message("   KBA mean / global mean = ", round(res$kba_mean_div_global_mean, 2),
          "; random maps: ", round(res$random_low_2.5pct, 2), " to ",
          round(res$random_high_97.5pct, 2), "; p = ", signif(res$p_value, 2))
  invisible(res)
}


# 3. CHECK THE ES RASTERS -----------------------------------------------------

es_files <- list.files(es_dir, pattern = "\\.tif$", ignore.case = TRUE, full.names = TRUE)
message(length(es_files), " ES rasters found (expected 24)")
if (length(es_files) == 0) stop("No .tif files found. Check es_dir")
layer_name <- function(f) tools::file_path_sans_ext(basename(f))
es_files <- es_files[!layer_name(es_files) %in% drop_layers]

# Make the top-decile reef tourism layer and add it to the list
reef_file <- es_files[layer_name(es_files) == reef_tourism_layer]
if (length(reef_file) == 1) {
  top_file <- file.path(out_dir, "reef_tourism_top_decile.tif")
  if (!file.exists(top_file)) {
    # 9.5 rather than 10, in case resampling to 2 km left values such as 9.98
    writeRaster(ifel(rast(reef_file) >= 9.5, 1, 0), top_file)
  }
  message("Reef tourism values (should be whole numbers from 0 to 10):")
  print(freq(rast(reef_file), digits = 1)[, c("value", "count")])
  es_files <- c(es_files, top_file)
} else {
  warning("Reef tourism raster not found, so no top-decile layer was made")
}
message(length(es_files), " layers to analyse")

es_table <- data.frame(service = layer_name(es_files))
if (!all(zero_is_nodata %in% es_table$service)) stop("A name in zero_is_nodata matches no raster")

# Give rasters that share the same grid (projection, extent, cell size) the same
# number, so each different grid gets its own KBA raster in section 5.
grids <- list()
es_table$grid <- NA
for (i in seq_along(es_files)) {
  r <- rast(es_files[i])
  if (nlyr(r) != 1) stop(es_files[i], " has more than one layer")
  same <- vapply(grids, function(g) isTRUE(compareGeom(r, g, stopOnError = FALSE)), logical(1))
  if (!any(same)) { grids <- c(grids, list(rast(r))); same <- c(same, TRUE) }
  es_table$grid[i] <- which(same)[1]
  es_table$cell_size[i] <- xres(r)
  es_table$projection[i] <- crs(r, describe = TRUE)$name
  es_table$equal_area[i] <- is_equal_area(r)
  # Estimated from a regular sample of about 1 million cells
  smp <- spatSample(r, 1e6, method = "regular")[[1]]
  es_table$pct_nodata[i] <- round(100 * mean(is.na(smp)), 1)
  es_table$pct_zero_of_data[i] <- round(100 * mean(smp == 0, na.rm = TRUE), 1)
  es_table$min[i] <- suppressWarnings(min(smp, na.rm = TRUE))
  es_table$max[i] <- suppressWarnings(max(smp, na.rm = TRUE))
}
print(es_table)
write.csv(es_table, file.path(out_dir, "check_ES_rasters.csv"), row.names = FALSE)

# Sums and means of cells are only right if all cells cover the same area
if (!all(es_table$equal_area)) stop("Some rasters are not in an equal-area projection (see es_table)")

# WHAT TO LOOK FOR IN THE TABLE
# * grid: ideally 1 for every raster. More than one still works, but sections 4-5
#   take longer.
# * min: a value such as -9999 means "no data" is stored as a real number and must
#   be fixed before going on.
# * pct_nodata and pct_zero_of_data: a marine raster should be no-data on land. If
#   it is 0 on land instead, pct_nodata is low, pct_zero_of_data is high, and its
#   global mean would be averaged over land too. Add that raster to zero_is_nodata
#   in section 1. This changes means and SDs, but never the % of global ES.


# 4. PREPARE THE KBAS ---------------------------------------------------------
# Repairs geometry and re-projects to match the ES rasters.

kba_files  <- file.path(out_dir, paste0("KBAs_repaired_projected_grid", seq_along(grids), ".gpkg"))
frac_files <- file.path(out_dir, paste0("KBA_fraction_grid", seq_along(grids), ".tif"))

for (g in seq_along(grids)) {
  if (file.exists(kba_files[g])) { message("Grid ", g, ": KBAs already prepared"); next }
  kbas <- prepare_kbas(kba_file, grids[[g]], kba_id_field, out_dir)
  # Temporary name first, so an interrupted run is not mistaken for a finished one
  part <- sub("\\.gpkg$", "_unfinished.gpkg", kba_files[g])
  writeVector(kbas, part, overwrite = TRUE)
  file.rename(part, kba_files[g])
}


# 5. KBA COVERAGE RASTER ------------------------------------------------------

for (g in seq_along(grids)) {
  if (file.exists(frac_files[g])) { message("Grid ", g, ": KBA raster already made"); next }
  make_kba_fraction(vect(kba_files[g]), grids[[g]], frac_files[g])
}

# Look at the map. There should be no horizontal streaks.
kba_fraction <- rast(frac_files[1])
plot(kba_fraction, main = "Fraction of each cell inside a KBA")

# Total area of KBAs, with overlaps counted once
kba_km2 <- global(kba_fraction, "sum", na.rm = TRUE)[[1]] * prod(res(kba_fraction) * linearUnits(kba_fraction)) / 1e6
message("KBA area without overlaps: ", format(round(kba_km2), big.mark = ","), " km2")


# 6. ES STATISTICS ------------------------------------------------------------
# Run one raster at a time, using its row number in es_table ...

run_service(1)

# ... or several, or all that are left (finished ones are skipped):

for (i in seq_along(es_files)) run_service(i)


# 7. COMBINE THE RESULTS ------------------------------------------------------

done <- file.path(out_dir, "by_service", paste0(es_table$service, ".csv"))
if (!all(file.exists(done))) warning("Not finished yet: ", paste(es_table$service[!file.exists(done)], collapse = ", "))
results <- do.call(rbind, lapply(done[file.exists(done)], read.csv))
results <- results[order(-results$pct_of_global_ES_in_KBAs), ]
write.csv(results, file.path(out_dir, "KBA_ES_results.csv"), row.names = FALSE)
print(results[, c("service", "pct_of_global_ES_in_KBAs", "pct_of_service_area_in_KBAs",
                  "kba_mean_vs_global_pct_diff", "kba_sd_vs_global_ratio")])

# READING THE RESULTS
# * pct_of_global_ES_in_KBAs: share of the global total that is inside KBAs.
# * pct_of_service_area_in_KBAs: share of the area where the service is mapped that
#   is inside KBAs. If KBAs hold 20% of the value in 10% of the area, they provide
#   twice what their size alone would predict.
# * kba_mean_vs_global_pct_diff: (KBA mean - global mean) / global mean, in %.
# * kba_sd_vs_global_ratio: above 1 means values vary more inside KBAs than globally.
# * "Global" includes the KBAs themselves. It is not an inside/outside comparison.


# 8. LAND AND SEA GROUPS ------------------------------------------------------
# Marine KBAs are only moved around the sea and terrestrial KBAs only around the land.
# RUN SECTIONS 1 TO 5 FIRST in the same R session. Finished work in them is skipped.
#
# Each KBA is put in one of three classes (see `mostly` in section 1):
#   marine       sea only. Any land it includes is left out of the test.
#   terrestrial  land only. Any sea it includes is left out of the test.
#   divided      divided at the shore: its land part is moved on land and its sea part
#                at sea, as separate groups.
# This affects only the test. The results in section 7 still use all KBA area.

if (length(grids) != 1) stop("The land and sea test needs all ES rasters on one grid (see es_table)")
template <- grids[[1]]

# Step 1: which cells are land and which are sea?
#   1 = land: any land service has data there
#   2 = sea:  the ocean layer has data there and no land service does
#   3 = both: a land service and a coastal sea layer have data there (some shore cells)
#   0 = no data in any layer
wrong <- setdiff(c(ocean_layer, coastal_sea_layers), es_table$service)
if (length(wrong) > 0) stop("Not in es_table: ", paste(wrong, collapse = ", "))
if (!file.exists(zone_file)) {
  message("Finding land and sea ...")
  has_data <- function(layers) {
    out <- logical(ncell(template))
    for (s in layers) out <- out | !is.na(values(rast(es_files[es_table$service == s]), mat = FALSE))
    out
  }
  on_land <- has_data(setdiff(es_table$service, c(ocean_layer, coastal_sea_layers)))
  coast <- has_data(coastal_sea_layers)
  ocean <- has_data(ocean_layer)
  message("  ", round(100 * sum(ocean & on_land) / sum(ocean), 1),
          "% of the ocean layer is on land and is left out of its test")
  zone <- on_land + 2 * (coast | (ocean & !on_land))
  part <- sub("\\.tif$", "_unfinished.tif", zone_file)
  writeRaster(setValues(template, zone), part, datatype = "INT1U", overwrite = TRUE)
  file.rename(part, zone_file)
  rm(on_land, coast, ocean, zone); invisible(gc())
}
plot(rast(zone_file), type = "classes", main = "0 = no data, 1 = land, 2 = sea, 3 = both")

# Step 2: is each KBA marine, terrestrial or divided?
kbas <- vect(kba_files[1])
if (!file.exists(kba_side_file)) {
  message("Finding the share of each KBA that is at sea ...")
  share <- sea_share(kbas, rast(zone_file))
  side <- ifelse(is.na(share), "divided",
                 ifelse(share >= mostly, "marine", ifelse(share <= 1 - mostly, "terrestrial", "divided")))
  kba_side <- data.frame(id = values(kbas)[[kba_id_field]], pct_at_sea = round(100 * share, 1), side = side,
                         km2 = expanse(kbas, unit = "km", transform = FALSE))
  part <- paste0(kba_side_file, "_unfinished")
  write.csv(kba_side, part, row.names = FALSE)
  invisible(file.rename(part, kba_side_file))
}
kba_side <- read.csv(kba_side_file)
if (nrow(kba_side) != nrow(kbas)) stop("KBA_land_or_sea.csv does not match the KBAs. Delete it and run section 8 again")
print(data.frame(KBAs = c(table(kba_side$side)), km2 = c(round(rowsum(kba_side$km2, kba_side$side)[, 1]))))

# Which cells belong to each side. No-data cells (such as deserts) stay with the land,
# so that they do not break up a group.
zone_codes <- list(land = c(0, 1, 3), sea = c(2, 3))
left_out <- c(land = "marine", sea = "terrestrial")

# Step 3: KBA coverage without the KBAs that do not belong on that side. This is
# section 5 again, once for the land and once for the sea.
for (side in c("land", "sea")) {
  if (file.exists(zone_frac_files[[side]])) { message(side, ": KBA raster already made"); next }
  message("KBA raster for ", side, " ...")
  make_kba_fraction(kbas[kba_side$side != left_out[[side]]], template, zone_frac_files[[side]])
}

# Step 4: find groups of touching KBA cells, separately for land and sea
for (side in c("land", "sea")) {
  if (file.exists(group_files[[side]])) { message(side, ": groups already made"); next }
  message("Finding groups of touching KBA cells: ", side, " ...")
  w <- values(rast(zone_frac_files[[side]]), mat = FALSE)
  w[!values(rast(zone_file), mat = FALSE) %in% zone_codes[[side]]] <- 0
  part <- paste0(group_files[[side]], "_unfinished")
  saveRDS(group_kba_cells(setValues(template, w)), part)
  file.rename(part, group_files[[side]])
  rm(w); invisible(gc())
}

# How large are the groups? KBAs often touch, so whole networks can join up into one
# group, which the test then moves as a single block. If a few groups hold much of the
# area, the test has little power and "no different from chance" is weak evidence.
for (side in c("land", "sea")) {
  groups <- readRDS(group_files[[side]])
  group_km2 <- sort(rowsum(groups$w, groups$group)[, 1], decreasing = TRUE) *
    prod(res(template) * linearUnits(template)) / 1e6
  message(side, ": ", format(length(group_km2), big.mark = ","), " groups, ",
          format(round(sum(group_km2)), big.mark = ","), " km2. The largest holds ",
          round(100 * group_km2[1] / sum(group_km2), 1), "% of the area and the 10 largest hold ",
          round(100 * sum(head(group_km2, 10)) / sum(group_km2), 1), "%")
}
rm(groups)


# 9. RANDOMIZATION TEST -------------------------------------------------------
# Do KBAs hold more (or less) of each service than sites of the same sizes and
# shapes placed at random, on land for land services and at sea for marine services?
# Needs about 6 GB of memory. Run one first to see how long it takes ...

run_random_test(1)

# ... then the rest (finished ones are skipped):

for (i in seq_along(es_files)) run_random_test(i)

# Second test. KBAs are concentrated in some parts of the world, such as the tropics.
# This version moves them only within 1000 km, to ask whether KBAs are above average
# FOR THEIR REGION.

for (i in seq_along(es_files)) run_random_test(i, max_move_km = 1000)


# 10. COMBINE THE TESTS -------------------------------------------------------

test_files <- list.files(test_dir, pattern = "\\.csv$", full.names = TRUE)
tests <- do.call(rbind, lapply(test_files, read.csv))
# With 20+ services, 1 in 20 would look significant by luck at p < 0.05. This
# adjusts the p-values for that (Benjamini-Hochberg), separately for each test.
tests$p_adjusted <- ave(tests$p_value, tests$test, FUN = function(p) p.adjust(p, "BH"))
tests$result <- ifelse(tests$p_adjusted >= 0.05, "no different from chance",
                       ifelse(tests$z_score > 0, "MORE than expected", "LESS than expected"))
tests <- tests[order(tests$test, -tests$kba_mean_div_global_mean), ]
write.csv(tests, file.path(out_dir, "KBA_ES_random_tests_land_sea.csv"), row.names = FALSE)
print(tests[, c("service", "test", "kba_mean_div_global_mean", "random_low_2.5pct",
                "random_high_97.5pct", "p_adjusted", "result")])

# Compare with the earlier version of the test, which had no land and sea rule
old_file <- file.path(out_dir, "KBA_ES_random_tests_v2.csv")
if (file.exists(old_file)) {
  old <- read.csv(old_file)
  k <- match(paste(tests$service, tests$test), paste(old$service, old$test))
  compare <- data.frame(tests[, c("service", "test", "moved_on")],
                        ratio_old = old$kba_mean_div_global_mean[k], ratio_new = tests$kba_mean_div_global_mean,
                        random_average_old = old$random_average[k], random_average_new = tests$random_average,
                        p_adjusted_old = old$p_adjusted[k], p_adjusted_new = tests$p_adjusted,
                        result_old = old$result[k], result_new = tests$result)
  compare$changed <- ifelse(compare$result_old == compare$result_new, "", "CHANGED")
  write.csv(compare, file.path(out_dir, "KBA_ES_tests_old_vs_new.csv"), row.names = FALSE)
  message(sum(compare$changed == "CHANGED", na.rm = TRUE), " of ", nrow(compare), " test results changed:")
  print(compare[compare$changed == "CHANGED", c("service", "test", "p_adjusted_old", "p_adjusted_new",
                                                "result_old", "result_new")])
} else {
  message("KBA_ES_random_tests_v2.csv is not in out_dir, so no comparison with the earlier test was made")
}

# READING THE TESTS
# * moved_on: whether KBAs were moved around the land or the sea.
# * kba_mean_div_global_mean: KBA mean / global mean for the KBA area used in the test.
# * ratio_in_section_7: the same ratio for ALL KBA area, which is also (% of value) /
#   (% of area) in section 7. The two differ a little because the test leaves out the
#   land part of marine KBAs, the sea part of terrestrial KBAs, and any cells of the ocean
#   layer that are on land. pct_of_kba_area_in_test shows how much was kept. If it is
#   low, or the two ratios are far apart, the test does not describe section 7 well.
# * random_low / random_high: 95% of the random maps fall between these two values.
# * random_average: a check on the test itself. For the "anywhere" test it should be
#   close to 1, because sites placed at random should match the global average. For
#   the "within" test it is the average of the regions around KBAs, so it can be
#   well above or below 1.
# * pct_kba_area_kept: a moved KBA can fall partly outside the area where the
#   service is mapped, and that part is ignored. When this is low (likely for reefs
#   and coasts) the random maps rest on fewer cells and vary more. That makes it
#   harder to reach significance, so "no different from chance" is weak evidence
#   there. It does not change the KBA results themselves (% of value, mean, SD).
