# =============================================================================
# Ecosystem services (ES) provided by protected areas and OECMs ("PAs" below)
# Rachel Neugarten
#
# The same analysis as KBA_ES_analysis.R, for the sites in the WDPA and WD-OECM.
# For each ES raster this script calculates the sum, mean and standard deviation
#   (a) globally, and (b) inside protected areas and OECMs,
# and from those: the % of global ES value in PAs, and how the PA mean and SD
# compare with the global mean and SD. The formulas are the same as for KBAs and
# the output columns match, so the two sets of results can be compared directly.
#
# HOW TO RUN: work down the file one section at a time.
#   Section 1  Settings               edit paths here, nowhere else
#   Section 2  Functions              run once per R session, no output
#   Section 3  Check the ES rasters   quick
#   Section 4  Clean the PAs          SLOW; in chunks (each chunk is saved)
#   Section 5  PA coverage raster     SLOW; in map tiles (each tile is saved)
#   Section 6  ES statistics          one raster at a time (each result is saved)
#   Section 7  Combine the results    quick
#   Section 8  Land and sea groups    once only (result is saved)
#   Section 9  Randomization test     slow; one raster at a time (results are saved)
#   Section 10 Combine the tests      quick
# You can stop R at any time. To carry on, run sections 1-3 again and then the
# section you were in: finished chunks, tiles and rasters are skipped. (Sections 5 and
# 8 also need the sections before them, which only take a few minutes when they are
# finished.) If you change
# an input or a setting, delete the matching files in out_dir (or use a new one).
#
# WHICH SITES ARE INCLUDED
# These are the default rules of wdpa_clean() in the wdpar package
# (https://prioritizr.github.io/wdpar/, Hanson 2022, doi:10.21105/joss.04594):
# * Only sites with status Designated, Inscribed or Established are kept. Proposed,
#   Adopted and Not Reported sites are left out.
# * UNESCO-MAB Biosphere Reserves are left out, because much of their area (buffer
#   and transition zones) is often not protected.
# * Sites that exist only as points are NOT included, as only the polygon files are
#   read. (wdpar would draw a circle of the reported area around each point.)
#
# HOW THE GEOMETRY IS CLEANED
# wdpa_clean() itself is not called. For the global data its authors advise 32 GB of
# memory, at least a full day, and switching off its overlap step. This script does
# the equivalent work in small chunks, with the same steps used for the KBAs:
# repair, trim at the 180 degree line, project, repair again.
# * Overlaps: many sites overlap (e.g. a national park that is also a World Heritage
#   Site). They are not cut out of the polygons. Instead every 2 km cell is split into
#   10 x 10 small squares, and each square counts once however many sites cover it.
#
# METHOD
# * PAs are converted to a raster holding the FRACTION (0-1) of each 2 km cell
#   that is inside any PA.
# * PA sum  = sum(fraction * ES)
#   PA mean = sum(fraction * ES) / sum(fraction)
#   PA SD   = sqrt(sum(fraction * (ES - PA mean)^2) / sum(fraction))
#   The global values use the same formulas with fraction = 1 in every cell.
# * Each service is analysed only over the cells where its own raster has data, both
#   globally and inside PAs, so land never dilutes a marine mean, or the reverse.
# =============================================================================


# 1. SETTINGS -----------------------------------------------------------------

library(terra)   # the only package needed. install.packages("terra")

gis_dir <- "C:/Users/rneugarten/OneDrive - Wildlife Conservation Society/_WCS/GIS_WCS"
es_dir  <- file.path(gis_dir, "EcosystemServices_ChaplinKramer/EcosystemServices_2km")
# Folder holding the three sub-folders (_shp_0, _shp_1, _shp_2)
pa_dir  <- file.path(gis_dir, "Protected areas/WDPA_WDOECM_Dec2026_Public_wdpca_shp")
# Needs plenty of free disk space (allow 20 GB). Do not commit this folder to GitHub.
out_dir <- "C:/Users/rneugarten/Documents/Github/kbas_es/outputs/PA_ES_2026"

# Which sites to include (see the notes at the top)
keep_status <- c("Designated", "Inscribed", "Established")
exclude_unesco_mab <- TRUE

# Number of sites to clean at a time. If R runs out of memory in section 4, delete
# the PA_chunks folder in out_dir, use a smaller number here, and start section 4 again.
chunk_size <- 2500

# Sites to leave out of the map because their geometry is broken beyond repair.
# Normally empty. Section 4 explains. Example: skip_sites <- c("12345", "555_A")
skip_sites <- c()

# Rasters in which 0 means "service not applicable here" rather than "none".
# Keep this the same as in the KBA script.
zero_is_nodata <- c()

# Rasters to leave out. coastalprotection_norm is the same data as
# coastalprotection_norm_onshore.
drop_layers <- c("realized_coastalprotection_norm")

# Reef tourism is stored as deciles (1-10) of dollar value, not dollars. An extra
# layer, 1 = top decile and 0 = any other mapped cell, is made from it. For that
# layer "pct_of_global_ES_in_PAs" is the % of top-decile cells inside PAs.
reef_tourism_layer <- "realized_reeftourism_Modelled_Total_Dollar_Value"

# Randomization test (section 9): number of random maps
n_random <- 999

# Marine layers. In the randomization test PAs are moved only at sea for these, and
# only on land for all the other layers.
# * ocean_layer is the one that covers the whole ocean. It is used to find the sea.
# * coastal_sea_layers cover only reefs or shallow water.
ocean_layer <- "realized_marinefish_watson_2010_2014"
coastal_sea_layers <- c("realized_coastalprotection_barrierreef",
                        "realized_coastalprotection_norm_offshore",
                        "realized_reeftourism_Modelled_Total_Dollar_Value",
                        "reef_tourism_top_decile")

chunk_dir <- file.path(out_dir, "PA_chunks")
tile_dir  <- file.path(out_dir, "PA_tiles")
frac_file  <- file.path(out_dir, "PA_fraction.tif")
realm_file <- file.path(out_dir, "PA_realm.csv")
zone_file  <- file.path(out_dir, "land_sea_zones.tif")
zone_frac_files <- c(land = file.path(out_dir, "PA_fraction_land_test.tif"),
                     sea  = file.path(out_dir, "PA_fraction_sea_test.tif"))
group_files <- c(land = file.path(out_dir, "PA_groups_land.rds"),
                 sea  = file.path(out_dir, "PA_groups_sea.rds"))
test_dir   <- file.path(out_dir, "random_tests_land_sea")
for (d in c(out_dir, chunk_dir, tile_dir, file.path(out_dir, "by_service"), test_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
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

# Apply a geometry step to all sites at once. If one bad site makes that fail, do
# them one by one and leave out only the sites that cannot be processed.
# (terra also attaches the wrong site IDs if makeValid() drops a site, leaving more
# rows of IDs than polygons. Working one by one avoids that too.)
apply_safely <- function(v, fun) {
  out <- tryCatch(fun(v), error = function(e) NULL)
  if (!is.null(out) && nrow(out) == nrow(values(out)) && geomtype(out) == "polygons") return(out)
  parts <- lapply(seq_len(nrow(v)), function(i) {
    p <- tryCatch(fun(v[i]), error = function(e) NULL)
    # A site with no area can turn into a line or nothing at all
    if (is.null(p) || nrow(p) == 0 || geomtype(p) != "polygons" || !is.finite(xmin(p))) NULL else p
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) return(v[0])
  do.call(rbind, parts)
}

repair <- function(v) {
  bad <- !is.valid(v)
  if (!any(bad)) return(v)
  fixed <- apply_safely(v[bad], makeValid)
  if (nrow(fixed) == 0) return(v[!bad])
  rbind(v[!bad], fixed)
}

# Clean one chunk of sites (row number in `chunks`) and save it. Skips if done.
clean_chunk <- function(i) {
  name <- chunks$name[i]
  # The check table is written last, so if it exists the chunk is finished
  check_file <- file.path(chunk_dir, paste0(name, "_check.csv"))
  if (file.exists(check_file)) { message(i, " ", name, ": already done"); return(invisible()) }
  started <- Sys.time()
  message(i, " of ", nrow(chunks), " ", name, ": running ...")

  f <- pa_files[chunks$part[i]]
  sql <- sprintf('SELECT * FROM "%s" LIMIT %d OFFSET %d', tools::file_path_sans_ext(basename(f)),
                 as.integer(chunks$n[i]), as.integer(chunks$skip[i]))
  v <- vect(f, query = sql)
  a <- values(v)
  # Column names changed in late 2025; the older names are accepted too
  pick <- function(new, old) {
    col <- intersect(c(new, old), names(a))[1]
    if (is.na(col)) stop("No column called ", new, ". Columns: ", paste(names(a), collapse = ", "))
    if (is.character(a[[col]])) trimws(a[[col]]) else a[[col]]
  }
  type <- as.character(pick("SITE_TYPE", "PA_DEF"))
  type[type == "1"] <- "PA"; type[type == "0"] <- "OECM"
  info <- data.frame(row = chunks$skip[i] + seq_len(nrow(a)),
                     site_pid = as.character(pick("SITE_PID", "WDPA_PID")),
                     site_type = type, iso3 = pick("ISO3", NULL),
                     status = pick("STATUS", NULL), desig = pick("DESIG_ENG", NULL),
                     reported_gis_km2 = as.numeric(pick("GIS_AREA", NULL)))
  info$use <- "yes"
  if (exclude_unesco_mab) info$use[grepl("UNESCO-MAB", info$desig, fixed = TRUE)] <- "no: UNESCO-MAB"
  info$use[!info$status %in% keep_status] <- "no: status"

  values(v) <- data.frame(row = info$row)
  v <- v[info$use == "yes"]
  info[c("km2_before", "km2_after", "xmin", "xmax", "ymin", "ymax")] <- NA_real_
  info$repaired <- FALSE

  if (nrow(v) > 0) v <- v[is.finite(site_boxes(v)[, 1])]   # drop records with no shape
  if (nrow(v) > 0) {
    info$repaired[match(v$row[!is.valid(v)], info$row)] <- TRUE
    v <- repair(v)
    if (!is.lonlat(v)) v <- project(v, "EPSG:4326")

    # Trim a sliver (about 1 m) at the 180 degree line and the poles. Points that sit
    # on or just past 180 can jump to the other side of the map when projected, which
    # smears the polygon across the whole globe. Only sites that reach the edge need it.
    e <- 1e-5
    box <- site_boxes(v)
    edge <- box[, 1] < -180 + e | box[, 2] > 180 - e | box[, 3] < -90 + e | box[, 4] > 90 - e
    if (any(edge)) {
      trimmed <- apply_safely(v[edge], function(x) crop(x, ext(-180 + e, 180 - e, -90 + e, 90 - e)))
      v <- if (nrow(trimmed) > 0) rbind(v[!edge], trimmed) else v[!edge]
    }
  }
  if (nrow(v) > 0) {
    # Add points along long straight edges so that they curve correctly
    v <- densify(v, interval = 0.1, flat = TRUE)  # 0.1 degrees
    info$km2_before[match(v$row, info$row)] <- expanse(v, unit = "km", transform = TRUE)
    v <- repair(project(v, crs(template)))
    if (nrow(v) != nrow(values(v))) stop("Site IDs no longer match the polygons in ", name)
    k <- match(v$row, info$row)
    info$km2_after[k] <- expanse(v, unit = "km", transform = FALSE)
    info[k, c("xmin", "xmax", "ymin", "ymax")] <- site_boxes(v)
    writeVector(v, file.path(chunk_dir, paste0(name, ".gpkg")), overwrite = TRUE)
  }

  part <- paste0(check_file, "_unfinished")
  write.csv(info, part, row.names = FALSE)
  file.rename(part, check_file)
  message("   ", sum(info$use == "yes"), " of ", nrow(info), " sites kept, ", sum(info$repaired),
          " repaired, ", round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), " minutes")
  invisible()
}

# Bounding box of every site: xmin, xmax, ymin, ymax
site_boxes <- function(v) {
  t(vapply(seq_len(nrow(v)), function(i) as.vector(ext(v[i])), numeric(4)))
}

# Make one map tile (row number in `tiles`) of the PA coverage raster, from the given
# sites, and save it as `file`. Skips if done.
make_tile <- function(i, file, sites) {
  if (file.exists(file)) return(invisible())
  t <- tiles[i, ]
  tile <- rast(ext(t$xmin, t$xmax, t$ymin, t$ymax), nrows = t$nrow, ncols = t$ncol, crs = crs(template))
  hit <- sites$xmax > t$xmin & sites$xmin < t$xmax & sites$ymax > t$ymin & sites$ymin < t$ymax
  if (!any(hit)) {
    out <- init(tile, 0)
  } else {
    # 10 x 10 small squares per cell. A square is covered if its centre is in any PA.
    fine <- disagg(tile, 10)
    covered <- logical(ncell(fine))
    # Read the sites from the chunk files, and draw up to about 20,000 at a time
    n_sites <- table(sites$chunk[hit])
    for (batch in split(names(n_sites), cumsum(n_sites) %/% 20000)) {
      v <- lapply(batch, function(chunk) {
        s <- vect(file.path(chunk_dir, paste0(chunk, ".gpkg")), extent = ext(tile))
        s[s$row %in% sites$row[hit & sites$chunk == chunk]]
      })
      v <- do.call(rbind, v[vapply(v, nrow, numeric(1)) > 0])
      if (is.null(v)) next
      covered <- covered | !is.na(values(rasterize(v, fine), mat = FALSE))
    }
    out <- aggregate(setValues(fine, as.numeric(covered)), 10, "mean")
  }
  # Temporary name first, so an interrupted run is not mistaken for a finished one
  part <- sub("\\.tif$", "_unfinished.tif", file)
  writeRaster(out, part, datatype = "FLT4S", overwrite = TRUE)
  file.rename(part, file)
  invisible()
}

# Sum, mean and SD of one ES raster, globally and inside PAs. Reads the rasters
# a strip at a time, twice: first for the sums and means, then for the SDs.
es_stats <- function(es, frac, zero_as_na = FALSE) {
  if (!compareGeom(es, frac, stopOnError = FALSE)) stop("ES raster and PA raster do not line up")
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
    global_sum = sum_g, pa_sum = sum_k,
    pct_of_global_ES_in_PAs = 100 * sum_k / sum_g,
    pct_of_service_area_in_PAs = 100 * sum_w / n,
    global_mean = mean_g, pa_mean = mean_k,
    pa_mean_vs_global_pct_diff = 100 * (mean_k - mean_g) / mean_g,
    global_sd = sd_g, pa_sd = sd_k,
    pa_sd_vs_global_ratio = sd_k / sd_g,
    global_cells = n, pa_cells = sum_w,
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
  res <- es_stats(rast(es_files[i]), rast(frac_file),
                  zero_as_na = name %in% zero_is_nodata)
  res <- cbind(service = name, zeros_ignored = name %in% zero_is_nodata, res)
  write.csv(res, out_file, row.names = FALSE)
  message("   ", round(res$pct_of_global_ES_in_PAs, 1), "% of global value is in PAs")
  invisible(res)
}

# Find groups of touching PA cells, for the randomization test. PAs that overlap
# or touch belong to one group and are moved together, because they are not
# independent of each other. Returns one row per PA cell.
# (terra::patches does the same job but is very slow on a raster of this size.)
group_pa_cells <- function(frac) {
  nc <- ncol(frac)
  w <- values(frac, mat = FALSE)
  n_cells <- length(w)
  cell <- which(w > 0)
  w <- w[cell]
  col <- (cell - 1) %% nc + 1

  # Step 1: unbroken runs of PA cells along each row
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

# Randomization test for one raster. Each group of PA cells keeps its size and
# shape but is moved to a random place where the service is mapped. The mean ES
# value inside the moved PAs is recorded, and this is repeated n_random times.
# If the real PA mean is higher (or lower) than nearly all the random ones, the
# result is unlikely to be due to chance.
#   max_move_km = Inf   PAs can go anywhere the service is mapped
#   max_move_km = 1000  each group stays within 1000 km (east-west and north-south)
#                       of its real place, so regions are compared with themselves
# LAND AND SEA ARE KEPT APART (prepared in section 8)
# * For marine services, Marine PAs and the sea part of Coastal PAs are moved around
#   the sea.
# * For land services, Terrestrial PAs and the land part of Coastal PAs are moved
#   around the land.
# * If part of a moved group falls outside the area where the service is mapped (for
#   example, off the coast for a land service), that part is ignored.
#
# This is much faster than the KBA version, to cope with millions of
# cells. Neighbouring cells in a row with equal coverage are handled as one "run",
# and the ES total of a run is looked up from running totals of the raster.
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

  # PA cells where this service is mapped, sorted by group
  k <- readRDS(group_files[[zone]])
  k <- k[is_mapped[k$cell], ]
  if (nrow(k) == 0) stop("No PA cells where this service is mapped")
  k <- k[order(k$group), ]
  g <- match(k$group, unique(k$group))
  size <- tabulate(g)
  first <- cumsum(c(1, size))[seq_along(size)]
  pa_mean <- sum(k$w * x[k$cell]) / sum(k$w)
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

  section_7 <- read.csv(file.path(out_dir, "by_service", paste0(name, ".csv")))
  p_high <- (1 + sum(random_mean >= pa_mean)) / (n_random + 1)
  p_low  <- (1 + sum(random_mean <= pa_mean)) / (n_random + 1)
  res <- data.frame(
    service = name, test = label, moved_on = zone, pa_groups = length(size),
    pct_area_in_largest_group = 100 * max(group_area) / total_area,
    pa_mean_div_global_mean = pa_mean / global_mean,
    ratio_in_section_7 = section_7$pa_mean / section_7$global_mean,
    pct_of_pa_area_in_test = 100 * total_area / section_7$pa_cells,
    random_average = mean(random_mean) / global_mean,
    random_low_2.5pct = quantile(random_mean, 0.025, names = FALSE) / global_mean,
    random_high_97.5pct = quantile(random_mean, 0.975, names = FALSE) / global_mean,
    z_score = (pa_mean - mean(random_mean)) / sd(random_mean),
    p_value = min(1, 2 * min(p_high, p_low)),
    pct_pa_area_kept = 100 * mean(kept),
    n_random = n_random)
  write.csv(res, out_file, row.names = FALSE)
  message("   PA mean / global mean = ", round(res$pa_mean_div_global_mean, 2),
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

# All rasters must share one grid (projection, extent, cell size)
template <- rast(rast(es_files[1]))
for (i in seq_along(es_files)) {
  r <- rast(es_files[i])
  if (nlyr(r) != 1) stop(es_files[i], " has more than one layer")
  es_table$same_grid[i] <- isTRUE(compareGeom(r, template, stopOnError = FALSE))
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

if (!all(es_table$same_grid)) stop("Some rasters are on a different grid (see es_table)")
# Sums and means of cells are only right if all cells cover the same area
if (!all(es_table$equal_area)) stop("Some rasters are not in an equal-area projection (see es_table)")

# WHAT TO LOOK FOR IN THE TABLE
# * min: a value such as -9999 means "no data" is stored as a real number and must
#   be fixed before going on.
# * pct_nodata and pct_zero_of_data: a marine raster should be no-data on land. If
#   it is 0 on land instead, pct_nodata is low, pct_zero_of_data is high, and its
#   global mean would be averaged over land too. Add that raster to zero_is_nodata
#   in section 1. This changes means and SDs, but never the % of global ES.


# 4. CLEAN THE PROTECTED AREAS ------------------------------------------------
# TIP: in OneDrive, right-click the protected areas folder and choose "Always keep
# on this device" first, so that the files are not downloaded while R is reading them.

# The three polygon files have the same name, so they are found by their sub-folders
pa_files <- list.files(pa_dir, pattern = "polygons\\.shp$", recursive = TRUE, full.names = TRUE)
print(pa_files)
if (length(pa_files) != 3) stop("Expected 3 polygon shapefiles but found ", length(pa_files), ". Check pa_dir")

# Divide each file into chunks
chunks <- do.call(rbind, lapply(seq_along(pa_files), function(p) {
  n <- nrow(vect(pa_files[p], proxy = TRUE))
  skip <- seq(0, n - 1, by = chunk_size)
  data.frame(name = sprintf("part%d_from%07d", p, skip + 1), part = p, skip = skip,
             n = pmin(chunk_size, n - skip))
}))
message(format(sum(chunks$n), big.mark = ","), " sites in ", nrow(chunks), " chunks")

# Run one chunk first, to see how long it takes ...

clean_chunk(1)

# ... then the rest. You can stop this at any time and run it again later. Chunks
# differ a lot in time, because some sites have extremely detailed boundaries.

for (i in seq_len(nrow(chunks))) clean_chunk(i)

# Check the result. READ THIS BEFORE GOING ON.
check_files <- file.path(chunk_dir, paste0(chunks$name, "_check.csv"))
if (!all(file.exists(check_files))) stop(sum(!file.exists(check_files)), " chunks are not finished yet")
sites <- do.call(rbind, lapply(seq_len(nrow(chunks)), function(i) {
  cbind(chunk = chunks$name[i], read.csv(check_files[i], colClasses = c(site_pid = "character")))
}))
message("Sites read, by type and whether they are used:")
print(table(sites$use, sites$site_type, useNA = "ifany"))
print(table(status = sites$status, useNA = "ifany"))

# Two checks on each site. (1) Its area should not change when it is projected.
# (2) Its area should be close to the one UNEP-WCMC calculated (GIS_AREA).
# "lost" means that nothing was left of the site after the repair.
used <- sites[sites$use == "yes", ]
differs <- function(a, b, pct, km2) !is.na(a) & !is.na(b) & abs(a - b) > km2 & abs(a - b) > pct / 100 * b
used$problem <- ""
used$problem[differs(used$km2_after, used$reported_gis_km2, 10, 10)] <- "differs from GIS_AREA"
used$problem[differs(used$km2_after, used$km2_before, 2, 1)] <- "changed when projected"
used$problem[is.na(used$km2_after)] <- "lost"
problems <- used[used$problem != "", c("site_pid", "site_type", "iso3", "problem", "reported_gis_km2",
                                       "km2_before", "km2_after", "repaired", "chunk")]
problems <- problems[order(-abs(problems$km2_after - problems$reported_gis_km2)), ]
write.csv(problems, file.path(out_dir, "check_PA_problems.csv"), row.names = FALSE)
message(format(nrow(used), big.mark = ","), " sites used, ", sum(used$repaired), " needed repair, ",
        nrow(problems), " to check (see check_PA_problems.csv). The largest differences:")
print(head(problems, 10))

# WHAT TO LOOK FOR
# * A few small problems among so many sites are normal and will not affect a global
#   result. Look for sites where km2_after is thousands of km2 LARGER than
#   reported_gis_km2: a failed repair can make a polygon that covers a continent.
#   Add the site_pid of any such site to skip_sites in section 1 and run that line.
# * "lost" sites are usually specks with no real area.


# 5. PA COVERAGE RASTER -------------------------------------------------------
# The world is divided into tiles of 1000 x 1000 km. Run section 4 first in the
# same R session (finished chunks are skipped), because this uses its `sites` table.
# If you change skip_sites after this section, delete the PA_tiles folder and
# everything made after it (the coverage raster, groups, by_service, and
# random_tests_land_sea).

sites <- sites[!is.na(sites$km2_after) & !sites$site_pid %in% skip_sites, ]

tile_cells <- 500
tiles <- expand.grid(col = seq(1, ncol(template), by = tile_cells),
                     row = seq(1, nrow(template), by = tile_cells))
tiles$ncol <- pmin(tile_cells, ncol(template) - tiles$col + 1)
tiles$nrow <- pmin(tile_cells, nrow(template) - tiles$row + 1)
tiles$xmin <- xmin(template) + (tiles$col - 1) * xres(template)
tiles$xmax <- tiles$xmin + tiles$ncol * xres(template)
tiles$ymax <- ymax(template) - (tiles$row - 1) * yres(template)
tiles$ymin <- tiles$ymax - tiles$nrow * yres(template)
tiles$file <- file.path(tile_dir, paste0("tile_", seq_len(nrow(tiles)), ".tif"))

if (file.exists(frac_file)) {
  message("PA raster already made")
} else {
  pb <- txtProgressBar(max = nrow(tiles), style = 3)
  for (i in seq_len(nrow(tiles))) { make_tile(i, tiles$file[i], sites); setTxtProgressBar(pb, i) }
  close(pb)
  part <- sub("\\.tif$", "_unfinished.tif", frac_file)
  merge(sprc(tiles$file), filename = part, datatype = "FLT4S", overwrite = TRUE)
  file.rename(part, frac_file)
}

# Look at the map. There should be no horizontal streaks and no missing squares.
pa_fraction <- rast(frac_file)
plot(pa_fraction, main = "Fraction of each cell inside a protected area or OECM")

# Total area, with overlaps counted once
pa_km2 <- global(pa_fraction, "sum", na.rm = TRUE)[[1]] * prod(res(pa_fraction) * linearUnits(pa_fraction)) / 1e6
message("PA area without overlaps: ", format(round(pa_km2), big.mark = ","), " km2")
message("PA area if overlaps were counted more than once: ",
        format(round(sum(sites$km2_after)), big.mark = ","), " km2")


# 6. ES STATISTICS ------------------------------------------------------------
# Run one raster at a time, using its row number in es_table ...

run_service(1)

# ... or several, or all that are left (finished ones are skipped):

for (i in seq_along(es_files)) run_service(i)


# 7. COMBINE THE RESULTS ------------------------------------------------------

done <- file.path(out_dir, "by_service", paste0(es_table$service, ".csv"))
if (!all(file.exists(done))) warning("Not finished yet: ", paste(es_table$service[!file.exists(done)], collapse = ", "))
results <- do.call(rbind, lapply(done[file.exists(done)], read.csv))
results <- results[order(-results$pct_of_global_ES_in_PAs), ]
write.csv(results, file.path(out_dir, "PA_ES_results.csv"), row.names = FALSE)
print(results[, c("service", "pct_of_global_ES_in_PAs", "pct_of_service_area_in_PAs",
                  "pa_mean_vs_global_pct_diff", "pa_sd_vs_global_ratio")])

# READING THE RESULTS
# * pct_of_global_ES_in_PAs: share of the global total that is inside PAs.
# * pct_of_service_area_in_PAs: share of the area where the service is mapped that
#   is inside PAs. If PAs hold 20% of the value in 10% of the area, they provide
#   twice what their size alone would predict.
# * pa_mean_vs_global_pct_diff: (PA mean - global mean) / global mean, in %.
# * pa_sd_vs_global_ratio: above 1 means values vary more inside PAs than globally.
# * "Global" includes the PAs themselves. It is not an inside/outside comparison.


# 8. LAND AND SEA GROUPS ------------------------------------------------------
# Marine PAs are only moved around the sea and terrestrial PAs only around the land.
# RUN SECTIONS 1 TO 5 FIRST in the same R session. Finished work in them is skipped.
#
# The REALM column of the WDPA decides where each PA belongs:
#   Marine       sea only. Any land it includes is left out of the test.
#   Terrestrial  land only. Any sea it includes is left out of the test.
#   Coastal      divided at the shore: its land part is moved on land and its sea part
#                at sea, as separate groups.
# This affects only the test. The results in section 7 still use all PA area.

# Step 1: read REALM (takes a few minutes, once)
if (!file.exists(realm_file)) {
  realm <- do.call(rbind, lapply(seq_along(pa_files), function(p) {
    message("Reading REALM from file ", p, " ...")
    sql <- sprintf('SELECT * FROM "%s"', tools::file_path_sans_ext(basename(pa_files[p])))
    a <- vect(pa_files[p], query = sql, what = "attributes")
    if (!"REALM" %in% names(a)) stop("No column called REALM. Columns: ", paste(names(a), collapse = ", "))
    data.frame(part = p, row = seq_len(nrow(a)), site_pid = trimws(a$SITE_PID), realm = trimws(a$REALM))
  }))
  write.csv(realm, realm_file, row.names = FALSE)
}
realm <- read.csv(realm_file, colClasses = c(site_pid = "character"))
# Match on file number and row number, combined into one number
k <- match(chunks$part[match(sites$chunk, chunks$name)] * 1e7 + sites$row, realm$part * 1e7 + realm$row)
wrong <- which(is.na(k) | realm$site_pid[k] != sites$site_pid)
if (length(wrong) > 0) {
  print(head(cbind(sites[wrong, c("chunk", "row", "site_pid")], site_pid_in_realm = realm$site_pid[k[wrong]])))
  stop("REALM does not line up with ", length(wrong), " sites (the first ones are shown above)")
}
sites$realm <- realm$realm[k]
print(table(REALM = sites$realm, useNA = "ifany"))
if (!all(sites$realm %in% c("Marine", "Terrestrial", "Coastal"))) {
  message("Sites with any other REALM value are treated as Coastal")
}

# Step 2: which cells are land and which are sea?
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

# Which cells belong to each side. No-data cells (such as deserts) stay with the land,
# so that they do not break up a group.
zone_codes <- list(land = c(0, 1, 3), sea = c(2, 3))
left_out <- c(land = "Marine", sea = "Terrestrial")

# Step 3: PA coverage without the PAs that do not belong on that side. SLOW, like
# section 5, but only tiles that can differ from section 5 are made again. Finished
# tiles are skipped, so you can stop and restart.
for (side in c("land", "sea")) {
  if (file.exists(zone_frac_files[[side]])) { message(side, ": PA raster already made"); next }
  message("PA raster for ", side, " ...")
  dir.create(file.path(out_dir, paste0("PA_tiles_", side)), showWarnings = FALSE)
  keep <- !sites$realm %in% left_out[[side]]
  out  <- sites[!keep, ]
  use  <- sites[keep, ]
  files <- tiles$file
  pb <- txtProgressBar(max = nrow(tiles), style = 3)
  for (i in seq_len(nrow(tiles))) {
    t <- tiles[i, ]
    differs_here <- any(out$xmax > t$xmin & out$xmin < t$xmax & out$ymax > t$ymin & out$ymin < t$ymax) &&
      any(values(crop(rast(zone_file), ext(t$xmin, t$xmax, t$ymin, t$ymax))) %in% setdiff(zone_codes[[side]], 0))
    if (differs_here) files[i] <- file.path(out_dir, paste0("PA_tiles_", side), basename(files[i]))
    make_tile(i, files[i], use)
    setTxtProgressBar(pb, i)
  }
  close(pb)
  part <- sub("\\.tif$", "_unfinished.tif", zone_frac_files[[side]])
  merge(sprc(files), filename = part, datatype = "FLT4S", overwrite = TRUE)
  file.rename(part, zone_frac_files[[side]])
}

# Step 4: find groups of touching PA cells, separately for land and sea
for (side in c("land", "sea")) {
  if (file.exists(group_files[[side]])) { message(side, ": groups already made"); next }
  message("Finding groups of touching PA cells: ", side, " ...")
  w <- values(rast(zone_frac_files[[side]]), mat = FALSE)
  w[!values(rast(zone_file), mat = FALSE) %in% zone_codes[[side]]] <- 0
  part <- paste0(group_files[[side]], "_unfinished")
  saveRDS(group_pa_cells(setValues(template, w)), part)
  file.rename(part, group_files[[side]])
  rm(w); invisible(gc())
}

# How large are the groups? PAs often touch, so whole networks can join up into one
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
# Do PAs hold more (or less) of each service than sites of the same sizes and
# shapes placed at random, on land for land services and at sea for marine services?
# Run one first to see how long it takes ...

run_random_test(1)

# ... then the rest (finished ones are skipped):

for (i in seq_along(es_files)) run_random_test(i)

# Second test. PAs are concentrated in some parts of the world. This version moves
# them only within 1000 km, to ask whether PAs are above average FOR THEIR REGION.

for (i in seq_along(es_files)) run_random_test(i, max_move_km = 1000)


# 10. COMBINE THE TESTS -------------------------------------------------------

test_files <- list.files(test_dir, pattern = "\\.csv$", full.names = TRUE)
tests <- do.call(rbind, lapply(test_files, read.csv))
# With 20+ services, 1 in 20 would look significant by luck at p < 0.05. This
# adjusts the p-values for that (Benjamini-Hochberg), separately for each test.
tests$p_adjusted <- ave(tests$p_value, tests$test, FUN = function(p) p.adjust(p, "BH"))
tests$result <- ifelse(tests$p_adjusted >= 0.05, "no different from chance",
                       ifelse(tests$z_score > 0, "MORE than expected", "LESS than expected"))
tests <- tests[order(tests$test, -tests$pa_mean_div_global_mean), ]
write.csv(tests, file.path(out_dir, "PA_ES_random_tests_land_sea.csv"), row.names = FALSE)
print(tests[, c("service", "test", "pa_mean_div_global_mean", "random_low_2.5pct",
                "random_high_97.5pct", "p_adjusted", "result")])

# READING THE TESTS
# * moved_on: whether PAs were moved around the land or the sea.
# * pa_mean_div_global_mean: PA mean / global mean for the PA area used in the test.
# * ratio_in_section_7: the same ratio for ALL PA area, which is also (% of value) /
#   (% of area) in section 7. The two differ a little because the test leaves out the
#   land part of Marine PAs, the sea part of Terrestrial PAs, and any cells of the ocean
#   layer that are on land. pct_of_pa_area_in_test shows how much was kept. If it is
#   low, or the two ratios are far apart, the test does not describe section 7 well.
# * random_low / random_high: 95% of the random maps fall between these two values.
# * random_average: a check on the test itself. For the "anywhere" test it should be
#   close to 1, because sites placed at random should match the global average. For
#   the "within" test it is the average of the regions around PAs, so it can be
#   well above or below 1.
# * pct_pa_area_kept: a moved PA can fall partly outside the area where the
#   service is mapped, and that part is ignored. When this is low (likely for reefs
#   and coasts) the random maps rest on fewer cells and vary more. That makes it
#   harder to reach significance, so "no different from chance" is weak evidence
#   there. It does not change the PA results themselves (% of value, mean, SD).
