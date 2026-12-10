# Land-cover layers for display only (the test itself always uses the 10 m pixel under each point)
#
# The ESA WorldCover 2021 tiles (10 m pixels, about 270 MB) are too large to draw, so this script coarsens them once and
# stores small files in data/:
#   tree_cover_display.tif   share of tree-cover pixels (class 10) in each 0.005 degree cell (about 0.4 x 0.55 km),
#                            in percent, kept only within 30 km of a record; used under the dots of the interactive map
#   schematic_landcover.tif  tree-cover and water shares in 0.001 degree cells (about 75 x 110 m) around the example
#                            record of the matched-set figure
#   schematic_pixels.csv     the original 10 m pixels within 100 m of the example record and of its five random points
#
# Needs the raw tiles (code/download_worldcover.R) in WORLDCOVER_DIR, by default ../../ESA_WorldCover_2021/.
# Run from the project folder or R/:  Rscript R/prepare_landcover.R
# Takes a few minutes; the other scripts only read the small output files.

suppressPackageStartupMessages({
  library(terra)
  library(sf)
})
here <- if (file.exists("data/matched_sets.csv")) "." else ".."
tiles <- Sys.glob(file.path(Sys.getenv("WORLDCOVER_DIR", file.path(here, "..", "..", "ESA_WorldCover_2021")), "*_Map.tif"))
stopifnot(length(tiles) == 5)
wc <- vrt(tiles)
EXAMPLE_POINT <- 16784                         # archive point of the example record (as in code/sample_lib.R)

# Share of tree-cover and water pixels in blocks of fact x fact pixels. Reads several block rows at a time and counts
# pixels per block with one tabulate() call: code 0 = no data, 1 = other land, 2 = tree cover, 3 = water.
block_share <- function(r, fact, row0 = 1, col0 = 1, nr = nrow(r) %/% fact, nc = ncol(r) %/% fact, strip = 10) {
  tree <- water <- matrix(NA_real_, nr, nc)
  w <- nc * fact
  block <- rep(rep(seq_len(nc) - 1L, each = fact), times = fact)      # block column of each pixel in one block row
  for (i0 in seq(1, nr, by = strip)) {
    k <- min(strip, nr - i0 + 1)
    v <- values(r, row = row0 + (i0 - 1) * fact, nrows = k * fact, col = col0, ncols = w, mat = FALSE)
    for (j in seq_len(k)) {
      s <- v[(j - 1) * fact * w + seq_len(fact * w)]
      code <- 1L + (s == 10) + 2L * (s == 80)
      code[is.na(s) | s == 0] <- 0L
      count <- matrix(tabulate(block * 4L + code + 1L, nbins = 4L * nc), 4)
      n <- colSums(count[2:4, , drop = FALSE])
      tree[i0 + j - 1, ] <- ifelse(n > 0, count[3, ] / n, NA)
      water[i0 + j - 1, ] <- ifelse(n > 0, count[4, ] / n, NA)
    }
  }
  x0 <- xmin(r) + (col0 - 1) * xres(r)
  y1 <- ymax(r) - (row0 - 1) * yres(r)
  out <- rast(nrows = nr, ncols = nc, nlyrs = 2, crs = crs(r),
              extent = ext(x0, x0 + nc * fact * xres(r), y1 - nr * fact * yres(r), y1))
  values(out) <- cbind(as.vector(t(tree)), as.vector(t(water)))
  names(out) <- c("tree", "water")
  out
}

records <- read.csv(file.path(here, "data", "artillery_records.csv"))
sets <- read.csv(file.path(here, "data", "matched_sets.csv"))

# ---- 1. Map layer: 0.005 degree cells (60 x 60 pixels), within 30 km of a record ----------------------------------
t0 <- Sys.time()
cl <- parallel::makeCluster(length(tiles))                  # one worker per tile
parallel::clusterExport(cl, "block_share")
parts <- parallel::parLapply(cl, tiles, function(f) {
  suppressPackageStartupMessages(library(terra))
  wrap(block_share(rast(f), 60, strip = 4)[["tree"]])
})
parallel::stopCluster(cl)
tree <- do.call(merge, lapply(parts, unwrap))
cat(sprintf("Map layer done after %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
pts <- st_as_sf(records, coords = c("lon", "lat"), crs = 4326)
zone <- st_transform(st_union(st_buffer(st_transform(pts, 3035), 30000)), 4326)
tree <- mask(crop(tree, vect(zone), snap = "out"), vect(zone))
writeRaster(round(100 * tree), file.path(here, "data", "tree_cover_display.tif"), datatype = "INT1U", NAflag = 255,
            gdal = c("COMPRESS=DEFLATE"), overwrite = TRUE)

# ---- 2. Matched-set figure: 0.001 degree cells (12 x 12 pixels) around the example record --------------------------
ex <- sets[sets$set == records$record_id[records$archive_point == EXAMPLE_POINT], ]
stopifnot(nrow(ex) == 6, ex$role[1] == "record")
kx <- ex$x_km[1] / ex$lon[1]                       # km per degree in the frame the 30 km circle was drawn in
ky <- ex$y_km[1] / ex$lat[1]
half <- 34                                         # km on each side of the record
col0 <- floor((ex$lon[1] - half / kx - xmin(wc)) / xres(wc) / 12) * 12 + 1
row0 <- floor((ymax(wc) - (ex$lat[1] + half / ky)) / yres(wc) / 12) * 12 + 1
nc <- ceiling(2 * half / kx / xres(wc) / 12)
nr <- ceiling(2 * half / ky / yres(wc) / 12)
local <- block_share(wc, 12, row0, col0, nr, nc)
writeRaster(round(100 * local), file.path(here, "data", "schematic_landcover.tif"), datatype = "INT1U", NAflag = 255,
            gdal = c("COMPRESS=DEFLATE"), overwrite = TRUE)

# ---- 3. The original 10 m pixels within 100 m of each point of the example set --------------------------------------
mx <- 111320 * cos(ex$lat[1] * pi / 180)           # metres per degree at the example
my <- 110574
pix <- do.call(rbind, lapply(seq_len(nrow(ex)), function(k) {
  box <- ext(ex$lon[k] + c(-1, 1) * 100 / mx, ex$lat[k] + c(-1, 1) * 100 / my)
  d <- as.data.frame(crop(wc, box, snap = "out"), xy = TRUE)
  names(d)[3] <- "class"
  at <- extract(wc, cbind(ex$lon[k], ex$lat[k]))[[1]]
  stopifnot((at == 10) == (ex$on_tree[k] == 1))   # same answer as the stored result
  data.frame(point = k - 1, role = ex$role[k], dx_m = (d$x - ex$lon[k]) * mx, dy_m = (d$y - ex$lat[k]) * my,
             w_m = xres(wc) * mx, h_m = yres(wc) * my, class = d$class, center_class = at)
}))
write.csv(pix, file.path(here, "data", "schematic_pixels.csv"), row.names = FALSE)
cat(sprintf("Done in %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
