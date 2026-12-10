# Item 13: positional error. Every point, record or random, takes the share of tree-cover pixels (WorldCover class
# 10) among the pixels whose centre lies within r metres of the point, r = 10, 20, 30; pixels without data (class 0)
# are left out, water counts as not tree. Metres to degrees with KX and KY; pixel rows and columns as in
# worldcover() of ../tess_front.R. At this latitude a pixel is about 6.1 m (east-west) by 9.2 m (north-south).
# r = 0 is the pixel under the point and must reproduce the report.
local({                                       # work from this folder
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "common.R"))) setwd(dirname(normalizePath(f)))
})
source("common.R")
source(file.path(CODE_DIR, "paths.R"))
source(file.path(CODE_DIR, "tess_front.R"))
points <- report_points()
tiles <- sort(Sys.glob(file.path(WORLDCOVER_DIR, "ESA_WorldCover_10m_2021_v200_*_Map.tif")))
stopifnot(length(tiles) == 5)
mosaic <- terra::vrt(tiles)
origin <- t(sapply(tiles, function(f) { r <- terra::rast(f); c(lat0 = terra::ymax(r), lon0 = terra::xmin(r)) }))
key_of <- function(lon, lat) paste(floor(lat / 3) * 3 + 3, floor(lon / 3) * 3)
k <- match(key_of(points$lon, points$lat), paste(round(origin[, "lat0"]), round(origin[, "lon0"])))
stopifnot(!anyNA(k))
lon0 <- origin[k, "lon0"]; lat0 <- origin[k, "lat0"]
col <- trunc((points$lon - lon0) / WC_PX)
row <- trunc((lat0 - points$lat) / WC_PX)
off <- expand.grid(dc = -7:7, dr = -6:6)                       # covers 30 m: 7 x 6.1 m and 6 x 9.2 m beyond the pixel
n <- nrow(points)
pi_ <- rep(seq_len(n), each = nrow(off))
c_lon <- lon0[pi_] + (col[pi_] + rep(off$dc, n) + 0.5) * WC_PX  # pixel centres
c_lat <- lat0[pi_] - (row[pi_] + rep(off$dr, n) + 0.5) * WC_PX
dist2 <- ((c_lon - points$lon[pi_]) * KX)^2 + ((c_lat - points$lat[pi_]) * KY)^2   # km^2
cls <- terra::extract(mosaic, cbind(c_lon, c_lat))[[1]]
cls[is.na(cls)] <- 0
own <- rep(off$dc == 0 & off$dr == 0, n)
stopifnot(all(as.integer(cls[own] == 10) == points$on_tree))   # r = 0 reproduces the stored pixel values
cat(sprintf("pixel size: %.1f m east-west, %.1f m north-south\n", KX * WC_PX * 1000, KY * WC_PX * 1000))
res <- run_test(points, "13: pixel under the point (report)")
for (r_m in c(10, 20, 30)) {
  inside <- dist2 <= (r_m / 1000)^2
  tree <- tapply(cls == 10 & inside, pi_, sum)
  valid <- tapply(cls > 0 & inside, pi_, sum)
  stopifnot(all(valid > 0))
  cat(sprintf("r = %d m: %.1f pixels with data on average (min %d, max %d)\n", r_m, mean(valid), min(valid), max(valid)))
  p <- points
  p$tree <- as.vector(tree / valid)
  res <- rbind(res, run_test(p, sprintf("13: tree share within %d m", r_m)))
}
write.csv(res, file.path(RESULTS, "r13_positional_error.csv"), row.names = FALSE)
show(res)
