# Download the five ESA WorldCover 2021 v200 tiles (3 x 3 degrees, 10 m) that cover the study area into WORLDCOVER_DIR
# (paths.R). About 270 MB in all. Source: ESA's public bucket (WorldCover 2021 v200, CC BY 4.0).
# Run from code/:  Rscript download_worldcover.R      Tiles already present are skipped.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "paths.R"))) setwd(dirname(normalizePath(f)))
})
source("paths.R")
TILES <- c("N45E030", "N45E033", "N45E036", "N48E033", "N48E036")
BASE <- "https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map"
dir.create(WORLDCOVER_DIR, showWarnings = FALSE, recursive = TRUE)
options(timeout = max(3600, getOption("timeout")))
for (t in TILES) {
  f <- sprintf("ESA_WorldCover_10m_2021_v200_%s_Map.tif", t)
  dest <- file.path(WORLDCOVER_DIR, f)
  if (file.exists(dest) && file.size(dest) > 0) { cat(f, "present\n"); next }
  cat("downloading", f, "\n")
  utils::download.file(file.path(BASE, f), dest, mode = "wb", quiet = TRUE)
}
