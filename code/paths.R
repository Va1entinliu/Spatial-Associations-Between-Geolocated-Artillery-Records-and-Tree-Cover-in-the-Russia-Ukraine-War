# Where the raw data, the intermediate files and the reading results are. Each raw-data location is read from an
# environment variable and otherwise falls back to the author's layout, in which the raw data sit two levels above
# gis-project/. To run the code elsewhere, set the variables, e.g. in R:
#   Sys.setenv(OWL_ARCHIVE_DIR = "D:/owl", VIINA_DIR = "D:/viina", WORLDCOVER_DIR = "D:/worldcover")
# Set CODE_DIR (the folder of this file) before sourcing when the working folder is not code/.
if (!exists("CODE_DIR")) CODE_DIR <- "."
PROJECT_DIR <- normalizePath(file.path(CODE_DIR, ".."), winslash = "/")            # gis-project/
RAW_ROOT <- normalizePath(file.path(PROJECT_DIR, "..", ".."), winslash = "/", mustWork = FALSE)
from_env <- function(var, default) { v <- Sys.getenv(var); if (nzchar(v)) v else default }

# Ukraine Control Map archive: folders of daily KMZ snapshots named YYMMDD_HHMM.kmz (Project Owl); the folders
# 2022/-2024/ of the public daily backups, github.com/owlmaps/UAControlMapBackups
OWL_ARCHIVE_DIR <- from_env("OWL_ARCHIVE_DIR", file.path(RAW_ROOT, "Project Owl 历史地图归档"))
# VIINA 2.0: control_latest_2023.zip, control_latest_2024.zip, gn_UA_tess.geojson (github.com/zhukovyuri/VIINA)
VIINA_DIR <- from_env("VIINA_DIR", file.path(RAW_ROOT, "VIINA"))
# ESA WorldCover 2021 v200: the five 3 x 3 degree tiles ESA_WorldCover_10m_2021_v200_*_Map.tif (download_worldcover.R)
WORLDCOVER_DIR <- from_env("WORLDCOVER_DIR", file.path(RAW_ROOT, "ESA_WorldCover_2021"))
# Intermediate files written by 01-03 and read by build_sample.R (not part of the repository)
INTERMEDIATE_DIR <- from_env("INTERMEDIATE_DIR", file.path(PROJECT_DIR, "intermediate"))
# Reading results of the screened descriptions (part of the repository; see judgments.R)
JUDGMENTS_DIR <- file.path(PROJECT_DIR, "data-raw", "judgments")

need <- function(path, what) {
  if (!all(file.exists(path))) stop(what, " not found: ", paste(path[!file.exists(path)], collapse = ", "),
                                    "\nSee code/README.md for where to get it, or set the path in code/paths.R.",
                                    call. = FALSE)
  invisible(path)
}
intermediate <- function(name) {
  dir.create(INTERMEDIATE_DIR, showWarnings = FALSE, recursive = TRUE)
  file.path(INTERMEDIATE_DIR, name)
}

# Projection used throughout: x = lon * KX, y = lat * KY, in km
LAT0 <- 48.5
KX <- 111.32 * cos(LAT0 * (pi / 180))
KY <- 110.57
DAY0 <- as.Date("2023-01-01")                  # day 0; the study period is days 0-730 (2023-01-01 to 2024-12-31)
NDAYS <- 731
