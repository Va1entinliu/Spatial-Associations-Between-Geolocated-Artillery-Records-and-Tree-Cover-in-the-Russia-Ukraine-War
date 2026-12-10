# Step 2: daily territorial control of every VIINA place, 2023-2024.
# Reads VIINA_DIR/gn_UA_tess.geojson (one Thiessen polygon per populated place) and control_latest_2023.zip,
# control_latest_2024.zip (one row per place and day). Writes INTERMEDIATE_DIR/control.rds: the places in the order of
# the polygon file (geonameid, lon, lat, adm1) and two place x day matrices, status (VIINA's consolidated status) and
# status_dsm (DeepState), coded 0 missing, 1 Ukraine, 2 Russia, 3 contested; day 0 = 2023-01-01.
# Run from code/:  Rscript 02_viina_control.R      Packages: jsonlite, data.table. About 2 minutes.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "paths.R"))) setwd(dirname(normalizePath(f)))
})
source("paths.R")
CODE <- c(UA = 1L, RU = 2L, CONTESTED = 3L)

tess <- need(file.path(VIINA_DIR, "gn_UA_tess.geojson"), "VIINA Thiessen polygons")
props <- jsonlite::fromJSON(tess, simplifyVector = TRUE)$features$properties
places <- data.frame(geonameid = as.integer(props$geonameid), lon = as.numeric(props$longitude),
                     lat = as.numeric(props$latitude), adm1 = ifelse(is.na(props$ADM1_NAME), "", props$ADM1_NAME))
stopifnot(!anyDuplicated(places$geonameid))
status <- matrix(0L, nrow(places), NDAYS)
status_dsm <- matrix(0L, nrow(places), NDAYS)
for (y in 2023:2024) {
  zip <- need(file.path(VIINA_DIR, sprintf("control_latest_%d.zip", y)), "VIINA control file")
  tmp <- tempfile()
  csv <- utils::unzip(zip, exdir = tmp)
  stopifnot(length(csv) == 1)
  d <- data.table::fread(csv[1], select = c("geonameid", "date", "status", "status_dsm"),
                         colClasses = list(character = c("date", "status", "status_dsm"), numeric = "geonameid"))
  unlink(tmp, recursive = TRUE)
  p <- match(as.integer(trunc(d$geonameid)), places$geonameid)
  day <- as.integer(as.Date(d$date, "%Y%m%d") - DAY0)
  cat(sprintf("%d: %s rows, %s for places outside the polygon file\n", y, format(nrow(d), big.mark = ","),
              format(sum(is.na(p)), big.mark = ",")))
  ok <- !is.na(p)
  stopifnot(!anyNA(day[ok]), all(day[ok] >= 0 & day[ok] < NDAYS))
  code <- function(s) { v <- CODE[s]; v[is.na(v)] <- 0L; unname(v) }
  status[cbind(p[ok], day[ok] + 1L)] <- code(d$status[ok])          # a repeated place-day keeps its last row
  status_dsm[cbind(p[ok], day[ok] + 1L)] <- code(d$status_dsm[ok])
  rm(d); gc(verbose = FALSE)
}
saveRDS(list(places = places, status = status, status_dsm = status_dsm), intermediate("control.rds"))
cat(sprintf("places %s; share of place-days with a status %.4f\n", format(nrow(places), big.mark = ","),
            mean(status > 0)))
