# Step 3: weekly control of every place. Week w (0-103) runs Monday to Sunday, days 7w + 1 to 7w + 7 (2023-01-02 to
# 2024-12-29); column 1 is the baseline, day 0 (2023-01-01), and column w + 2 is week w. A place takes the status it
# had on most days of the week (1 Ukraine, 2 Russia, 3 contested); a tie, including a week without any status, takes
# the status of the week's last day. Computed for both VIINA's status and DeepState's.
# Reads INTERMEDIATE_DIR/control.rds; writes INTERMEDIATE_DIR/weekly_control.rds: geonameid, x and y of each place
# (km, the projection in paths.R), mode and mode_dsm (place x 105). tess_front.R builds the weekly front line from it.
# Run from code/:  Rscript 03_weekly_control.R      A few seconds.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "paths.R"))) setwd(dirname(normalizePath(f)))
})
source("paths.R")
NW <- 104

weekly_mode <- function(st) {
  out <- matrix(0L, nrow(st), NW + 1)
  out[, 1] <- st[, 1]
  for (w in seq_len(NW) - 1) {
    blk <- st[, 7 * w + 2:8, drop = FALSE]                # days 7w + 1 .. 7w + 7 (column = day + 1)
    cnt <- sapply(1:3, function(v) rowSums(blk == v))
    mx <- apply(cnt, 1, max)
    tie <- rowSums(cnt == mx) > 1
    mode <- max.col(cnt, ties.method = "first")
    out[, w + 2] <- ifelse(tie, blk[, 7], mode)
  }
  out
}

ctl <- readRDS(need(intermediate("control.rds"), "control.rds (run 02_viina_control.R first)"))
p <- ctl$places
saveRDS(list(geonameid = p$geonameid, x = p$lon * KX, y = p$lat * KY,
             mode = weekly_mode(ctl$status), mode_dsm = weekly_mode(ctl$status_dsm)),
        intermediate("weekly_control.rds"))
cat("weekly control written for", format(nrow(p), big.mark = ","), "places\n")
