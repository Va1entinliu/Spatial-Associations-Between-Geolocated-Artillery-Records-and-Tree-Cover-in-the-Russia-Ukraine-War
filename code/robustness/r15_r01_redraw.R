# Items 15 and 1: draw the random points again with draw() of ../sample_lib.R and run the report's test.
#   Baseline: radius 30 km, band +-2 km, Thiessen front (must reproduce the report).
#   Item 15: radius 15 or 45 km (band +-2 km); band +-1 or +-3 km (radius 30 km).
#   Item 1a: no front condition: the first five land points in the 30 km disk.
# The records are the same candidate records throughout; a record without any random point is dropped.
# Every draw starts from seed 20261126. Takes about 8 minutes.
local({                                       # work from this folder
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "common.R"))) setwd(dirname(normalizePath(f)))
})
source("common.R")
source(file.path(CODE_DIR, "sample_lib.R"))
s <- build_records()
R <- s$R; pn <- s$pn; tf <- s$tf; wc <- s$wc; rec_cls <- s$rec_cls; ids <- s$ids

as_points <- function(ctrl) {
  has <- which(tabulate(ctrl$owner, length(ids)) > 0)
  p <- rbind(data.frame(k = has, role = "record", tree = as.integer(rec_cls[has] == 10), x = R$x[has], y = R$y[has]),
             data.frame(k = ctrl$owner, role = "random", tree = as.integer(ctrl$cls == 10), x = ctrl$x, y = ctrl$y))
  data.frame(set = ids[p$k], side = SIDE[R$side[p$k] + 1], role = p$role, tree = p$tree, x_km = p$x, y_km = p$y,
             month = R$month[p$k])
}
res <- NULL
run_draw <- function(version, front = tf, rec_d = pn$d, radius = 30, band = 2) {
  t0 <- Sys.time()
  set.seed(SEED)
  ctrl <- draw(front, wc, R, rec_d, radius = radius, band = band)
  out <- run_test(as_points(ctrl), version)
  cat(sprintf("%-45s %4.0f s\n", version, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  res <<- rbind(res, out)
}
run_draw("Report: radius 30 km, band +-2 km")
run_draw("15: radius 15 km", radius = 15)
run_draw("15: radius 45 km", radius = 45)
run_draw("15: band +-1 km", band = 1)
run_draw("15: band +-3 km", band = 3)
run_draw("1a: no front condition", front = NULL, rec_d = NULL)

write.csv(res, file.path(RESULTS, "r15_r01_redraw.csv"), row.names = FALSE)
show(res)
