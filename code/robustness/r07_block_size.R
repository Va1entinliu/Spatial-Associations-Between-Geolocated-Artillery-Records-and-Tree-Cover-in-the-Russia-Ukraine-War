# Item 7: larger blocks in the block bootstrap. Only the block labels change; the gap, the reshuffles and the
# p-value are those of the report. The first row is the report's own test and must equal Table 2.
local({                                       # work from this folder
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "common.R"))) setwd(dirname(normalizePath(f)))
})
source("common.R")
points <- report_points()
quarter <- function(month) (month - 1) %/% 3                   # month = year * 12 + calendar month
res <- rbind(
  run_test(points, "Report: 10 km x month blocks"),
  run_test(points, "7: 50 km x calendar quarter blocks",
           function(r) paste(floor(r$x_km / 50), floor(r$y_km / 50), quarter(r$month))),
  run_test(points, "7: 100 km x whole period blocks",
           function(r) paste(floor(r$x_km / 100), floor(r$y_km / 100))))
write.csv(res, file.path(RESULTS, "r07_block_size.csv"), row.names = FALSE)
show(res)
