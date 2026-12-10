# Build the sample and draw the matched random points. Writes the four data files the report reads:
#   matched_sets.csv, artillery_records.csv, sample_flow.csv, schematic_example.csv
# and compares them with the ones in ../data/.
#
# Run from this folder:  Rscript build_sample.R [output folder]     (default: output/; ../data/ is never overwritten)
# Packages: sf, terra. About 45 seconds.
#
# Inputs (locations in paths.R):
#   INTERMEDIATE_DIR/archive_points.rds     archive points and their descriptions (01_extract_kmz.R)
#   INTERMEDIATE_DIR/weekly_control.rds     weekly control of each VIINA place (02_viina_control.R, 03_weekly_control.R)
#   VIINA_DIR/gn_UA_tess.geojson            Thiessen polygons of the places
#   WORLDCOVER_DIR                          the five ESA WorldCover 2021 tiles
#   data-raw/judgments/                     reading results of the screened descriptions (judgments.R)

local({                                       # work from this script's folder (Rscript or source())
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (length(f) && file.exists(file.path(dirname(f), "sample_lib.R"))) setwd(dirname(normalizePath(f)))
})
source("sample_lib.R")

args <- commandArgs(trailingOnly = TRUE)
OUT <- if (length(args)) args[1] else "output"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
t_start <- Sys.time()
s <- build_records()
invisible(list2env(as.list(s), environment()))
set.seed(SEED)
ctrl <- draw(tf, wc, R, pn$d)
n_ctrl <- tabulate(ctrl$owner, length(ids))
has <- which(n_ctrl > 0)

# ------------------------------------------------------------------ 4. matched_sets.csv
rec_rows <- data.frame(k = has, seq = 0L, x = R$x[has], y = R$y[has], cls = rec_cls[has], role = "record")
rnd_rows <- data.frame(k = ctrl$owner, seq = seq_len(nrow(ctrl)), x = ctrl$x, y = ctrl$y, cls = ctrl$cls, role = "random")
ms <- rbind(rec_rows, rnd_rows)
ms <- ms[order(ms$k, ms$seq), ]
ll <- unproject(ms$x, ms$y)
write_csv(data.frame(set = int_str(ids[ms$k]), side = SIDE[R$side[ms$k] + 1], role = ms$role,
                        lon = sprintf("%.9f", ll$lon), lat = sprintf("%.9f", ll$lat),
                        x_km = sprintf("%.6f", ms$x), y_km = sprintf("%.6f", ms$y), month = int_str(R$month[ms$k]),
                        on_tree = int_str(ms$cls == 10)),
             file.path(OUT, "matched_sets.csv"))

# ------------------------------------------------------------------ 5. artillery_records.csv
k <- has
i0 <- gis[k] - 1L
tree_k <- tabulate(ctrl$owner[ctrl$cls == 10], length(ids))[k]
wc_name <- ifelse(as.character(rec_cls[k]) %in% names(WC_NAMES), WC_NAMES[as.character(rec_cls[k])], as.character(rec_cls[k]))
records <- data.frame(
  record_id = int_str(ids[k]),
  archive_point = int_str(i0),
  side = SIDE[R$side[k] + 1],
  date = format(dates[k], "%Y-%m-%d"),
  date_precision = c("day", "month", "archive snapshot")[g$prec[gis[k]] + 1],
  lon = sprintf("%.6f", R$lon[k]), lat = sprintf("%.6f", R$lat[k]),
  km_behind_own_line = fmt_num(pn$d[k], 2),
  worldcover_class = unname(wc_name),
  on_tree = int_str(rec_cls[k] == 10),
  random_points = int_str(n_ctrl[k]),
  random_on_tree_share = fmt_num(tree_k / n_ctrl[k], 4),
  point_decided_by = ifelse(J(i0)$C == ART, "description", "description and archive side code"),
  description = text_of(i0),
  source_url = sub("<br>.*", "", url_of(i0)),
  check.names = FALSE)
write_csv(records, file.path(OUT, "artillery_records.csv"))

# ------------------------------------------------------------------ 6. sample_flow.csv
first <- table(factor(ifelse(side_all[hit[jt$C == ART]] == 0, "RU", "UA"), c("RU", "UA")))
to_art <- sum(jt$C != ART & jt$C_code == ART)
ct_to_not <- sum(jt$C == CANT_TELL & jt$C_code == NOT_ART)
sc <- spot_check()
side_n <- table(factor(records$side, SIDE))
rand_side <- table(factor(SIDE[R$side[ctrl$owner] + 1], SIDE))
flow <- data.frame(
  step = c("Geolocated points in the Ukraine Control Map archive, 2023-2024",
           "Within 60 km of the weekly front line, on WorldCover land",
           "In a mapped object category",
           "Description matches the broad artillery keyword screen",
           "Identified as artillery by Claude Opus 5.5 from the description (first pass)",
           "Re-read with the archive's side code: shelling records and cannot-tell records",
           "Spot check by hand: screened descriptions, stratified by the identification result",
           "Final sample: artillery records with at least one matched random point",
           "Matched random points"),
  count = int_str(c(sum(in_window), length(gi), length(case), length(hit), sum(first), sum(jt$reread), sc$n,
                    nrow(records), nrow(ctrl))),
  note = c("", "", "",
           sprintf("%s distinct descriptions", comma(n_hit_text)),
           sprintf("%s Russian, %s Ukrainian", comma(first[["RU"]]), comma(first[["UA"]])),
           sprintf("%d changed to artillery, %d from cannot-tell to not artillery", to_art, ct_to_not),
           sprintf("read and classified by the author; %.0f%% agreement with Claude", 100 * sc$agree / sc$n),
           paste0(sprintf("%s Russian, %s Ukrainian", comma(side_n[["Russian"]]), comma(side_n[["Ukrainian"]])),
                  if (length(ids) > nrow(records)) sprintf("; %d record without a random point dropped",
                                                           length(ids) - nrow(records)) else ""),
           sprintf("%s Russian, %s Ukrainian", comma(rand_side[["Russian"]]), comma(rand_side[["Ukrainian"]]))))
write_csv(flow, file.path(OUT, "sample_flow.csv"))

# ------------------------------------------------------------------ 7. schematic_example.csv
ke <- which(gis - 1L == EXAMPLE_POINT)
d_rec <- pn$d[ke]
cs <- ctrl[ctrl$owner == ke, ]
stopifnot(length(ke) == 1, nrow(cs) == 5, all(abs(cs$d - d_rec) <= 2))
grid <- seq(-30, 30, by = 0.25)
gxy <- expand.grid(x = grid, y = grid)
gxy <- gxy[gxy$x^2 + gxy$y^2 <= 30^2, ]
cell <- cbind(gxy$x + R$x[ke], gxy$y + R$y[ke])
pc <- tf$project(cell, R$day[ke], R$side[ke])
okc <- abs(pc$d - d_rec) <= 2
zl <- unproject(cell[okc, 1], cell[okc, 2])
sch <- data.frame(kind = "zone", part = "0", lon = sprintf("%.6f", zl$lon), lat = sprintf("%.6f", zl$lat))
seg <- tf$week_segments(week(R$day[ke]))
p <- seg$a; q <- seg$a + seg$v
dist_end <- pmin(Mod(complex(real = p[, 1] - R$x[ke], imaginary = p[, 2] - R$y[ke])),
                 Mod(complex(real = q[, 1] - R$x[ke], imaginary = q[, 2] - R$y[ke])))
js <- which(dist_end <= 45)
ends <- rbind(data.frame(j = js, e = 1, x = p[js, 1], y = p[js, 2]), data.frame(j = js, e = 2, x = q[js, 1], y = q[js, 2]))
ends <- ends[order(ends$j, ends$e), ]
fl <- unproject(ends$x, ends$y)
sch <- rbind(sch, data.frame(kind = "front", part = int_str(ends$j), lon = sprintf("%.6f", fl$lon), lat = sprintf("%.6f", fl$lat)))
write_csv(sch, file.path(OUT, "schematic_example.csv"))

cat(sprintf("records %s (%s Russian, %s Ukrainian); random points %s; sets with 5 random points %s\n",
            comma(nrow(records)), comma(side_n[["Russian"]]), comma(side_n[["Ukrainian"]]), comma(nrow(ctrl)),
            comma(sum(n_ctrl == 5))))
cat(sprintf("example record %d (archive point %d): d = %.2f km, random points on tree cover %d of 5
", ids[ke],
            EXAMPLE_POINT, d_rec, sum(cs$cls == 10)))

# ------------------------------------------------------------------ check against the files the report reads
data_dir <- file.path("..", "data")
for (f in c("matched_sets.csv", "artillery_records.csv", "sample_flow.csv", "schematic_example.csv")) {
  ref <- file.path(data_dir, f)
  if (!file.exists(ref)) next
  same <- identical(readBin(file.path(OUT, f), "raw", file.size(file.path(OUT, f))), readBin(ref, "raw", file.size(ref)))
  same_content <- same || identical(read_csv_chr(file.path(OUT, f)), read_csv_chr(ref))
  cat(sprintf("%-24s %s\n", f, if (same) "identical to ../data, byte for byte" else if (same_content)
    "same content as ../data (the hand-edited file quotes a cell that needs no quotes)" else "DIFFERS from ../data"))
}
cat(sprintf("done in %.0f s\n", as.numeric(difftime(Sys.time(), t_start, units = "secs"))))
