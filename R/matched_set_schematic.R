# How one matched set is built and scored: a real record of the official sample and its five random points
#
#   1  a 30 km circle around the record
#   2  random land points in the circle that match the record: in the record's week, inside the narrow band whose
#      distance to the front is within 2 km of the record's distance d; the first five are kept. The panel
#      draws d (record to the nearest point of the front line) and the band's 4 km width along the same line
#   3  every point takes the value of the 10 m WorldCover pixel under it: tree cover = 1, anything else = 0
#
# Reads data/matched_sets.csv, data/artillery_records.csv, data/schematic_example.csv (eligible area and front line,
# from code/build_sample.R), data/schematic_landcover.tif and data/schematic_pixels.csv (from R/prepare_landcover.R). Writes results/fig_matched_set.png.
# Run from the materials folder or R/:  Rscript R/matched_set_schematic.R

suppressPackageStartupMessages({
  library(ggplot2)
  library(terra)
  library(grid)
})
here <- if (file.exists("data/matched_sets.csv")) "." else ".."
EXAMPLE_POINT <- 16784                         # archive point of the example record (as in code/sample_lib.R)
info <- read.csv(file.path(here, "data", "artillery_records.csv"))
info <- info[info$archive_point == EXAMPLE_POINT, ]
sets <- read.csv(file.path(here, "data", "matched_sets.csv"))
ex <- sets[sets$set == info$record_id, ]
geo <- read.csv(file.path(here, "data", "schematic_example.csv"))
lc <- rast(file.path(here, "data", "schematic_landcover.tif"))
pix <- read.csv(file.path(here, "data", "schematic_pixels.csv"))
stopifnot(nrow(ex) == 6, ex$role[1] == "record", nrow(info) == 1)

# Local frame in km around the record, the same frame the 30 km circle was drawn in
kx <- ex$x_km[1] / ex$lon[1]
ky <- ex$y_km[1] / ex$lat[1]
km <- function(lon, lat) data.frame(X = (lon - ex$lon[1]) * kx, Y = (lat - ex$lat[1]) * ky)
pts <- cbind(km(ex$lon, ex$lat), ex[c("role", "on_tree")])
pts$label <- c("Record", paste("Random", 1:5))
circle <- data.frame(X = 30 * cos(seq(0, 2 * pi, length.out = 241)), Y = 30 * sin(seq(0, 2 * pi, length.out = 241)))
zone <- cbind(km(geo$lon, geo$lat), geo["part"])[geo$kind == "zone", ]
front <- cbind(km(geo$lon, geo$lat), geo["part"])[geo$kind == "front", ]

# Land cover, coarsened for display: tree-cover share in bins, water on top
cells <- as.data.frame(lc, xy = TRUE, na.rm = FALSE)
cells <- cbind(km(cells$x, cells$y), cells[c("tree", "water")])
cells <- cells[abs(cells$X) <= 33 & abs(cells$Y) <= 33 & !is.na(cells$tree), ]
cover <- c("Under 10%" = "#f4efdf", "10–25%" = "#d6e6c3", "25–50%" = "#a9cf9a", "50% or more" = "#5f9f6c",
           "Water" = "#a9cde3")
cells$cover <- cut(cells$tree, c(-1, 10, 25, 50, 101), labels = names(cover)[1:4], right = FALSE)
cells$cover <- factor(ifelse(cells$water >= 50, "Water", as.character(cells$cover)), levels = names(cover))

ink <- "#191919"; ink2 <- "#666666"
rec_col <- "#257de0"; rand_col <- "#f47230"   # the same two colours as fig_tree_share.png
base_map <- function(title, faded = FALSE) {
  ggplot() +
    geom_raster(data = cells, aes(X, Y, fill = cover), alpha = if (faded) .55 else 1) +
    scale_fill_manual(values = cover, drop = FALSE, name = "Tree cover in each ~100 m cell\n(coarsened, display only)") +
    geom_path(data = circle, aes(X, Y), colour = ink, linewidth = .6) +
    annotate("segment", x = -31, xend = -21, y = -31.5, yend = -31.5, colour = ink, linewidth = .8) +
    annotate("text", x = -26, y = -30, label = "10 km", size = 3, colour = ink, vjust = 0) +
    coord_equal(xlim = c(-33, 33), ylim = c(-33, 33), expand = FALSE) +
    labs(title = title) +
    theme_void(base_size = 10) +
    theme(plot.title = element_text(face = "bold", colour = ink, margin = margin(b = 4)),
          legend.title = element_text(colour = ink2, size = 8), legend.text = element_text(colour = ink2, size = 8),
          plot.margin = margin(4, 6, 4, 6))
}
record_mark <- function(p) {
  p + geom_point(data = pts[1, ], aes(X, Y), shape = 21, size = 4.2, fill = rec_col, colour = "white", stroke = 1.2)
}

d <- as.Date(info$date)                                       # English date whatever the system locale
day_label <- paste(as.integer(format(d, "%d")), month.name[as.integer(format(d, "%m"))], format(d, "%Y"))
p1 <- record_mark(base_map("1  Draw a 30 km circle around the record")) +
  annotate("text", x = pts$X[1] + 1.8, y = pts$Y[1] + 1.8, hjust = 0, vjust = 0, size = 3, colour = ink, lineheight = .9,
           label = sprintf("Record: %s artillery\n%s", info$side, day_label)) +
  annotate("segment", x = 0, xend = 30 * cos(3 * pi / 4), y = 0, yend = 30 * sin(3 * pi / 4), colour = ink,
           linewidth = .4) +
  annotate("text", x = -9.4, y = 11.9, label = "30 km", size = 3, colour = ink, angle = -45) +
  theme(legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 1, title.position = "left"))
# One shared legend under both maps, so the two maps get the same size
grobs <- ggplotGrob(p1)$grobs
legend_cover <- grobs[[grep("guide-box", sapply(grobs, function(g) g$name))[1]]]
p1 <- p1 + theme(legend.position = "none")

d_rec <- info$km_behind_own_line
band <- sprintf("Blue: narrow band,\nd = %.1f ± 2 km\n(%.1f–%.1f km behind\nthe %s line)", d_rec, d_rec - 2,
                d_rec + 2, info$side)

# d of the record: the shortest line from the record to the front line of its week. Along that line the distance to the
# front grows one for one, so the band's edges (d - 2 and d + 2) sit on the same line.
seg <- do.call(rbind, lapply(split(front, front$part), function(s)
  data.frame(x1 = s$X[-nrow(s)], y1 = s$Y[-nrow(s)], x2 = s$X[-1], y2 = s$Y[-1])))
nearest <- function(px, py) {
  dx <- seg$x2 - seg$x1; dy <- seg$y2 - seg$y1
  t <- pmin(1, pmax(0, ((px - seg$x1) * dx + (py - seg$y1) * dy) / (dx^2 + dy^2)))
  qx <- seg$x1 + t * dx; qy <- seg$y1 + t * dy
  dd <- sqrt((px - qx)^2 + (py - qy)^2); i <- which.min(dd)
  c(d = dd[i], x = qx[i], y = qy[i])
}
q <- nearest(0, 0)
stopifnot(abs(q[["d"]] - d_rec) < .05)                         # the same d as in the data
u <- -q[c("x", "y")] / q[["d"]]                                  # unit vector, front line -> record
v <- c(-u[2], u[1])                                              # perpendicular to it
along <- function(t, off = 0) unname(q[c("x", "y")] + t * u + off * v)
edge_d <- sapply(c(d_rec - 2, d_rec + 2), function(t) nearest(along(t)[1], along(t)[2])[["d"]])
stopifnot(all(abs(edge_d - c(d_rec - 2, d_rec + 2)) < .05))
up <- if (v[2] > 0) 1 else -1                                    # d label above the line, band label below
d_from <- along(0); d_to <- along(d_rec - 1.1)
b_off <- -1.5 * up
b_from <- along(d_rec - 2, b_off); b_to <- along(d_rec + 2, b_off)
b_lab <- along(d_rec, b_off - 1.7 * up)
d_lab <- along((d_rec - 1.1) / 2, 1.2 * up)                     # "d" above the middle of the arrow
tick <- function(t) {
  a <- along(t, b_off - .6); b <- along(t, b_off + .6)
  data.frame(x = a[1], y = a[2], xend = b[1], yend = b[2])
}
ticks <- rbind(tick(d_rec - 2), tick(d_rec + 2))
band_col <- "#1f5fae"
num <- pts[-1, ]
num$n <- 1:5
num$right <- num$n %in% c(3, 4, 5)                             # points 1 and 2 are labelled on the left
p2 <- base_map("2  Keep random points in a narrow band", faded = TRUE) +
  geom_tile(data = zone, aes(X, Y), width = .25, height = .25, fill = rec_col, alpha = .28) +
  geom_path(data = front, aes(X, Y, group = part), colour = ink, linewidth = .7, linetype = "22") +
  geom_point(data = pts[-1, ], aes(X, Y), shape = 21, size = 3.4, fill = rand_col, colour = "white", stroke = 1) +
  geom_text(data = num, aes(X + ifelse(right, 1.5, -1.5), Y + .6, label = n, hjust = ifelse(right, 0, 1)),
            size = 3, colour = ink) +
  theme(legend.position = "none")
p2 <- p2 +
  annotate("segment", x = d_from[1], y = d_from[2], xend = d_to[1], yend = d_to[2], colour = ink, linewidth = .45,
           arrow = arrow(length = unit(4, "pt"), ends = "both", type = "closed")) +
  annotate("text", x = d_lab[1], y = d_lab[2], label = "d", size = 3.2,
           colour = ink) +
  annotate("segment", x = b_from[1], y = b_from[2], xend = b_to[1], yend = b_to[2], colour = band_col, linewidth = 1) +
  geom_segment(data = ticks, aes(x, y, xend = xend, yend = yend), colour = band_col, linewidth = 1) +
  annotate("text", x = b_lab[1], y = b_lab[2], label = "±2 km", size = 2.7, colour = band_col)
p2 <- record_mark(p2)
# Labels in the corners, outside the circle
p2 <- p2 +
  annotate("text", x = -32.3, y = 32.3, hjust = 0, vjust = 1, size = 2.9, colour = ink, lineheight = .9,
           label = "Dashed: front line\nin the week of\nthe record\nd: distance to it") +
  annotate("text", x = 32.3, y = 32.3, hjust = 1, vjust = 1, size = 2.9, colour = ink, lineheight = .9, label = band)

# ---- 3. The 10 m pixel under each point --------------------------------------------------------------------------
wc_name <- c(`10` = "tree cover", `20` = "shrubland", `30` = "grassland", `40` = "cropland", `50` = "built-up",
             `60` = "bare ground", `80` = "water", `90` = "wetland")
pix$kind <- factor(ifelse(pix$class == 10, "Tree cover", ifelse(pix$class == 80, "Water", "Any other class")),
                   levels = c("Tree cover", "Any other class", "Water"))
centre <- unique(pix[c("point", "role", "center_class")])
centre$value <- as.integer(centre$center_class == 10)
centre$title <- sprintf("%s\n%s = %d", c("Record", paste("Random", 1:5))[centre$point + 1],
                        wc_name[as.character(centre$center_class)], centre$value)
pix$title <- factor(centre$title[match(pix$point, centre$point)], levels = centre$title)
centre$title <- factor(centre$title, levels = centre$title)
stopifnot(all(centre$value == ex$on_tree))
p3 <- ggplot(pix[abs(pix$dx_m) <= 100 & abs(pix$dy_m) <= 100, ]) +
  geom_tile(aes(dx_m, dy_m, fill = kind, width = w_m, height = h_m), colour = "white", linewidth = .08) +
  scale_fill_manual(values = c("Tree cover" = "#5f9f6c", "Any other class" = "#f4efdf", "Water" = "#a9cde3"),
                    name = "Original 10 m pixels", drop = FALSE) +
  geom_point(data = centre, aes(0, 0, colour = role), shape = 21, size = 3, stroke = 1, fill = "white") +
  scale_colour_manual(values = c(record = rec_col, random = rand_col), guide = "none") +
  facet_wrap(~title, nrow = 1) +
  coord_equal(xlim = c(-100, 100), ylim = c(-100, 100), expand = FALSE) +
  labs(title = "3  Give every point the value of the 10 m pixel under it: tree cover = 1, anything else = 0",
       subtitle = "Each square shows 200 m x 200 m around one point") +
  theme_void(base_size = 10) +
  theme(plot.title = element_text(face = "bold", colour = ink, margin = margin(b = 2)),
        plot.subtitle = element_text(colour = ink2, size = 8.5, margin = margin(b = 4)),
        strip.text = element_text(colour = ink, size = 8.5, lineheight = .95, margin = margin(b = 3)),
        panel.border = element_rect(fill = NA, colour = "#c2c2c2", linewidth = .4),
        legend.position = "bottom", legend.title = element_text(colour = ink2, size = 8),
        legend.text = element_text(colour = ink2, size = 8), panel.spacing = unit(6, "pt"),
        plot.margin = margin(4, 6, 4, 6))

gap <- ex$on_tree[1] - mean(ex$on_tree[-1])
note <- sprintf(paste0("This set: record %d, random points %s (average %.1f), so the gap is %+.1f. ",
                       "The test averages this gap over all %s sets of each side."),
                ex$on_tree[1], paste(ex$on_tree[-1], collapse = ", "), mean(ex$on_tree[-1]), gap, "matched")

# Page of 8.4 x 7.9 inches: two maps, their shared legend, the six pixel squares, one line of text
draw_matched_set <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(4, 2, heights = unit(c(4.35, .45, 2.7, .4), "in"))))
  print(p1, vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p2, vp = viewport(layout.pos.row = 1, layout.pos.col = 2))
  pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1:2))
  grid.draw(legend_cover)
  popViewport()
  print(p3, vp = viewport(layout.pos.row = 3, layout.pos.col = 1:2))
  grid.text(note, x = unit(6, "pt"), hjust = 0, gp = gpar(fontsize = 9, col = ink),
            vp = viewport(layout.pos.row = 4, layout.pos.col = 1:2))
}
if (isTRUE(getOption("knitr.in.progress"))) {               # in the Quarto report: draw in the chunk (8.4 x 7.9 in)
  draw_matched_set()
} else {
  dev <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else png
  dev(file.path(here, "results", "fig_matched_set.png"), width = 8.4, height = 7.9, units = "in", res = 300)
  draw_matched_set()
  invisible(dev.off())
  cat("Wrote results/fig_matched_set.png\n")
}
