# Forest pixels and archived artillery records: interactive map in R (the sample's artillery records)
#
# Follows the Week 13 advice to move from mapview to leaflet:
#   1. read the artillery records of the sample (data/artillery_records.csv)
#   2. look up the ESA WorldCover pixel under every record with terra (checks the stored result; skipped without rasters)
#   3. take a quick look with mapview (interactive sessions only)
#   4. build the final map with leaflet: oblast boundaries, a coarsened tree-cover layer and the record dots (works offline)
#
# The tree-cover layer (data/tree_cover_display.tif, from R/prepare_landcover.R) is for display only: the original 10 m
# pixels are too large to draw, so each 0.005 degree cell (about 0.5 km) shows the share of its 10 m pixels that are tree
# cover. The dots and the test use the 10 m pixel under each point.
#
# Run from the materials folder or from R/:  Rscript R/forest_pixel_map.R
# In a Quarto report, source this file in a chunk and print `forest_map`.
# Packages: leaflet, htmlwidgets, htmltools, sf, terra; mapview is optional.

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(leaflet)
  library(htmltools)
})

here <- if (file.exists("data/artillery_records.csv")) "." else ".."
tiles <- Sys.glob(file.path(Sys.getenv("WORLDCOVER_DIR", file.path(here, "..", "..", "ESA_WorldCover_2021")),
                           "*_Map.tif"))   # raw data, about 270 MB, optional

# ---- 1. Records -------------------------------------------------------------------------------
records <- read.csv(file.path(here, "data", "artillery_records.csv"))
stopifnot(nrow(records) > 0, all(records$side %in% c("Russian", "Ukrainian")))
records$group <- paste(records$side, "sample")
records$ontree <- records$on_tree == 1
records$pixel <- factor(ifelse(records$ontree, "On a tree-cover pixel", "Any other class"),
                        levels = c("On a tree-cover pixel", "Any other class"))
records$firing <- records$point_decided_by == "description and archive side code"   # point is the firing position
pts <- st_as_sf(records, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

# ---- 2. Point-in-pixel lookup -----------------------------------------------------------------
if (length(tiles) == 5) {
  class_at <- extract(vrt(tiles), vect(pts), ID = FALSE)[[1]]
  agree <- (class_at == 10) == records$ontree
  if (!isTRUE(getOption("knitr.in.progress")))                 # the report shows only the map; the check still runs
    cat(sprintf("Pixel lookup in R agrees with the stored result for %d of %d records\n", sum(agree), nrow(records)))
  stopifnot(all(agree))
} else {
  message("Raw WorldCover tiles not found: using the stored pixel result.")
}
share <- aggregate(ontree ~ side, records, function(x) c(n = length(x), on_tree = sum(x), percent = round(100 * mean(x), 1)))
if (!isTRUE(getOption("knitr.in.progress"))) print(share)

# Oblast boundaries: Natural Earth 10m admin-1 (public domain), cropped to the region. Regions are assigned to countries
# by ISO 3166-2 code, so Crimea (UA-43) and Sevastopol (UA-40) are drawn within Ukraine's internationally recognised border.
oblasts <- st_read(file.path(here, "data", "oblasts.geojson"), quiet = TRUE)

# ---- 3. Quick look with mapview ---------------------------------------------------------------
if (interactive() && requireNamespace("mapview", quietly = TRUE)) {
  print(mapview::mapview(pts, zcol = "pixel", cex = 3))
}

# ---- 4. Final map with leaflet ----------------------------------------------------------------
dot <- c("On a tree-cover pixel" = "#0e4526", "Any other class" = "#d18a2b")
is_url <- grepl("^https?://", records$source_url, ignore.case = TRUE)
popups <- paste0(                                              # archive text is escaped, never used as HTML
  "<strong>", htmlEscape(records$description), "</strong><br>", records$date, " &middot; ", records$group,
  "<br><b style='color:", dot[as.character(records$pixel)], "'>On a tree-cover pixel: ", ifelse(records$ontree, "yes", "no"), "</b>",
  ifelse(records$firing, "<br>Point is the firing position (from the archive's side code)", ""),
  ifelse(is_url, paste0("<br><a href='", htmlEscape(records$source_url, attribute = TRUE),
                        "' target='_blank' rel='noopener noreferrer'>Source post</a>"), "")
)
group_of <- sprintf("%s (%s)", records$group, format(as.vector(table(records$group)[records$group]), big.mark = ",", trim = TRUE))

suppressMessages(sf_use_s2(FALSE))
ua <- oblasts[oblasts$ukraine, ]
border <- st_cast(st_boundary(suppressMessages(suppressWarnings(st_union(st_buffer(ua, 1e-4))))), "MULTILINESTRING")   # tiny buffer closes slivers
# Name the oblasts that hold records, plus the neighbours named on the presentation map.
with_records <- ua$iso[lengths(suppressMessages(st_intersects(ua, pts))) > 0]
named <- ua[ua$iso %in% union(with_records, c("UA-63", "UA-09", "UA-14", "UA-23", "UA-65", "UA-12", "UA-53", "UA-59",
                                              "UA-48", "UA-35", "UA-43")), ]
named$name[named$iso == "UA-43"] <- "Crimea"
# Put each name in the most open spot of its oblast: far from the dots and from the boundary.
open_spot <- function(poly) {
  grid <- st_make_grid(poly, n = 40, what = "centers")
  grid <- grid[lengths(st_intersects(grid, poly)) > 0]
  xy <- st_coordinates(grid)
  k <- cos(mean(xy[, 2]) * pi / 180)
  to_dots <- apply(xy, 1, function(q) min(sqrt(((records$lon - q[1]) * k)^2 + (records$lat - q[2])^2)))
  to_edge <- as.numeric(st_distance(st_set_crs(grid, NA), st_set_crs(st_boundary(poly), NA)))
  xy[which.max(pmin(to_dots, to_edge)), ]
}
at <- suppressMessages(t(sapply(seq_len(nrow(named)), function(i) open_spot(st_geometry(named)[i]))))

# Tree cover, coarsened for display: share of 10 m tree-cover pixels in each cell, within 30 km of a record
tree_layer <- rast(file.path(here, "data", "tree_cover_display.tif"))
tree_bins <- c(0, 5, 25, 50, 75, 101)
tree_cols <- c("#ebe6d3", "#cfe2bf", "#a3cc93", "#6fae76", "#3f8a55")
tree_labels <- c("Under 5%", "5-25%", "25-50%", "50-75%", "75-100%")
tree_pal <- colorBin(tree_cols, domain = c(0, 100), bins = tree_bins, right = FALSE, na.color = "transparent")
tree_group <- "Tree cover (display only)"
map_caption <- paste(
  "Background: ESA WorldCover 2021 tree cover within 30 km of a record. The original 10 m pixels are too large to",
  "display, so each cell of about 0.5 km shows the share of its 10 m pixels that are tree cover; this layer is for",
  "display only. Dot colours and the test use the 10 m pixel under each point.")

forest_map <- leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 5, maxZoom = 14)) |>
  addMapPane("regions", zIndex = 300) |>
  addMapPane("landcover", zIndex = 320) |>
  addMapPane("lines", zIndex = 340) |>
  addMapPane("names", zIndex = 450) |>
  addPolygons(data = oblasts[!oblasts$ukraine, ], stroke = FALSE, fillColor = "#eceee8", fillOpacity = 1,
              options = pathOptions(pane = "regions", interactive = FALSE)) |>
  addPolygons(data = ua, stroke = FALSE, fillColor = "#faf5e4", fillOpacity = 1,
              options = c(pathOptions(pane = "regions", interactive = FALSE), list(attribution = "Natural Earth"))) |>
  addRasterImage(tree_layer, colors = tree_pal, opacity = .9, method = "ngb", group = tree_group,
                 attribution = "ESA WorldCover 2021", options = gridOptions(pane = "landcover")) |>
  addPolygons(data = oblasts[!oblasts$ukraine, ], weight = .8, color = "#b7bdb5", fill = FALSE,
              options = pathOptions(pane = "lines", interactive = FALSE)) |>
  addPolygons(data = ua, weight = 1.2, color = "#8d9a8f", fill = FALSE,
              options = pathOptions(pane = "lines", interactive = FALSE)) |>
  addPolylines(data = border, weight = 2.4, color = "#4c5f53", opacity = 1,
               options = pathOptions(pane = "lines", interactive = FALSE)) |>
  addLabelOnlyMarkers(lng = at[, 1], lat = at[, 2], label = named$name, options = markerOptions(pane = "names"),
                      labelOptions = labelOptions(permanent = TRUE, direction = "center", textOnly = TRUE, pane = "names",
                        style = list("color" = "#33473b", "font-size" = "13px", "font-weight" = "600",
                                     "text-shadow" = "0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff")))
overlays <- unique(group_of[order(records$side)])
for (g in overlays) {
  i <- which(group_of == g)
  forest_map <- forest_map |>
    addCircleMarkers(lng = records$lon[i], lat = records$lat[i], radius = 4.5, weight = 1.5, color = "#ffffff", opacity = 1,
                     fillColor = unname(dot[as.character(records$pixel[i])]), fillOpacity = .92,
                     popup = popups[i], label = records$description[i], group = g)
}
counts <- table(records$pixel)
# In the Quarto report the figure caption carries map_caption and the map is narrower, so the caption box is left out
# and the legends go to the empty top-left corner. The standalone page keeps the caption box and bottom-right legends.
knitting <- isTRUE(getOption("knitr.in.progress"))
legend_at <- if (knitting) "topleft" else "bottomright"
forest_map <- forest_map |>
  addLegend(legend_at, colors = unname(dot), opacity = 1,
            title = sprintf("%s artillery records", format(nrow(records), big.mark = ",")),
            labels = sprintf("%s (%s)", names(dot), format(as.vector(counts[names(dot)]), big.mark = ",", trim = TRUE))) |>
  addLegend(legend_at, colors = tree_cols, labels = tree_labels, opacity = .9, group = tree_group,
            title = "Tree cover in ~0.5 km cells<br><span style='font-weight:normal'>coarsened from 10 m pixels,<br>for display only</span>") |>
  addLayersControl(overlayGroups = c(overlays, tree_group),
                   options = layersControlOptions(collapsed = FALSE)) |>
  addScaleBar("bottomleft", options = scaleBarOptions(imperial = FALSE))
if (!knitting) forest_map <- addControl(forest_map, tags$div(class = "map-caption", map_caption), position = "topleft")
forest_map <- forest_map |>
  htmlwidgets::prependContent(tags$style(paste(
    ".leaflet-container{background:#dce9ee}",
    ".map-caption{max-width:330px;background:rgba(255,255,255,.88);padding:6px 8px;font:11px/1.35 sans-serif;color:#333;",
    "border-radius:4px;box-shadow:0 1px 3px rgba(0,0,0,.25)}"))) |>
  fitBounds(min(records$lon), min(records$lat), max(records$lon), max(records$lat))

if (!isTRUE(getOption("knitr.in.progress"))) {
  out <- file.path(normalizePath(here), "map")
  dir.create(out, showWarnings = FALSE)
  self <- nzchar(Sys.which("pandoc"))                          # one file if pandoc is installed, else page + library folder
  htmlwidgets::saveWidget(forest_map, file.path(out, "forest_pixel_map.html"), selfcontained = self,
                          title = "Forest pixels and archived artillery records")
}
forest_map
