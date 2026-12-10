# Oblast boundaries for the map: Natural Earth 10 m admin-1 (public domain), from the rnaturalearthhires package.
# Regions are assigned to countries by ISO 3166-2 code, so Crimea (UA-43) and Sevastopol (UA-40) are drawn within
# Ukraine's internationally recognised border. Writes data/oblasts.geojson (coordinates to 4 decimals).
# Run from the project folder or R/:  Rscript R/prepare_oblasts.R      Packages: sf, rnaturalearthhires.
suppressPackageStartupMessages(library(sf))
here <- if (file.exists("data/matched_sets.csv")) "." else ".."
out <- file.path(here, "data", "oblasts.geojson")
suppressMessages(sf_use_s2(FALSE))
a <- st_as_sf(rnaturalearthhires::states10)
a <- a[!is.na(a$iso_3166_2) & grepl("^(UA|RU|BY|MD|RO)", a$iso_3166_2), ]
a <- st_make_valid(st_sf(name = a$name_en, iso = a$iso_3166_2, ukraine = grepl("^UA", a$iso_3166_2),
                         geometry = st_geometry(a)))
a <- suppressMessages(suppressWarnings(st_crop(a, st_bbox(c(xmin = 21, ymin = 43.5, xmax = 45, ymax = 54), crs = 4326))))
a <- a[grepl("POLYGON", st_geometry_type(a)), ]
tmp <- file.path(tempfile(), "oblasts.geojson")       # the file name becomes the layer name
dir.create(dirname(tmp))
st_write(a, tmp, quiet = TRUE, layer_options = "COORDINATE_PRECISION=4")
if (file.exists(out) && identical(unname(tools::md5sum(tmp)), unname(tools::md5sum(out)))) {
  cat("data/oblasts.geojson unchanged\n")
} else {
  file.copy(tmp, out, overwrite = TRUE)
  cat("data/oblasts.geojson written:", nrow(a), "regions\n")
}
