# Spatial Associations Between Geolocated Artillery Records and Tree Cover in the Russia–Ukraine War, 2023–2024

PPOL 6805 / DSAN 6750 final project: a Quarto manuscript. The article is `index.qmd`; the rendered page is in `docs/`.

Rendered report: <https://va1entinliu.github.io/Spatial-Associations-Between-Geolocated-Artillery-Records-and-Tree-Cover-in-the-Russia-Ukraine-War/>

## Contents

| Path | What it is |
|---|---|
| `index.qmd` | The manuscript: text, figures and R code |
| `index.html` | Sends visitors of the site root to the rendered report in `docs/` |
| `data/matched_sets.csv` | Input of the test: 1,381 artillery records and their 6,901 matched random points, with the land-cover value of each point |
| `data/artillery_records.csv` | The 1,381 artillery records, one row each |
| `data/sample_flow.csv` | Sample size at each step from the Ukraine Control Map archive to the final sample |
| `data/oblasts.geojson` | Oblast boundaries (Natural Earth 10m admin-1, cropped) |
| `data/tree_cover_display.tif` | Tree cover coarsened to about 0.5 km for the map background (display only) |
| `data/schematic_*` | Inputs of the matched-set figure |
| `R/forest_pixel_map.R` | Interactive map (leaflet), sourced by `index.qmd` |
| `R/matched_set_schematic.R` | Matched-set figure, sourced by `index.qmd` |
| `R/prepare_landcover.R` | Makes `data/tree_cover_display.tif` and `data/schematic_landcover.tif` / `schematic_pixels.csv` from the WorldCover tiles (display only) |
| `R/prepare_oblasts.R` | Makes `data/oblasts.geojson` from Natural Earth (`rnaturalearthhires`) |
| `code/` | R scripts that rebuild the sample in `data/` from the raw data, from the KMZ archive onwards; see `code/README.md` |
| `data-raw/judgments/` | The reading results (artillery or not) of the screened descriptions, an input of `code/` |
| `code/robustness/` | The four robustness checks; their results (`results/*.csv`) are read by Table 3 of the manuscript |
| `Акация-М.html` | A browser game, a by-product of the project and not part of the report (see below) |

The raw data (Ukraine Control Map archive, ESA WorldCover 2021 tiles, VIINA settlement control and tessellation) are not included; `code/paths.R` sets where the code looks for them. The archive snapshots are the files in the folders `2022/`, `2023/` and `2024/` of the map's public daily backups, https://github.com/owlmaps/UAControlMapBackups.

The descriptions and source links in `data/artillery_records.csv` and the descriptions in `data-raw/judgments/` are copied from Project Owl's Ukraine Control Map. Project Owl publishes no licence for the map's content; the text remains theirs and is included only so that the readings can be joined to the archive points and checked. See `code/README.md` and the Reproducibility section of the manuscript.

## Render

```
quarto render
```

Render the whole project (`quarto render index.qmd` puts the notebook preview in `docs/docs/`). R packages: knitr, rmarkdown, ggplot2, sf, terra, leaflet, htmltools, htmlwidgets. The project uses `freeze: auto`: code re-runs when `index.qmd` changes; after changing only `R/` or `data/`, delete `_freeze/` first. Commit `_freeze/` and `docs/` after rendering.

## By-product: `Акация-М.html`

A browser game made alongside the project: the player commands a sector of the southern front in 2023, questions staff officers and issues orders. It is one self-contained file; open it in a browser, or online at <https://va1entinliu.github.io/Spatial-Associations-Between-Geolocated-Artillery-Records-and-Tree-Cover-in-the-Russia-Ukraine-War/Акация-М.html>.

The statistical patterns its staff officer cites, such as unit build-ups preceding attacks, come from earlier exploratory analyses of the same archive. They did not pass the methodological review and are not findings of this project. The game is not part of the report.
