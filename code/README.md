# Building the sample from the raw data

These R scripts rebuild the sample and the matched random points from the raw data: the Ukraine Control Map archive, VIINA territorial control and the ESA WorldCover tiles. The raw data (about 2 GB) are not in the repository. `paths.R` sets where the scripts look for them: an environment variable for each source, otherwise the author's folder layout two levels above `gis-project/`.

| Variable | Contents | Source |
|---|---|---|
| `OWL_ARCHIVE_DIR` | daily KMZ snapshots of the Ukraine Control Map, named `YYMMDD_HHMM.kmz` (any subfolders) | folders `2022/`–`2024/` of the public daily backups, github.com/owlmaps/UAControlMapBackups (756 files, 8 Dec 2022 to 31 Dec 2024) |
| `VIINA_DIR` | `control_latest_2023.zip`, `control_latest_2024.zip`, `gn_UA_tess.geojson` | VIINA 2.0, github.com/zhukovyuri/VIINA |
| `WORLDCOVER_DIR` | the five tiles `ESA_WorldCover_10m_2021_v200_*_Map.tif` | `download_worldcover.R` |
| `INTERMEDIATE_DIR` | intermediate files written by steps 1–3 (default `../intermediate/`, not in the repository) | — |

Run from this folder, in order:

```
Rscript 01_extract_kmz.R      # archive points, descriptions and rule-based category      (~6 min, 8 workers)
Rscript 02_viina_control.R    # daily control of every VIINA place                        (~5 min)
Rscript 03_weekly_control.R   # weekly control of every place                             (~20 s)
Rscript build_sample.R        # study area, keyword screen, identification, random points (~2 min)
```

`build_sample.R` writes to `output/` (or a folder given as argument), never to `../data/`, and compares its four files with those in `../data/`; all four are identical byte for byte.

| File | What it does |
|---|---|
| `paths.R` | Locations of the raw data, the intermediate files and the reading results; the projection (km) and day 0. |
| `01_extract_kmz.R` | Reads the KMZ snapshots, de-duplicates the geolocated points across snapshots, dates them, sets their side and classifies the object at the point by rules. |
| `02_viina_control.R` | VIINA's daily status (and DeepState's) of every place, 2023–2024. |
| `03_weekly_control.R` | Each place's status in each week: the status on most days, a tie going to the week's last day. |
| `tess_front.R` | The weekly front line: polygon edges between a Russian-held and a Ukrainian-held place, and the state border next to Ukrainian-held places in Kharkiv and Sumy oblasts. Signed distance of a point to the line; the WorldCover pixel under a point. |
| `judgments.R` | Joins the reading results in `../data-raw/judgments/` to the screened points: one table with the reading of each description and the reading after the side-code re-reading. |
| `sample_lib.R` | The keyword screen, `draw()` (the random points) and `build_records()` (steps 1–3 of the sample). |
| `build_sample.R` | Builds the sample, draws the random points (seed 20261126) and writes `matched_sets.csv`, `artillery_records.csv`, `sample_flow.csv` and `schematic_example.csv`. |
| `download_worldcover.R` | Downloads the five WorldCover tiles from ESA's public bucket. |
| `robustness/` | The four robustness checks of the report (below). |

Packages: `xml2`, `jsonlite`, `data.table`, `sf`, `terra` (and `parallel`, part of R).

## Reading results (`../data-raw/judgments/`)

Whether the object at a screened point is artillery was decided by reading its description (Claude Opus 5.5); shelling and cannot-tell descriptions were re-read together with the archive's side code; the author checked 50 descriptions by hand. These readings cannot be recomputed, so they are stored as inputs, with only the columns the code reads. `judgments.R` lists the files. Every screened point must find its description there, otherwise `build_sample.R` stops.

## Robustness checks (`robustness/`)

Each script runs the report's test as in `../index.qmd` (same functions, seed 20261126, same order of random numbers) and writes one CSV to `robustness/results/`; the first row of each reproduces the report's test.

| Script | What changes |
|---|---|
| `r13_positional_error.R` | Each point takes the tree-cover share within 10, 20 or 30 m instead of the pixel under it |
| `r15_r01_redraw.R` | Random points redrawn: radius 15 or 45 km; band ±1 or ±3 km; no front condition |
| `r07_block_size.R` | Bootstrap blocks of 50 km × calendar quarter and of 100 km × the whole period |

`common.R` holds the test functions, copied verbatim from the report.

