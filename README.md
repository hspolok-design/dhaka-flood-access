# Flood scenarios and modeled road access to hospitals in Dhaka

Code and data for the article:

> Polok, M. H. S. & Islam, M. R. (2026). *Flood scenarios and modeled road access to hospitals in Dhaka: Critical roads and area-level wealth gradients*. Manuscript under review.

Archived version (all versions): https://doi.org/10.5281/zenodo.24839370

## Overview

The study models road travel time from 250 m population hexagons to the nearest hospital in Dhaka North and Dhaka South City Corporations (DNCC and DSCC) for a dry baseline (S0) and three flood scenarios:

- **S1**: Sentinel-1 detection of the 3 October 2025 event (Google Earth Engine).
- **S2**: terrain-based scenario from FABDEM low-lying areas and depressions.
- **S3**: waterlogging hotspots named in news reports for six events.

Each scenario has a slow variant (reduced speed on flooded roads) and a closure variant (flooded roads removed). The analysis ranks flooded roads by population-hours recovered and by residents reconnected when each road is kept dry, and relates access loss to the Meta Relative Wealth Index (RWI) across 73 analysis tiles with spatial lag models.

## Repository structure

```
dhaka-flood-hospital-access/
├── README.md                 this file
├── LICENSE                   MIT (code)
├── DATA_LICENSE.md           terms for each data file
├── CITATION.cff              citation metadata
├── .zenodo.json              metadata for the Zenodo archive
├── dhaka-flood-hospital-access.Rproj
├── scripts/                  R pipeline (00 to 16) and GEE scripts (.js)
├── figure_code/              Python scripts for Figures 1 to 9, A1, A2 and S1
├── data/
│   ├── DOWNLOAD.md           sources of inputs that are not included
│   ├── raw/                  included inputs (facility list, hotspots, S1 masks, scene lists)
│   └── supplementary/        Supplementary Data files S1, S1b, S2, S2b, S8a, S8b
├── outputs/
│   ├── tables/               all CSV outputs of the R pipeline and R session information
│   ├── figure_data/          layers and tables read by the figure scripts
│   └── figures/              figures as PDF and PNG
└── docs/
    └── table_to_script.md    source file and script for each table and figure
```

## Requirements

**R 4.5.2** with sf 1.1-2, terra 1.9-50, exactextractr 0.10.1, igraph 2.3.4, dplyr 1.2.1, tidyr 1.3.2, readr 2.1.6, ggplot2 4.0.1, spdep 1.4-2 and spatialreg 1.4-3; osmextract or osmdata for the road download. `scripts/00_config.R` installs missing packages. Full session details are in `outputs/tables/13_sessionInfo.txt` and `16_sessionInfo.txt`.

**Python 3** with numpy, pandas, geopandas, shapely, pyproj, matplotlib and matplotlib-scalebar (tested with matplotlib 3.11, geopandas 1.2, matplotlib-scalebar 0.9). Figures use Times New Roman if it is installed or placed in `figure_code/fonts/` (the font files are not redistributed).

**Google Earth Engine** account for the `.js` scripts.

## Run order

Set the working directory to the repository root (open the `.Rproj` file in RStudio).

1. Place the inputs listed in `data/DOWNLOAD.md` in `data/raw/`.
2. **Google Earth Engine** (Code Editor): run `scripts/gee_sentinel1_flood.js` to export the three S1 masks to `data/raw/` (already included). `gee_s1_scene_list.js` lists the scenes; `gee_flood_depth_check.js` produces the optional 2020 check.
3. **R**: `source("scripts/run_all.R")` runs, in order:
   `01_study_area`, `02_roads`, `03_hospitals`, `04_population_hex`, `05_dry_routing`, `06_flood_scenarios`, `07_flood_routing`, `prepare_wards`, `08_equity`, `09_critical_links`, `10_sensitivity`, `11b_flood_depth_check` (optional), `12_tpi_sensitivity`, `13_revision_analyses`, `16_revision2` and `15_export_for_figures`.
   Logs go to `outputs/logs/`. `09_critical_links.R` tests every flooded way and can take one to two hours.
4. **Figures**: from the repository root, run `python figure_code/fig_framework.py`, `fig1.py`, `fig2_4.py`, `fig5.py`, `fig6_8.py` and `figS3.py`. Output goes to `outputs/figures/` (PDF, 600 dpi TIFF and 300 dpi PNG).

Other scripts: `00_config.R` (paths and parameters) and `00_functions.R` (shared functions) are sourced by every step; `03b_review_helper.R` builds the facility review sheet from the HOT export; `11a_export_roads_for_gee.R` exports road points for the 2020 check; `14_publication_figures.R` draws earlier R versions of the maps; `check_files.R` and `view_maps.R` are interactive checks.

## Notes on reproducibility

- Routing uses OpenStreetMap data. A newer OSM extract will give a slightly different network; the network used in the article is in `outputs/figure_data/roads.gpkg` (with S1, S2 and S3 flags and the critical road ranks).
- Main parameters (speeds, buffers, thresholds, candidate rules) are set in `scripts/00_config.R`.
- Code comments are partly in Bengali; function names, variables and outputs are in English.
- `docs/table_to_script.md` lists the output file and script behind each table and figure in the article and supplement.

## License

Code: MIT (see `LICENSE`). Data: terms of each source, listed in `DATA_LICENSE.md` (OpenStreetMap-derived files are under ODbL 1.0; RWI-derived files are non-commercial).

## Citation

See `CITATION.cff`. Please cite both the article and the archived version of this repository.
