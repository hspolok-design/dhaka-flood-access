# Input data

All paths are relative to the repository root. The R scripts read raw inputs from
`data/raw/` and write intermediate files to `data/processed/` (created on first run).

## Included in this repository

| File | Content |
|---|---|
| `data/raw/hospitals_reviewed.csv` | Facility list after manual review (716 records, 584 kept; `keep` = yes or no). Read by `03_hospitals.R`; with this file present the HOT export below is not needed. Same content as Supplementary Data S1. |
| `data/raw/hotspots.csv` | 59 waterlogging locations named in news reports for the S3 events, geocoded manually from Google Maps (`name`, `lon`, `lat`, `date` as dd-mm-yy, `source` URL). |
| `data/raw/s1_scene_lists/` | Sentinel-1 scenes in each GEE window, exported with `gee_s1_scene_list.js`. `used_in_reference` marks the scenes that enter the median: for the 2025 dry reference, only relative orbit 114 (ascending), the orbit of the 3 October 2025 event image. The 2020 check was run before this rule and uses all listed scenes. |
| `data/raw/s1_flood_mask.tif`, `s1_flood_mask_lenient.tif`, `s1_flood_mask_strict.tif` | Sentinel-1 flood masks for S1 (main, lenient and strict thresholds), exported from `gee_sentinel1_flood.js`. |

## To download

| Save as | Source | Notes |
|---|---|---|
| `data/raw/worldpop.tif` | WorldPop, Bangladesh constrained population count, 2026, 100 m, release R2025A: https://data.worldpop.org/GIS/Population/Global_2015_2030/R2025A/2026/BGD/v1/100m/constrained/ | Rename the downloaded GeoTIFF. |
| `data/raw/hdx_admin/bgd_admin3.shp` (with .dbf, .shx, .prj) | OCHA, Bangladesh subnational administrative boundaries (COD-AB, Version 03): https://data.humdata.org/dataset/cod-ab-bgd | Level 3 shapefile. `01_study_area.R` selects the thanas of DNCC and DSCC. |
| `data/raw/bangladesh-latest.osm.pbf` | Geofabrik, Bangladesh extract: https://download.geofabrik.de/asia/bangladesh.html | Used by `02_roads.R` and section A of `16_revision2.R`. Without it, both scripts query the Overpass API. A newer extract gives a slightly different network; the network used in the article is archived as `outputs/figure_data/roads.gpkg`. |
| `data/raw/fabdem/*.tif` | FABDEM v1-2 (Hawker et al., 2022), University of Bristol data repository | Tile N23E090. Used for scenario S2. Not redistributed (CC BY-NC-SA 4.0). |
| `data/raw/rwi_bangladesh.csv` | Data for Good at Meta, Relative Wealth Index, Bangladesh, via HDX: https://data.humdata.org/ (search "Relative Wealth Index") | `prepare_wards.R` builds `data/raw/wards.gpkg` and `data/raw/ward_attributes.csv` (the 73 analysis tiles) from this file. |
| `data/raw/gee_road_flood_depth.csv` | Output of `scripts/gee_flood_depth_check.js` (2020 check) | Optional. Needed only for `11b_flood_depth_check.R`. |
| `data/raw/hotosm/` | HOT Export Tool, Bangladesh Health Facilities (OpenStreetMap Export), via HDX | Optional. Needed only to rebuild the facility list from scratch (`03b_review_helper.R`). |
