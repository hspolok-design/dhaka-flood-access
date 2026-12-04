# Data licenses

The MIT License in `LICENSE` covers the code in `scripts/` and `figure_code/` only.
The data files carry the terms of the sources they were derived from.

| Files | Derived from | License |
|---|---|---|
| `outputs/figure_data/roads.gpkg`, `waterways.gpkg`, `hospitals.gpkg`; `data/raw/hospitals_reviewed.csv`; `data/supplementary/Supplementary_Data_S1*.csv`, `S8a*.csv`, `S8b*.csv` | OpenStreetMap contributors; HOT Export Tool | Open Database License (ODbL) 1.0. Attribution: © OpenStreetMap contributors. Derived databases must be shared under ODbL. |
| `outputs/figure_data/city.gpkg`, `study_area.gpkg`, `bangladesh.gpkg` | OCHA Common Operational Dataset, Administrative Boundaries, Bangladesh (COD-AB, Version 03), via HDX | CC BY-IGO 3.0 |
| `outputs/figure_data/hex_results.gpkg` (population field) and population figures in `outputs/tables/` | WorldPop (release R2025A) | CC BY 4.0 |
| `outputs/figure_data/rwi_tiles.gpkg`; `outputs/tables/08_*.csv` and `08r_*.csv` (RWI fields) | Meta Relative Wealth Index, via HDX | CC BY-NC 4.0 (non-commercial use only) |
| Flood scenario S1 fields (`S1` in `roads.gpkg`, S1 results in `outputs/tables/`) | Copernicus Sentinel-1 data, processed in Google Earth Engine | Free and open. Attribution: contains modified Copernicus Sentinel data (2025). |
| Flood scenario S2 fields | FABDEM v1-2 (University of Bristol) | CC BY-NC-SA 4.0. Raw FABDEM tiles are not redistributed here. |
| `data/raw/hotspots.csv`; `data/supplementary/Supplementary_Data_S2*.csv` | Locations named in news reports, geocoded by the author | CC BY 4.0. The source articles are cited by URL and are not redistributed. |
| `data/raw/s1_scene_lists/*.csv`; `outputs/tables/*` (all other fields); `outputs/figures/*` | Produced by the author | CC BY 4.0, subject to the source terms above where a file includes those fields |

Users who combine files are responsible for meeting the most restrictive applicable term.
