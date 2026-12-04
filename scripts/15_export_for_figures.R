# =====================================================================
# 15_export_for_figures.R  —  publication figure-এর জন্য GIS file export
# ---------------------------------------------------------------------
# 01-14 চালানো থাকলে এটা চালান। একটা folder বানায়:
#   outputs/figure_data/
# পুরো folder-টা zip করে পাঠান। কোনো হিসাব বদলায় না, শুধু export করে।
# =====================================================================
source("scripts/00_config.R")
OUT <- "outputs/figure_data"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
w <- function(x, f) { st_write(x, file.path(OUT, f), delete_dsn = TRUE, quiet = TRUE); message("Written: ", f) }

# ---- boundary, buffer, hospitals ------------------------------------
w(st_read(p_proc("city.gpkg"), quiet = TRUE), "city.gpkg")
w(st_read(p_proc("study_area.gpkg"), quiet = TRUE), "study_area.gpkg")
w(st_read(p_proc("hospitals.gpkg"), quiet = TRUE), "hospitals.gpkg")

# ---- hexagons with all results ---------------------------------------
w(st_read(p_proc("hex_results.gpkg"), quiet = TRUE), "hex_results.gpkg")

# ---- roads: one line per undirected segment, with flood flags and ranks --
net <- readRDS(p_proc("network.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
e <- net$edges
keep <- !duplicated(e$seg_id)
seg <- e[keep, c("seg_id", "way_id", "name", "highway", "len_m", "x1", "y1", "x2", "y2")]
for (s in intersect(c("S1", "S2", "S3"), names(fe))) seg[[s]] <- fe[[s]][keep] %in% TRUE
for (s in c("S2", "S3")) {
  f <- p_tab(paste0("09_critical_links_", s, ".csv"))
  if (!file.exists(f)) next
  cl <- read_csv(f, show_col_types = FALSE, col_types = cols(way_id = "c"))
  top_ph <- cl$way_id[cl$rank_ph <= 10]; top_rc <- cl$way_id[cl$rank_reconnect <= 10]
  seg[[paste0("rank_ph_", s)]] <- ifelse(seg$way_id %in% top_ph & seg[[s]], cl$rank_ph[match(seg$way_id, cl$way_id)], NA)
  seg[[paste0("rank_rc_", s)]] <- ifelse(seg$way_id %in% top_rc & seg[[s]], cl$rank_reconnect[match(seg$way_id, cl$way_id)], NA)
}
w(edges_to_sf(seg)[, setdiff(names(seg), c("x1", "y1", "x2", "y2"))], "roads.gpkg")

# ---- rivers and canals ------------------------------------------------
if (file.exists(p_proc("waterways.gpkg"))) w(st_read(p_proc("waterways.gpkg"), quiet = TRUE), "waterways.gpkg")

# ---- RWI tiles with tile-level results --------------------------------
tiles <- st_read(p_raw("wards.gpkg"), quiet = TRUE)
tiles$ward_id <- as.character(tiles$ward_id)
wt <- read_csv(p_tab("08_ward_table.csv"), show_col_types = FALSE, col_types = cols(ward_id = "c"))
tiles <- merge(tiles[, "ward_id"], wt, by = "ward_id", all.x = TRUE)
w(tiles, "rwi_tiles.gpkg")

# ---- hotspots ----------------------------------------------------------
if (file.exists(HOTSPOT_FILE)) file.copy(HOTSPOT_FILE, file.path(OUT, "hotspots.csv"), overwrite = TRUE)

# ---- country outline for the location inset ----------------------------
adm <- p_raw("hdx_admin/bgd_admin3.shp")
if (file.exists(adm)) {
  bgd <- st_read(adm, quiet = TRUE) |> st_make_valid() |> st_union() |> st_transform(CRS_M) |> st_simplify(dTolerance = 500)
  w(st_sf(name = "Bangladesh", geometry = bgd), "bangladesh.gpkg")
}

# ---- tables used by the charts ------------------------------------------
for (f in c("09_critical_links_S2.csv", "09_critical_links_S3.csv", "09_top10_joint_S2.csv", "09_top10_joint_S3.csv",
            "08_gini.csv", "13J_loss_concentration.csv", "07_scenario_summary.csv"))
  if (file.exists(p_tab(f))) file.copy(p_tab(f), file.path(OUT, f), overwrite = TRUE)

message("\nশেষ। ", OUT, " folder-টা zip করে পাঠান।")
