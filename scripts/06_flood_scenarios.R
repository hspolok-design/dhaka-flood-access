# =====================================================================
# 06_flood_scenarios.R  —  কোন রাস্তা S1 আর S2-তে ডুবে যায়
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে:
#   S1 (observed):
#     - gee_sentinel1_flood.js থেকে পাওয়া s1_flood_mask.tif
#       data/raw/-এ রাখুন।
#   S2 (severe, terrain-based):
#     1. FABDEM v1-2 নামান (University of Bristol data repository)।
#        ঢাকা পড়ে N23E090 tile-এ। Zip খুলে .tif ফাইল(গুলো)
#        data/raw/fabdem/ folder-এ রাখুন।
#     2. 00_config.R-এ S2_LOW_PERCENTILE (default 0.15 = সবচেয়ে নিচু
#        15% রাস্তা) আর S2_TPI_DEPTH_M ঠিক আছে কি না দেখুন।
#   তারপর script চালান, আর map দুটো দেখুন: S1 আর S2-তে কোন এলাকার
#   রাস্তা লাল হলো, সেটা সংবাদপত্রের জলাবদ্ধ এলাকার সাথে মেলে কি না।
#
# Output: data/processed/flood_edges.rds
# =====================================================================
source("scripts/00_config.R")

net <- readRDS(p_proc("network.rds"))
e <- net$edges
study_area <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)

# প্রতিটা রাস্তার অংশে (দুই দিক মিলিয়ে একটা segment) তিনটা বিন্দু:
# দুই মাথা আর মাঝখান
seg <- e[!duplicated(e$seg_id), c("seg_id", "x1", "y1", "x2", "y2", "mid_x", "mid_y")]
pts_xy <- rbind(
  data.frame(seg_id = seg$seg_id, x = seg$x1, y = seg$y1),
  data.frame(seg_id = seg$seg_id, x = seg$mid_x, y = seg$mid_y),
  data.frame(seg_id = seg$seg_id, x = seg$x2, y = seg$y2)
)
pts_v <- vect(pts_xy, geom = c("x", "y"), crs = paste0("EPSG:", CRS_M))

flood <- data.frame(seg_id = seg$seg_id)

# ---- S1: Sentinel-1 mask ------------------------------------------
if (file.exists(S1_MASK_FILE)) {
  m <- rast(S1_MASK_FILE)
  v <- terra::extract(m, project(pts_v, crs(m)), ID = FALSE)[, 1]
  v[is.na(v)] <- 0
  flood$S1 <- as.vector(tapply(v == 1, pts_xy$seg_id, any)[as.character(flood$seg_id)])
} else {
  warning("S1 mask পাওয়া যায়নি (", S1_MASK_FILE, ")। S1 বাদ দিয়ে চলছে।")
  flood$S1 <- NA
}

# ---- S2: FABDEM low-lying + depressions ---------------------------
dem_files <- list.files(p_raw("fabdem"), pattern = "\\.tif$", full.names = TRUE)
if (length(dem_files) > 0) {
  dem <- if (length(dem_files) == 1) rast(dem_files) else vrt(dem_files)
  dem <- crop(dem, ext(project(vect(study_area), crs(dem))) * 1.05)
  dem <- project(dem, paste0("EPSG:", CRS_M), res = 30, method = "bilinear")

  # TPI = নিজের উচ্চতা - আশেপাশের গড় উচ্চতা। ঋণাত্মক = গর্ত/নিচু জায়গা
  w <- 2 * floor(S2_TPI_WINDOW_M / 30 / 2) + 1
  tpi <- dem - focal(dem, w = matrix(1, w, w), fun = mean, na.rm = TRUE)

  mid <- vect(seg[, c("mid_x", "mid_y")], geom = c("mid_x", "mid_y"), crs = paste0("EPSG:", CRS_M))
  flood$elev <- terra::extract(dem, mid, ID = FALSE)[, 1]
  flood$tpi  <- terra::extract(tpi, mid, ID = FALSE)[, 1]

  # Threshold রাস্তার উচ্চতার distribution থেকে: "সবচেয়ে নিচু p% রাস্তা"
  # [সংশোধন, Nov 2026] tpi_m = NA দিলে TPI rule বাদ (শুধু উচ্চতা)
  s2_flag <- function(p, tpi_m = S2_TPI_DEPTH_M) {
    th <- quantile(flood$elev, p, na.rm = TRUE)
    low <- flood$elev <= th
    if (!is.na(tpi_m)) low <- low | flood$tpi <= -tpi_m
    low & !is.na(flood$elev)
  }
  flood$S2 <- s2_flag(S2_LOW_PERCENTILE)
  # Climate extension: আরও বেশি এলাকা ডোবে ধরে নিলে কী হয়
  for (p in c(0.10, 0.20, 0.25)) flood[[sprintf("S2_p%02d", round(100 * p))]] <- s2_flag(p)
  # [নতুন, Nov 2026] TPI threshold sensitivity (12_tpi_sensitivity.R ব্যবহার করে)
  # S2_tpi_none = TPI rule ছাড়া; S2_tpi050 = -0.5 m; S2_tpi150 = -1.5 m ইত্যাদি।
  # মূল S2 (-1.0 m) একই থাকে।
  for (t in S2_TPI_TEST_M) {
    col <- if (is.na(t)) "S2_tpi_none" else sprintf("S2_tpi%03d", round(100 * t))
    flood[[col]] <- s2_flag(S2_LOW_PERCENTILE, t)
  }
  message(sprintf("S2 elevation threshold (p = %.2f): %.2f m",
                  S2_LOW_PERCENTILE, quantile(flood$elev, S2_LOW_PERCENTILE, na.rm = TRUE)))
} else {
  warning("FABDEM পাওয়া যায়নি (data/raw/fabdem/)। S2 বাদ দিয়ে চলছে।")
  flood$S2 <- NA
}

# ---- S3: সংবাদে রিপোর্ট করা জলাবদ্ধতা (hotspot) ---------------------
# কেন্দ্রীয় শহরের জলাবদ্ধতা হয় ড্রেনেজের ক্ষমতা কম থাকায়, জমি নিচু হওয়ায়
# নয়। তাই S1 (satellite) বা S2 (উচ্চতা) এটা ধরে না। S3 সরাসরি রিপোর্ট
# করা জায়গা ব্যবহার করে: hotspot থেকে S3_RADIUS_M মিটারের মধ্যের রাস্তা ডোবা।
if (file.exists(HOTSPOT_FILE)) {
  hs <- read_csv(HOTSPOT_FILE, show_col_types = FALSE) |>
    st_as_sf(coords = c("lon", "lat"), crs = CRS_LL) |> st_transform(CRS_M)
  mids_all <- st_as_sf(seg[, c("mid_x", "mid_y")], coords = c("mid_x", "mid_y"), crs = CRS_M)
  for (r in S3_RADII_M) {
    col <- if (r == S3_RADIUS_M) "S3" else sprintf("S3_r%03d", r)
    flood[[col]] <- lengths(st_is_within_distance(mids_all, hs, dist = r)) > 0
  }
  message(sprintf("S3: %d hotspots, radius %d m", nrow(hs), S3_RADIUS_M))
} else {
  message("hotspots.csv নেই, S3 বাদ।")
}

# ---- Bridge আর culvert: ভুল করে "ডোবা" ধরা বাদ দেওয়া --------------
# DEM আর satellite সেতুর নিচের নদী-খালের পানি বা খাদ দেখে, সেতু বা
# culvert-এর ওপরের রাস্তা নয়। তাই এই জায়গাগুলো ভুলভাবে "ডোবা" আসে।
#   (ক) OSM-এ bridge tag থাকা রাস্তা
#   (খ) যেখানে রাস্তা কোনো নদী/খাল/drain পার হয়েছে, তার CROSSING_BUFFER_M
#       মিটারের মধ্যের রাস্তার অংশ (culvert আর সেতুর দুই পাশের ঢাল)
# এগুলো সব scenario (S1, S2, S2_p..) থেকে শুকনো ধরা হয়।
# [Revision, Nov 2026] exemption-এর আগের flag আর exemption-এর কারণ রাখা হয়
# (13_revision_analyses.R-এ km by reason আর structure-only/30 m পরীক্ষার জন্য)।
# নাম "raw_" দিয়ে শুরু, যাতে নিচের loop (^S[0-9]) এগুলো না বদলায়।
for (s in intersect(c("S2", "S3"), names(flood))) flood[[paste0("raw_", s)]] <- flood[[s]]
flood$fix_bridge <- FALSE; flood$fix_cross <- FALSE; flood$dist_cross_m <- Inf; flood$fix_manual <- FALSE
if (FIX_CROSSINGS) {
  segb <- e[!duplicated(e$seg_id), ]
  segb <- segb[match(flood$seg_id, segb$seg_id), ]
  is_bridge <- !is.na(segb$bridge) & !tolower(segb$bridge) %in% c("no", "")
  near_x <- rep(FALSE, nrow(segb))
  wfile <- p_proc("waterways.gpkg")
  if (file.exists(wfile)) {
    ww <- st_read(wfile, quiet = TRUE) |> st_transform(CRS_M)
    ww <- ww[ww$waterway %in% CROSSING_TYPES, ]
    roads_sf <- st_read(p_proc("roads.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
    message("Finding road-waterway crossings ...")
    xg <- st_intersection(st_geometry(roads_sf), st_geometry(ww))
    xg <- xg[st_geometry_type(xg) %in% c("POINT", "MULTIPOINT")]
    # [Revision v7.1] MULTIPOINT সরাসরি POINT-এ cast করলে শুধু প্রথম বিন্দু থাকে
    # (একই রাস্তা একই খাল দুবার পার হলে দ্বিতীয় crossing হারিয়ে যেত)। আগে
    # সবগুলোকে MULTIPOINT করে তারপর ভাঙা হয়, যাতে প্রতিটা crossing থাকে।
    xp <- if (length(xg)) st_cast(st_cast(st_sf(geometry = xg), "MULTIPOINT"), "POINT") else NULL
    if (!is.null(xp) && nrow(xp) > 0) {
      mids <- st_as_sf(segb[, c("mid_x", "mid_y")], coords = c("mid_x", "mid_y"), crs = CRS_M)
      near_x <- lengths(st_is_within_distance(mids, xp, dist = CROSSING_BUFFER_M)) > 0
      flood$dist_cross_m <- as.numeric(st_distance(mids, xp[st_nearest_feature(mids, xp), ], by_element = TRUE))
      message(sprintf("Road-waterway crossings found: %d", nrow(xp)))
    }
  } else {
    message("waterways.gpkg নেই (02_roads.R আবার চালান)। শুধু bridge tag ব্যবহার হচ্ছে।")
  }
  fix <- is_bridge | near_x
  flood$fix_bridge <- is_bridge; flood$fix_cross <- near_x
  fix_log <- data.frame(scenario = character(), segments_reset = integer(), km_reset = numeric())
  for (col in grep("^S[0-9]", names(flood), value = TRUE)) {
    if (all(is.na(flood[[col]]))) next
    hit <- flood[[col]] %in% TRUE & fix
    fix_log <- rbind(fix_log, data.frame(scenario = col, segments_reset = sum(hit),
                                         km_reset = round(sum(segb$len_m[hit]) / 1000, 2)))
    flood[[col]][hit] <- FALSE
  }
  message("Bridge/culvert-এর কারণে শুকনো ধরা হলো:")
  print(fix_log, row.names = FALSE)
  write_csv(fix_log, p_tab("06_bridge_culvert_reset.csv"))
}

# ---- হাতে যাচাই করা শুকনো রাস্তা (FORCE_DRY_WAYS) -----------------
if (exists("FORCE_DRY_WAYS") && length(FORCE_DRY_WAYS) > 0) {
  segw <- e$way_id[match(flood$seg_id, e$seg_id)]
  dry <- segw %in% FORCE_DRY_WAYS
  flood$fix_manual <- dry
  for (col in grep("^S[0-9]", names(flood), value = TRUE)) {
    flood[[col]][dry & flood[[col]] %in% TRUE] <- FALSE
  }
  message(sprintf("Manually verified dry roads: %d way(s), %d segment(s) set dry",
                  length(unique(segw[dry])), sum(dry)))
}

# ---- segment থেকে directed edge-এ ফেরত --------------------------
fe <- data.frame(eid = e$eid)
idx <- match(e$seg_id, flood$seg_id)
for (col in setdiff(names(flood), "seg_id")) fe[[col]] <- flood[[col]][idx]
saveRDS(fe, p_proc("flood_edges.rds"))

# ---- Summary ------------------------------------------------------
segl <- e$len_m[!duplicated(e$seg_id)]
km <- function(f) sum(segl[f %in% TRUE]) / 1000
summ <- data.frame(
  scenario = grep("^S[0-9]", names(flood), value = TRUE),
  flooded_road_km = sapply(grep("^S[0-9]", names(flood), value = TRUE),
                           function(s) km(flood[[s]])),
  total_road_km = sum(segl) / 1000
)
summ$flooded_pct <- round(100 * summ$flooded_road_km / summ$total_road_km, 1)
print(summ)
write_csv(summ, p_tab("06_flooded_roads.csv"))

# ---- Map ----------------------------------------------------------
city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
sg <- edges_to_sf(e[!duplicated(e$seg_id), ])
for (s in intersect(c("S1", "S2", "S3"), names(flood))) {
  if (all(is.na(flood[[s]]))) next
  sg$flooded <- flood[[s]][match(sg$seg_id, flood$seg_id)] %in% TRUE
  g <- ggplot() +
    geom_sf(data = city, fill = NA, colour = "grey50") +
    geom_sf(data = sg[!sg$flooded, ], colour = "grey75", linewidth = 0.1) +
    geom_sf(data = sg[sg$flooded, ], colour = "firebrick", linewidth = 0.3) +
    labs(title = paste0(s, ": flooded road links (red)")) +
    theme_map()
  save_map(g, paste0("06_flooded_roads_", s, ".png"))
}
