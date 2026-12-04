# =====================================================================
# 02_roads.R  —  OSM রাস্তা নামানো আর routing network বানানো
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে:
#   - Internet চালু রেখে চালান। Overpass server থেকে রাস্তা নামবে
#     (৫-১৫ মিনিট লাগতে পারে)।
#   - Overpass "timeout" বা "429" error দিলে নিচের OPTION B দেখুন:
#     Geofabrik থেকে bangladesh-latest.osm.pbf নামিয়ে data/raw/-এ রাখুন,
#     তারপর USE_GEOFABRIK <- TRUE করে আবার চালান।
#   - চালানোর পর outputs/maps/02_roads.png দেখুন। পুরান ঢাকার গলিগুলো
#     আছে কি না zoom করে মিলিয়ে নিন (Google Maps-এর সাথে)।
#
# Output: data/processed/roads.gpkg, data/processed/network.rds
# =====================================================================
source("scripts/00_config.R")

USE_GEOFABRIK <- FALSE   # Overpass কাজ না করলে TRUE করুন

study_area <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
bb <- st_bbox(st_transform(study_area, CRS_LL))
road_classes <- names(SPEED_KMH)

# Geofabrik file data/raw/-এ থাকলে Overpass-এর দরকার নেই
if (file.exists(p_raw("bangladesh-latest.osm.pbf"))) USE_GEOFABRIK <- TRUE

if (!USE_GEOFABRIK) {
  # ---- OPTION A: Overpass (osmdata) -------------------------------
  # একটা server ব্যস্ত বা বন্ধ থাকলে (502, 504, timeout) পরেরটা চেষ্টা করে।
  need_osmdata()
  servers <- c("https://overpass-api.de/api/interpreter",
               "https://overpass.kumi.systems/api/interpreter",
               "https://maps.mail.ru/osm/tools/overpass/api/interpreter",
               "https://overpass.private.coffee/api/interpreter")
  roads <- NULL
  for (srv in servers) {
    message("Trying Overpass server: ", srv)
    set_overpass_url(srv)
    q <- opq(bbox = bb, timeout = 900, memsize = 2e9) |>
      add_osm_feature(key = "highway", value = road_classes)
    roads <- tryCatch(osmdata_sf(q)$osm_lines,
                      error = function(e) { message("  ব্যর্থ: ", conditionMessage(e)); NULL })
    if (!is.null(roads) && nrow(roads) > 1000) break
    roads <- NULL
  }
  if (!is.null(roads)) {
    qw <- opq(bbox = bb, timeout = 900) |>
      add_osm_feature(key = "waterway", value = c("river", "canal", "stream", "drain", "ditch"))
    waterways <- tryCatch(osmdata_sf(qw)$osm_lines, error = function(e) NULL)
  }
  if (is.null(roads)) {
    stop("কোনো Overpass server কাজ করেনি। কিছুক্ষণ পর আবার চেষ্টা করুন, অথবা ",
         "Geofabrik থেকে bangladesh-latest.osm.pbf নামিয়ে data/raw/-এ রেখে আবার চালান।",
         call. = FALSE)
  }
} else {
  # ---- OPTION B: Geofabrik pbf (osmextract) -----------------------
  # https://download.geofabrik.de/asia/bangladesh.html থেকে
  # bangladesh-latest.osm.pbf নামিয়ে data/raw/ এ রাখুন
  if (!requireNamespace("osmextract", quietly = TRUE)) install.packages("osmextract")
  # force_vectortranslate = TRUE: নতুন tag (bridge, tunnel) যোগ হলে আগের
  # তৈরি .gpkg ব্যবহার না করে আবার pbf থেকে পড়ে (কয়েক মিনিট বেশি লাগে)
  lines <- osmextract::oe_read(
    p_raw("bangladesh-latest.osm.pbf"), layer = "lines",
    extra_tags = c("oneway", "junction", "bridge", "tunnel", "layer"),
    boundary = st_transform(study_area, CRS_LL), boundary_type = "clipsrc",
    force_vectortranslate = TRUE
  )
  roads <- lines[!is.na(lines$highway), ]
  waterways <- lines[!is.na(lines$waterway) &
                     lines$waterway %in% c("river", "canal", "stream", "drain", "ditch"), ]
}

# ---- নদী-খাল (bridge আর culvert চেনার জন্য, 06-এ লাগে) ------------
if (exists("waterways") && !is.null(waterways) && nrow(waterways) > 0) {
  waterways <- st_transform(waterways[, intersect(c("osm_id", "name", "waterway"), names(waterways))], CRS_M)
  st_write(waterways, p_proc("waterways.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  message(sprintf("Waterways saved: %d lines (river, canal, stream, drain)", nrow(waterways)))
} else {
  warning("নদী-খালের data পাওয়া যায়নি; 06-এ culvert চেনা যাবে না, শুধু bridge tag ব্যবহার হবে।")
}

# ---- পরিষ্কার করা -------------------------------------------------
keep_cols <- intersect(c("osm_id", "name", "highway", "oneway", "junction", "bridge", "tunnel"), names(roads))
roads <- roads[roads$highway %in% road_classes, keep_cols]
roads <- st_transform(roads, CRS_M)
roads <- roads[st_intersects(roads, study_area, sparse = FALSE)[, 1], ]
if (!"oneway" %in% names(roads)) roads$oneway <- NA

message(sprintf("Roads kept: %d ways, %.0f km",
                nrow(roads), sum(as.numeric(st_length(roads))) / 1000))
print(sort(table(roads$highway), decreasing = TRUE))

st_write(roads, p_proc("roads.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# ---- Network ------------------------------------------------------
net <- build_network(roads)
message(sprintf("Network: %d directed edges, %d vertices (largest connected part)",
                nrow(net$edges), sum(net$vertices$in_net)))
saveRDS(net, p_proc("network.rds"))

# ---- Map ----------------------------------------------------------
g <- ggplot() +
  geom_sf(data = study_area, fill = NA, colour = "grey60", linetype = 2) +
  geom_sf(data = roads, aes(colour = highway %in% c("trunk", "primary", "secondary")),
          linewidth = 0.15, show.legend = FALSE) +
  scale_colour_manual(values = c(`TRUE` = "firebrick", `FALSE` = "grey40")) +
  labs(title = "OSM road network (red = trunk, primary, secondary)") +
  theme_map()
save_map(g, "02_roads.png")
