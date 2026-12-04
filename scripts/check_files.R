# =====================================================================
# check_files.R  —  সব download করা file ঠিক জায়গায় আছে কি না যাচাই
# ---------------------------------------------------------------------
# Script চালানো শুরুর আগে একবার চালান। প্রতিটা file-এর পাশে OK বা
# MISSING দেখাবে। MISSING থাকলে নাম বা folder ঠিক করে আবার চালান।
# =====================================================================
source("scripts/00_config.R")

has_files <- function(dir, pattern) {
  length(list.files(dir, pattern = pattern, recursive = TRUE, ignore.case = TRUE)) > 0
}

checks <- data.frame(
  step = c("3", "4", "6/7 (S1)", "7 (S2)", "9"),
  what = c("Hospital GeoJSON (HDX)", "WorldPop population",
           "Sentinel-1 flood mask (GEE)", "FABDEM elevation", "Ward boundary shapefile (HDX)"),
  where = c("data/raw/hotosm/*.geojson", "data/raw/worldpop.tif",
            "data/raw/s1_flood_mask.tif", "data/raw/fabdem/*.tif", "data/raw/hdx_admin/*.shp"),
  ok = c(has_files(p_raw("hotosm"), "\\.(geojson|shp|gpkg)$"),
         file.exists(p_raw("worldpop.tif")),
         file.exists(p_raw("s1_flood_mask.tif")),
         has_files(p_raw("fabdem"), "\\.tif$"),
         has_files(p_raw("hdx_admin"), "\\.shp$"))
)
checks$status <- ifelse(checks$ok, "OK", "MISSING")
print(checks[, c("step", "what", "where", "status")], row.names = FALSE)

# ---- ফাইলগুলো খোলা যায় কি না, আর ঢাকা ঢাকে কি না -----------------
dhaka <- c(90.40, 23.78)   # ঢাকার মাঝামাঝি একটা বিন্দু (lon, lat)
covers <- function(r) {
  e <- ext(project(as.polygons(ext(r), crs = crs(r)), "EPSG:4326"))   # শুধু সীমানা, পুরো raster নয়
  dhaka[1] > e$xmin && dhaka[1] < e$xmax && dhaka[2] > e$ymin && dhaka[2] < e$ymax
}
try_check <- function(label, expr) {
  res <- tryCatch(expr, error = function(e) paste("ERROR:", conditionMessage(e)))
  message(sprintf("%-28s %s", label, res))
}

message("\nFile-এর ভেতরটা যাচাই:")
if (checks$ok[1]) try_check("Hospital file", {
  f <- list.files(p_raw("hotosm"), "\\.(geojson|shp|gpkg)$", full.names = TRUE, recursive = TRUE)[1]
  d <- st_read(f, quiet = TRUE)
  cols <- intersect(c("amenity", "healthcare", "name"), names(d))
  sprintf("%d features; columns found: %s", nrow(d), paste(cols, collapse = ", "))
})
if (checks$ok[2]) try_check("WorldPop", {
  r <- rast(p_raw("worldpop.tif"))
  sprintf("resolution %.5f deg; covers Dhaka: %s", res(r)[1], covers(r))
})
if (checks$ok[3]) try_check("S1 flood mask", {
  r <- rast(p_raw("s1_flood_mask.tif"))
  v <- unique(values(r, mat = FALSE))
  sprintf("values: %s; covers Dhaka: %s", paste(sort(v[!is.na(v)]), collapse = "/"), covers(r))
})
if (checks$ok[4]) try_check("FABDEM", {
  f <- list.files(p_raw("fabdem"), "\\.tif$", full.names = TRUE, recursive = TRUE)
  r <- if (length(f) == 1) rast(f) else vrt(f)
  sprintf("%d tile(s); covers Dhaka: %s", length(f), covers(r))
})
if (checks$ok[5]) try_check("Ward shapefile", {
  f <- list.files(p_raw("hdx_admin"), "\\.shp$", full.names = TRUE, recursive = TRUE)
  paste("found:", paste(basename(f), collapse = ", "))
})

if (all(checks$ok)) {
  message("\nসব file আছে। এবার 01_study_area.R থেকে শুরু করুন।")
} else {
  message("\nMISSING file গুলো ঠিক করুন। তবে ধাপ ১-৫ শুরু করতে শুধু Hospital আর WorldPop লাগে।")
}
