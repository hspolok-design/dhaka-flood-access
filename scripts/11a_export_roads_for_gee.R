# =====================================================================
# 11a_export_roads_for_gee.R  —  রাস্তার মাঝের বিন্দুগুলো GEE-তে পাঠানোর জন্য CSV
# ---------------------------------------------------------------------
# কেন: S2 নিয়ম (নিচু 15% রাস্তা বা TPI <= -1 m) বাস্তব বন্যার সাথে মেলে কি না,
#      আর বাস্তবে রাস্তায় পানি কত গভীর ছিল, তা GEE-তে মাপা হবে।
#
# চালানোর আগে: 02 আর 06 চালানো থাকতে হবে (network.rds, flood_edges.rds)।
# Output: data/processed/road_points_gee.csv
#   তারপর GEE Code Editor > Assets > NEW > CSV file দিয়ে upload করুন।
#   Upload-এর সময় "X column" = longitude, "Y column" = latitude দিন।
#   Asset-এর নাম দিন road_points_gee।
# =====================================================================

source("scripts/00_config.R")
suppressPackageStartupMessages({ library(sf); library(readr) })

net <- readRDS(p_proc("network.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
e   <- net$edges

# প্রতিটা segment-এর একটা সারি (দুই দিকের edge একই segment)
e$S2   <- fe$S2[match(e$eid, fe$eid)]
e$elev <- fe$elev[match(e$eid, fe$eid)]
e$tpi  <- fe$tpi[match(e$eid, fe$eid)]
seg <- e[!duplicated(e$seg_id), c("seg_id", "way_id", "highway", "len_m",
                                   "mid_x", "mid_y", "elev", "tpi", "S2")]
seg <- seg[!is.na(seg$elev), ]

pts <- st_as_sf(seg, coords = c("mid_x", "mid_y"), crs = CRS_M) |> st_transform(CRS_LL)
xy  <- st_coordinates(pts)
out <- data.frame(seg_id = seg$seg_id, way_id = seg$way_id, highway = seg$highway,
                  len_m = round(seg$len_m, 1), elev = round(seg$elev, 2),
                  tpi = round(seg$tpi, 2), S2 = as.integer(seg$S2 %in% TRUE),
                  longitude = round(xy[, 1], 6), latitude = round(xy[, 2], 6))

write_csv(out, p_proc("road_points_gee.csv"))
message(sprintf("%d road segments written to %s (S2 flooded: %d)",
                nrow(out), p_proc("road_points_gee.csv"), sum(out$S2)))
message(sprintf("S2 elevation threshold used in the paper: %.2f m (p = %.2f)",
                quantile(seg$elev, S2_LOW_PERCENTILE, na.rm = TRUE), S2_LOW_PERCENTILE))
