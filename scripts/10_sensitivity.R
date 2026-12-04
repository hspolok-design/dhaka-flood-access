# =====================================================================
# 10_sensitivity.R  —  ফলাফল কতটা নির্ভরযোগ্য (robustness ও validation)
# ---------------------------------------------------------------------
# চারটা পরীক্ষা:
#   ক. Speed: low (0.6x) আর high (1.5x) speed-এ ফলাফল কতটা বদলায়
#   খ. Hospital set: clinic যোগ করলে কী হয়
#   গ. Climate: S2-তে বেশি এলাকা ডুবলে (10%, 20%, 25%)
#   ঘ. Validation: সংবাদপত্রের জলাবদ্ধ জায়গা S1/S2-এর flooded রাস্তার
#      কাছে পড়ে কি না, এলোমেলো জায়গার তুলনায়
#
# আপনাকে যা করতে হবে (শুধু ঘ-এর জন্য):
#   - data/raw/hotspots.csv বানান, column: name, lon, lat, date, source
#   - প্রতিটা সংবাদপত্রের রিপোর্ট থেকে জলাবদ্ধ জায়গার নাম নিন, Google
#     Maps-এ খুঁজে coordinate (lat, lon) কপি করুন। অন্তত ৩০-৫০টা জায়গা।
#   - Event-এর সাথে মিলিয়ে নিন (S1-এর event-এর দিনের রিপোর্ট আলাদা
#     রাখলে ভালো: date column দিয়ে)।
#
# Output: outputs/tables/10_*.csv
# =====================================================================
source("scripts/00_config.R")

net <- readRDS(p_proc("network.rds"))
org <- readRDS(p_proc("origins.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
hex <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
e <- net$edges
ok <- hex$has_road; ov <- hex$vid[ok]; pop <- hex$pop[ok]; P <- sum(pop)

# "arterial": বড় রাস্তায় ভিড় বেশি (speed অর্ধেক), গলিতে স্বাভাবিক।
# সব রাস্তার speed একই গুণে বদলালে পথ বদলায় না, শুধু সময় বদলায়; তাই
# এই পরীক্ষাটা দেখায় রাস্তার ধরন অনুযায়ী speed বদলালে ফলাফল কতটা টেকে।
arterial <- e$highway %in% c("trunk", "trunk_link", "primary", "primary_link",
                             "secondary", "secondary_link")
speed_vec <- function(speed) {
  if (speed == "arterial") ifelse(arterial, 0.5, 1) else rep(SPEED_FACTOR[[speed]], nrow(e))
}
run <- function(speed = "mid", flood_col = NULL, targets = org$hosp_all) {
  closed <- if (is.null(flood_col)) NULL else fe[[flood_col]] %in% TRUE
  g <- make_graph(net, edge_time_s(e, speed_vec(speed)), closed)
  time_to_nearest(g, ov, targets)
}
metrics <- function(T0, T1, label) {
  f <- is.finite(T0) & is.finite(T1)
  data.frame(test = label,
             mean_time_dry = sum(pop[is.finite(T0)] * T0[is.finite(T0)]) / sum(pop[is.finite(T0)]),
             mean_time_flood = sum(pop[is.finite(T1)] * T1[is.finite(T1)]) / sum(pop[is.finite(T1)]),
             pop_hours_lost = sum(pop[f] * (T1[f] - T0[f])) / 60,
             pop_cut_off_pct = 100 * sum(pop[is.finite(T0) & !is.finite(T1)]) / P)
}
scen <- intersect(c("S1", "S2", "S3"), names(fe))
scen <- scen[sapply(scen, function(s) !all(is.na(fe[[s]])))]
out <- list()

# ---- ক. Speed ------------------------------------------------------
for (sp in c(names(SPEED_FACTOR), "arterial")) {
  T0 <- run(sp)
  for (s in scen) {
    T1 <- run(sp, s)
    m <- metrics(T0, T1, paste0("speed_", sp, "_", s))
    if (sp != "mid") {
      Lm <- hex[[paste0("L_all_", s)]][ok]; L <- T1 - T0
      f <- is.finite(L) & !is.na(Lm)
      m$spearman_vs_mid <- cor(L[f], Lm[f], method = "spearman")
    } else m$spearman_vs_mid <- 1
    out[[length(out) + 1]] <- m
  }
}

# ---- খ. Clinic সহ --------------------------------------------------
T0c <- run(targets = org$hosp_with_clinics)
for (s in scen) {
  m <- metrics(T0c, run(flood_col = s, targets = org$hosp_with_clinics), paste0("with_clinics_", s))
  m$spearman_vs_mid <- NA
  out[[length(out) + 1]] <- m
}

# ---- গ. Climate (S2 deeper) ----------------------------------------
T0 <- run()
for (s in grep("^S2_p", names(fe), value = TRUE)) {
  m <- metrics(T0, run(flood_col = s), paste0("climate_", s))
  m$spearman_vs_mid <- NA
  out[[length(out) + 1]] <- m
}

sens <- do.call(rbind, out)
sens[, -1] <- round(sens[, -1], 3)
print(sens)
write_csv(sens, p_tab("10_sensitivity.csv"))

# ---- ঘ. Validation -------------------------------------------------
hs_file <- p_raw("hotspots.csv")
if (file.exists(hs_file)) {
  hs <- read_csv(hs_file, show_col_types = FALSE) |>
    st_as_sf(coords = c("lon", "lat"), crs = CRS_LL) |> st_transform(CRS_M)
  city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
  seg <- e[!duplicated(e$seg_id), ]
  set.seed(42)
  rnd <- st_as_sf(seg[sample(nrow(seg), 2000), ], coords = c("mid_x", "mid_y"), crs = CRS_M)
  rnd <- rnd[lengths(st_intersects(rnd, city)) > 0, ]
  val <- list()
  hs_tab <- data.frame(name = hs$name)
  # S3 hotspot থেকেই বানানো, তাই তাকে hotspot দিয়ে যাচাই করা যায় না
  for (s in setdiff(scen, "S3")) {
    fl <- seg[fe[[s]][match(seg$eid, fe$eid)] %in% TRUE, ]
    fl_pts <- st_as_sf(fl, coords = c("mid_x", "mid_y"), crs = CRS_M)
    near_hit <- function(p) {
      d <- st_distance(p, fl_pts[st_nearest_feature(p, fl_pts), ], by_element = TRUE)
      as.numeric(d) <= 150
    }
    if (nrow(fl_pts) == 0) next
    hs_tab[[paste0("dist_m_", s)]] <- round(as.numeric(st_distance(hs, fl_pts[st_nearest_feature(hs, fl_pts), ], by_element = TRUE)))
    hit_h <- mean(near_hit(hs)); hit_r <- mean(near_hit(rnd))
    val[[s]] <- data.frame(scenario = s, n_hotspots = nrow(hs),
                           hotspot_hit_rate = hit_h, random_road_hit_rate = hit_r,
                           ratio = hit_h / hit_r,
                           p_value_binom = binom.test(sum(near_hit(hs)), nrow(hs), hit_r,
                                                      alternative = "greater")$p.value)
  }
  val <- do.call(rbind, val); val[, -1] <- round(val[, -1], 3)
  print(val)
  write_csv(val, p_tab("10_validation.csv"))
  # প্রতিটা hotspot নিকটতম ডোবা রাস্তা থেকে কত দূরে (কোনগুলো ধরা পড়ল, কোনগুলো পড়ল না)
  ctr <- st_transform(st_sfc(st_point(CENTER_LONLAT), crs = CRS_LL), CRS_M)
  hs_tab$dist_center_km <- round(as.numeric(st_distance(hs, ctr)) / 1000, 1)
  write_csv(hs_tab, p_tab("10_validation_hotspots.csv"))
  message("ratio > 1 মানে model এলোমেলোর চেয়ে ভালোভাবে জলাবদ্ধ জায়গা ধরছে।")
} else {
  message("data/raw/hotspots.csv নেই, validation বাদ।")
}
