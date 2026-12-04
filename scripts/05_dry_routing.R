# =====================================================================
# 05_dry_routing.R  —  S0: শুকনো দিনে নিকটতম hospital-এ কত সময় (O1)
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে:
#   - কিছু না, 01-04 চালানো থাকলেই হবে।
#   - চালানোর পর map দেখে যাচাই করুন: hospital-এর কাছে সময় কম (সবুজ/হলুদ),
#     শহরের কিনারায় বেশি হওয়া উচিত। কোথাও অদ্ভুত লাল দাগ থাকলে সেখানে
#     রাস্তা বিচ্ছিন্ন কি না দেখুন।
#   - outputs/tables/05_s0_summary.csv-এর সংখ্যাগুলো paper-এর Table 2-এ যাবে।
#
# Output: data/processed/origins.rds, data/processed/hex_s0.gpkg
# =====================================================================
source("scripts/00_config.R")

net  <- readRDS(p_proc("network.rds"))
hex  <- st_read(p_proc("hex.gpkg"), quiet = TRUE)
hosp <- st_read(p_proc("hospitals.gpkg"), quiet = TRUE)

# ---- Snap: origin আর hospital-কে নিকটতম রাস্তার বিন্দুতে বসানো -------
cent <- suppressWarnings(st_centroid(hex))
sn <- snap_to_network(cent, net)
hex$vid <- sn$vid
hex$snap_m <- sn$snap_m
hex$has_road <- hex$snap_m <= MAX_SNAP_M
message(sprintf("%d hexagons (%.1f%% of population) have no road within %d m and are excluded.",
                sum(!hex$has_road), 100 * sum(hex$pop[!hex$has_road]) / sum(hex$pop), MAX_SNAP_M))

# [Revision] বাদ পড়া hexagon-এর population আর অবস্থান
exc <- hex[!hex$has_road, ]
if (nrow(exc) > 0) {
  ec <- st_coordinates(st_transform(suppressWarnings(st_centroid(exc)), CRS_LL))
  write_csv(data.frame(hex_id = exc$hex_id, pop = round(exc$pop), snap_m = round(exc$snap_m),
                       lon = round(ec[, 1], 5), lat = round(ec[, 2], 5)), p_tab("05_excluded_hexagons.csv"))
}
hs <- snap_to_network(hosp, net)
hosp$vid <- hs$vid
hosp$snap_m <- hs$snap_m
if (any(hosp$snap_m > 300)) {
  warning("কিছু hospital রাস্তা থেকে 300 m-এর বেশি দূরে। outputs/tables/05_far_hospitals.csv দেখুন।")
  write_csv(st_drop_geometry(hosp[hosp$snap_m > 300, ]), p_tab("05_far_hospitals.csv"))
}

# শুধু hospital (clinic বাদ) মূল analysis-এ; clinic 10_sensitivity-তে
hosp_main <- hosp[hosp$type == "hospital", ]

origins <- list(
  hex_vid  = hex$vid, has_road = hex$has_road, pop = hex$pop,
  hosp_all = hosp_main$vid,
  hosp_emg = hosp_main$vid[hosp_main$emergency],
  hosp_with_clinics = hosp$vid
)
saveRDS(origins, p_proc("origins.rds"))

# ---- Routing ------------------------------------------------------
t0 <- edge_time_s(net$edges, speed_factor = SPEED_FACTOR["mid"])
g0 <- make_graph(net, t0)

hex$T_all <- time_to_nearest(g0, hex$vid, origins$hosp_all)
if (length(origins$hosp_emg) > 0) {
  hex$T_emg <- time_to_nearest(g0, hex$vid, origins$hosp_emg)
} else {
  hex$T_emg <- NA_real_
  warning("কোনো emergency hospital tag করা নেই। 03_hospitals.R-এর ধাপ খ শেষ করুন।")
}
cnt <- count_within(g0, hex$vid, origins$hosp_all)
hex <- cbind(hex, cnt)
hex$T_all[!hex$has_road] <- NA
hex$T_emg[!hex$has_road] <- NA

st_write(hex, p_proc("hex_s0.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# ---- Summary (population-weighted) -------------------------------
ok <- hex$has_road
wm <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[is.finite(x)], na.rm = TRUE)
summ <- data.frame(
  measure = c("Population analysed", "Mean time to nearest hospital (min)",
              "Mean time to nearest emergency hospital (min)",
              "Population > 15 min from a hospital (%)",
              "Population > 30 min from an emergency hospital (%)",
              "Mean hospitals reachable in 30 min"),
  value = c(sum(hex$pop[ok]),
            wm(hex$T_all[ok], hex$pop[ok]),
            wm(hex$T_emg[ok], hex$pop[ok]),
            100 * sum(hex$pop[ok][hex$T_all[ok] > 15]) / sum(hex$pop[ok]),
            100 * sum(hex$pop[ok][hex$T_emg[ok] > 30], na.rm = TRUE) / sum(hex$pop[ok]),
            wm(hex$n_30min[ok], hex$pop[ok]))
)
summ$value <- round(summ$value, 2)
print(summ)
write_csv(summ, p_tab("05_s0_summary.csv"))

# ---- Map ----------------------------------------------------------
brks <- c(0, 5, 10, 15, 20, 30, 45, Inf)
hex$T_cls <- as.character(cut(hex$T_all, brks, right = FALSE,
                 labels = c("<5", "5-10", "10-15", "15-20", "20-30", "30-45", "45+")))
hex$T_cls[!hex$has_road] <- "Excluded (no road within 500 m)"   # [Revision] legend-এ "NA"-এর বদলে অর্থ
hex$T_cls <- factor(hex$T_cls, c("<5", "5-10", "10-15", "15-20", "20-30", "30-45", "45+", "Excluded (no road within 500 m)"))
g <- ggplot() +
  geom_sf(data = hex, aes(fill = T_cls), colour = NA) +
  geom_sf(data = hosp_main, shape = 3, size = 1.2, stroke = 0.6) +
  scale_fill_manual(values = c(setNames(rev(RColorBrewer::brewer.pal(7, "RdYlGn")),
                                        c("<5", "5-10", "10-15", "15-20", "20-30", "30-45", "45+")),
                               `Excluded (no road within 500 m)` = "grey85"), drop = FALSE, name = "Minutes") +
  labs(title = "S0 (dry): travel time to the nearest hospital",
       caption = "+ = hospital; grey = no road within 500 m") +
  theme_map()
save_map(g, "05_s0_travel_time.png")
