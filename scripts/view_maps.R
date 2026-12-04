# =====================================================================
# view_maps.R  —  QGIS ছাড়াই output map-এ zoom করে দেখা
# ---------------------------------------------------------------------
# কীভাবে ব্যবহার করবেন:
#   1. একবার চালান:   source("scripts/view_maps.R")
#   2. তারপর console-এ যেকোনো একটা লিখুন, map RStudio-র Viewer-এ খুলবে:
#
#        show_roads()          # ধাপ ২-এর পর: রাস্তা (বড় রাস্তা লাল)
#        show_roads(all = TRUE)  # সব রাস্তা (ধীর হতে পারে)
#        show_hospitals()      # ধাপ ৩-এর পর: hospital, emergency লাল
#        show_s0()             # ধাপ ৫-এর পর: শুকনো দিনের travel time
#        show_flood("S1")      # ধাপ ৬/৭-এর পর: ডোবা রাস্তা ("S2"-ও দিতে পারেন)
#        show_loss("S1")       # ধাপ ৮-এর পর: কত মিনিট বাড়ল, কালো = cut off
#        show_wards("L_S1")    # ধাপ ৯-এর পর: ward-ভিত্তিক ফলাফল
#        show_critical("S1")   # ধাপ ১০-এর পর: top 10 critical রাস্তা
#
#   Viewer-এর "Zoom" বোতাম চাপলে map বড় window-এ খোলে।
#   কোনো hexagon, রাস্তা বা hospital-এ click করলে তার সব তথ্য দেখায়।
#   বাঁ দিকের layer বোতাম দিয়ে basemap বদলানো যায় (যেমন satellite)।
# =====================================================================
source("scripts/00_config.R")
if (!requireNamespace("mapview", quietly = TRUE)) {
  install.packages("mapview", repos = "https://cloud.r-project.org")
}
library(mapview)
mapviewOptions(fgb = TRUE)   # বড় data দ্রুত দেখানোর জন্য

need <- function(f) {
  if (!file.exists(f)) stop("আগে আগের ধাপের script চালান। এই ফাইল নেই: ", f, call. = FALSE)
  f
}
time_breaks <- c(0, 5, 10, 15, 20, 30, 45, 120)

# ---- ধাপ ২: রাস্তা ----------------------------------------------------
show_roads <- function(all = FALSE) {
  roads <- st_read(need(p_proc("roads.gpkg")), quiet = TRUE)
  main <- roads$highway %in% c("trunk", "trunk_link", "primary", "primary_link",
                               "secondary", "secondary_link")
  m <- mapview(roads[main, ], color = "firebrick", lwd = 2, layer.name = "Main roads")
  if (all) m <- m + mapview(roads[!main, ], color = "grey40", lwd = 1, layer.name = "Other roads")
  m
}

# ---- ধাপ ৩: hospital --------------------------------------------------
show_hospitals <- function() {
  h <- st_read(need(p_proc("hospitals.gpkg")), quiet = TRUE)
  h$group <- factor(ifelse(h$emergency %in% TRUE, "Emergency", h$type),
                    levels = c("Emergency", "hospital", "clinic"))
  mapview(h, zcol = "group", col.regions = c("firebrick", "steelblue", "grey50"),
          layer.name = "Hospitals")
}

# ---- ধাপ ৫: S0 travel time ------------------------------------------
show_s0 <- function() {
  hex <- st_read(need(p_proc("hex_s0.gpkg")), quiet = TRUE)
  h <- st_read(need(p_proc("hospitals.gpkg")), quiet = TRUE)
  mapview(hex, zcol = "T_all", at = time_breaks, alpha.regions = 0.7, lwd = 0,
          layer.name = "S0 minutes") +
    mapview(h[h$type == "hospital", ], col.regions = "black", cex = 4, layer.name = "Hospitals")
}

# ---- ধাপ ৬/৭: ডোবা রাস্তা -------------------------------------------
show_flood <- function(s = "S1") {
  net <- readRDS(need(p_proc("network.rds")))
  fe  <- readRDS(need(p_proc("flood_edges.rds")))
  if (all(is.na(fe[[s]]))) stop(s, "-এর flood data নেই।", call. = FALSE)
  e <- net$edges
  f <- e[fe[[s]] %in% TRUE & !duplicated(e$seg_id), ]
  mapview(edges_to_sf(f), color = "dodgerblue", lwd = 2, layer.name = paste(s, "flooded roads"))
}

# ---- ধাপ ৮: access loss -----------------------------------------------
show_loss <- function(s = "S1") {
  hex <- st_read(need(p_proc("hex_results.gpkg")), quiet = TRUE)
  L <- paste0("L_all_", s); cut <- paste0("cut_all_", s)
  if (!L %in% names(hex)) stop(s, "-এর ফলাফল নেই। 07_flood_routing.R চালান।", call. = FALSE)
  m <- mapview(hex[!is.na(hex[[L]]), ], zcol = L, at = c(0, 0.5, 2, 5, 10, 60),
               alpha.regions = 0.7, lwd = 0, layer.name = paste(s, "extra minutes"))
  cutoff <- hex[hex[[cut]] %in% TRUE, ]
  if (nrow(cutoff) > 0) m <- m + mapview(cutoff, col.regions = "black", lwd = 0,
                                         layer.name = paste(s, "cut off"))
  m
}

# ---- ধাপ ৯: ward ------------------------------------------------------
show_wards <- function(var = "L_S1") {
  w <- st_read(need(p_raw("wards.gpkg")), quiet = TRUE)
  tab <- p_tab("08_ward_table.csv")
  if (file.exists(tab)) {
    d <- read_csv(tab, show_col_types = FALSE, col_types = cols(ward_id = "c"))
    w$ward_id <- as.character(w$ward_id)
    w <- dplyr::left_join(w, d[, c("ward_id", setdiff(names(d), names(w)))], by = "ward_id")
  }
  if (var %in% names(w)) mapview(w, zcol = var, layer.name = var) else mapview(w, layer.name = "Wards")
}

# ---- ধাপ ১০: critical links -------------------------------------------
show_critical <- function(s = "S1", top = 10) {
  net <- readRDS(need(p_proc("network.rds")))
  fe  <- readRDS(need(p_proc("flood_edges.rds")))
  cl  <- read_csv(need(p_tab(paste0("09_critical_links_", s, ".csv"))),
                  show_col_types = FALSE, col_types = cols(way_id = "c"))
  e <- net$edges
  ids <- head(cl$way_id, top)
  sel <- e[e$way_id %in% ids & fe[[s]] %in% TRUE & !duplicated(e$seg_id), ]
  sel <- edges_to_sf(sel)
  sel$rank <- cl$rank[match(sel$way_id, cl$way_id)]
  show_flood(s) +
    mapview(sel, zcol = "rank", lwd = 5, layer.name = paste("Top", top, "critical"))
}

message("Map function গুলো তৈরি। যেমন: show_s0()")
