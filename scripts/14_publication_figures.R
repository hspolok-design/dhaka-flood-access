# =====================================================================
# 14_publication_figures.R  —  Fig. 1-এর নতুন panel (reviewer comment)
# ---------------------------------------------------------------------
# Reviewer চেয়েছেন: location inset, scale bar, north arrow, জায়গার নাম
# (Demra, Matuail, পূর্ব প্রান্ত), বড় legend আর hospital symbol।
# চারটা panel আলাদা PNG হিসেবে বের হয়; পরে একসাথে বসানো হবে।
#
# জায়গার নামের coordinate আনুমানিক। Map-এ ভুল জায়গায় বসলে PLACES-এ
# lon/lat ঠিক করে আবার চালান।
#
# Output: outputs/maps/14_fig1a_study_area.png ... 14_fig1d_population.png
# =====================================================================
source("scripts/00_config.R")

city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
sa   <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
hex  <- st_read(p_proc("hex.gpkg"), quiet = TRUE)
hosp <- st_read(p_proc("hospitals.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
net  <- readRDS(p_proc("network.rds"))
cu <- st_union(city)

PLACES <- data.frame(
  name = c("Uttara", "Uttar Khan", "Mirpur", "Gulshan", "Badda", "Beraid", "Dhanmondi",
           "Old Dhaka", "Jatrabari", "Matuail", "Demra", "Sarulia"),
  lon  = c(90.398, 90.447, 90.366, 90.414, 90.428, 90.512, 90.375,
           90.405, 90.434, 90.463, 90.494, 90.516),
  lat  = c(23.874, 23.880, 23.806, 23.792, 23.778, 23.786, 23.746,
           23.712, 23.710, 23.702, 23.722, 23.712))
pl <- st_transform(st_as_sf(PLACES, coords = c("lon", "lat"), crs = CRS_LL), CRS_M)
plc <- cbind(PLACES, st_coordinates(pl))

bb <- st_bbox(sa)
scalebar <- function(len_km = 5) {
  x0 <- bb["xmin"] + 0.05 * (bb["xmax"] - bb["xmin"]); y0 <- bb["ymin"] + 0.04 * (bb["ymax"] - bb["ymin"])
  h <- 0.012 * (bb["ymax"] - bb["ymin"]); half <- len_km * 500
  list(
    annotate("rect", xmin = x0, xmax = x0 + half, ymin = y0, ymax = y0 + h, fill = "black", colour = "black"),
    annotate("rect", xmin = x0 + half, xmax = x0 + 2 * half, ymin = y0, ymax = y0 + h, fill = "white", colour = "black"),
    annotate("text", x = c(x0, x0 + half, x0 + 2 * half), y = y0 + 2.6 * h,
             label = c("0", len_km / 2, paste(len_km, "km")), size = 3))
}
north <- function() {
  x <- bb["xmax"] - 0.06 * (bb["xmax"] - bb["xmin"]); y <- bb["ymax"] - 0.12 * (bb["ymax"] - bb["ymin"])
  d <- 0.06 * (bb["ymax"] - bb["ymin"])
  list(annotate("segment", x = x, xend = x, y = y, yend = y + d, arrow = arrow(length = unit(0.18, "cm")), linewidth = 0.6),
       annotate("text", x = x, y = y + d * 1.35, label = "N", size = 3.5, fontface = "bold"))
}
base_theme <- theme_void(base_size = 11) +
  theme(legend.position = "right", legend.title = element_text(size = 10), legend.text = element_text(size = 9),
        legend.key.size = unit(0.5, "cm"))
frame <- coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], expand = FALSE, datum = NA)
save_fig <- function(g, f, w = 6.5, h = 6.5) { ggsave(p_map(f), g, width = w, height = h, dpi = 300, bg = "white"); message("Saved ", p_map(f)) }

# ---- (a) study area, places, inset --------------------------------
# city.gpkg-এ দুই city corporation (name column); নাম থেকে লেবেল
corp_u <- city
corp_u$corp <- ifelse(grepl("North", corp_u$name), "Dhaka North (DNCC)",
                      ifelse(grepl("South", corp_u$name), "Dhaka South (DSCC)", corp_u$name))
ga <- ggplot() +
  geom_sf(data = sa, fill = "grey96", colour = "grey55", linetype = "dashed", linewidth = 0.3) +
  geom_sf(data = corp_u, aes(fill = corp), colour = "grey30", linewidth = 0.4, alpha = 0.7) +
  geom_point(data = plc, aes(X, Y), size = 1.2) +
  geom_text(data = plc, aes(X, Y, label = name), size = 3.1, nudge_y = 650, fontface = "bold") +
  scale_fill_manual(values = c("#cfe1f2", "#f6d7c3"), name = NULL) +
  scalebar() + north() + frame + base_theme + theme(legend.position = "bottom")
adm <- p_raw("hdx_admin/bgd_admin3.shp")
if (file.exists(adm)) {
  bgd <- st_read(adm, quiet = TRUE) |> st_make_valid() |> st_union() |> st_transform(CRS_M) |> st_simplify(dTolerance = 1000)
  inset <- ggplot() + geom_sf(data = bgd, fill = "grey85", colour = "grey40", linewidth = 0.2) +
    geom_sf(data = st_as_sfc(st_bbox(sa)), fill = NA, colour = "red", linewidth = 0.8) +
    coord_sf(datum = NA) + theme_void() + theme(panel.border = element_rect(colour = "grey40", fill = NA))
  ga <- ga + annotation_custom(ggplotGrob(inset),
                               xmin = bb["xmin"], xmax = bb["xmin"] + 0.27 * (bb["xmax"] - bb["xmin"]),
                               ymin = bb["ymax"] - 0.30 * (bb["ymax"] - bb["ymin"]), ymax = bb["ymax"])
} else message("Inset বাদ: ", adm, " নেই")
save_fig(ga, "14_fig1a_study_area.png")

# ---- (b) road network ---------------------------------------------
e <- net$edges[!duplicated(net$edges$seg_id), ]
e$cls <- ifelse(e$highway %in% c("motorway", "motorway_link", "trunk", "trunk_link", "primary", "primary_link",
                                 "secondary", "secondary_link"), "Trunk, primary, secondary", "Other roads")
es <- edges_to_sf(e)
gb <- ggplot() +
  geom_sf(data = sa, fill = NA, colour = "grey55", linetype = "dashed", linewidth = 0.3) +
  geom_sf(data = es[es$cls == "Other roads", ], aes(colour = cls), linewidth = 0.08) +
  geom_sf(data = es[es$cls != "Other roads", ], aes(colour = cls), linewidth = 0.35) +
  geom_sf(data = cu, fill = NA, colour = "grey20", linewidth = 0.4) +
  scale_colour_manual(values = c("Trunk, primary, secondary" = "#c0392b", "Other roads" = "grey55"), name = NULL) +
  guides(colour = guide_legend(override.aes = list(linewidth = 1.2))) +
  scalebar() + frame + base_theme + theme(legend.position = "bottom")
save_fig(gb, "14_fig1b_roads.png")

# ---- (c) health facilities ----------------------------------------
hosp$cls <- ifelse(hosp$type != "hospital", "Clinic (sensitivity only)",
                   ifelse(hosp$emergency %in% TRUE, "Hospital, 24-h emergency", "Hospital, other"))
hosp$cls <- factor(hosp$cls, c("Hospital, 24-h emergency", "Hospital, other", "Clinic (sensitivity only)"))
hosp <- hosp[order(-as.integer(hosp$cls)), ]
gc <- ggplot() +
  geom_sf(data = sa, fill = NA, colour = "grey55", linetype = "dashed", linewidth = 0.3) +
  geom_sf(data = cu, fill = "grey97", colour = "grey20", linewidth = 0.4) +
  geom_sf(data = hosp, aes(colour = cls, size = cls, shape = cls)) +
  scale_colour_manual(values = c("#c0392b", "#2c6fbb", "grey60"), name = NULL) +
  scale_size_manual(values = c(2.2, 1.8, 0.9), name = NULL) +
  scale_shape_manual(values = c(17, 16, 16), name = NULL) +
  scalebar() + frame + base_theme + theme(legend.position = "bottom", legend.direction = "vertical")
save_fig(gc, "14_fig1c_facilities.png")

# ---- (d) population ------------------------------------------------
gd <- ggplot() +
  geom_sf(data = sa, fill = NA, colour = "grey55", linetype = "dashed", linewidth = 0.3) +
  geom_sf(data = hex, aes(fill = pop), colour = NA) +
  geom_sf(data = cu, fill = NA, colour = "grey20", linewidth = 0.4) +
  scale_fill_viridis_c(trans = "sqrt", name = "Residents per\nhexagon", labels = scales::comma) +
  scalebar() + frame + base_theme
save_fig(gd, "14_fig1d_population.png")
