# =====================================================================
# 01_study_area.R  —  ঢাকা শহরের boundary (thana জোড়া দিয়ে) আর 2 km buffer
# ---------------------------------------------------------------------
# Boundary আসে HDX-এর BBS admin boundary থেকে (data/raw/hdx_admin/bgd_admin3.shp)।
# Dhaka district-এর সব thana/upazila নেওয়া হয়, শুধু গ্রামীণ upazila
# (RURAL_UPAZILAS) বাদ দিয়ে। এই thana-গুলো মিলে মোটামুটি DNCC + DSCC এলাকা।
#
# আপনাকে যা করতে হবে:
#   1. চালান। Console-এ কোন কোন thana নেওয়া হলো আর মোট area দেখাবে।
#   2. outputs/maps/01_study_area.png খুলে দেখুন: শুধু শহর এসেছে কি না,
#      মাঝখানে কোনো ফাঁকা অংশ আছে কি না।
#   3. কোনো thana ভুল করে ঢুকলে বা বাদ পড়লে RURAL_UPAZILAS তালিকা বদলান।
#
# Paper-এ লিখবেন: "Study area = Dhaka metropolitan thanas (BBS admin
# level 3), approximating the DNCC and DSCC area."
#
# নিজের আরও ভালো boundary থাকলে data/raw/city_boundary.gpkg নামে রাখুন
# (একটা "name" column সহ)। Script তখন সেটাই ব্যবহার করবে।
#
# Output: data/processed/city.gpkg, data/processed/study_area.gpkg
# =====================================================================
source("scripts/00_config.R")

ADMIN3_FILE <- p_raw("hdx_admin/bgd_admin3.shp")
RURAL_UPAZILAS <- c("Dhamrai", "Dohar", "Keraniganj", "Nawabganj", "Savar")

user_file <- p_raw("city_boundary.gpkg")

if (file.exists(user_file)) {
  message("Using your own boundary: ", user_file)
  city <- st_read(user_file, quiet = TRUE)
} else {
  if (!file.exists(ADMIN3_FILE)) stop("পাওয়া যায়নি: ", ADMIN3_FILE, call. = FALSE)
  a3 <- st_read(ADMIN3_FILE, quiet = TRUE)
  dk <- a3[a3$adm2_name %in% "Dhaka", ]
  if (nrow(dk) == 0) stop("adm2_name == 'Dhaka' কোনো সারি নেই। column নাম দেখুন।", call. = FALSE)

  bad <- setdiff(RURAL_UPAZILAS, dk$adm3_name)
  if (length(bad) > 0) warning("এই নামগুলো file-এ পাওয়া যায়নি (বানান দেখুন): ",
                               paste(bad, collapse = ", "))
  city <- dk[!dk$adm3_name %in% RURAL_UPAZILAS, ]
  city <- st_sf(name = city$adm3_name, pcode = city$adm3_pcode, geometry = st_geometry(city))

  message(sprintf("\n%d admin units included:", nrow(city)))
  print(sort(city$name))
  message("Excluded (rural upazilas): ", paste(intersect(RURAL_UPAZILAS, dk$adm3_name), collapse = ", "))
}

city <- city |>
  st_make_valid() |>
  st_transform(CRS_M)

city_union <- st_sf(name = "Dhaka city", geometry = st_union(city))
study_area <- st_buffer(city_union, BUFFER_M)

# ---- যাচাই ---------------------------------------------------------
area_km2 <- as.numeric(st_area(city_union)) / 1e6
message(sprintf("\nCity area: %.1f km2  (DNCC + DSCC মোটামুটি 300 km2-এর কাছাকাছি হওয়া উচিত)",
                area_km2))
if (area_km2 < 150 || area_km2 > 450) {
  warning("Area অস্বাভাবিক লাগছে। Map দেখে নিশ্চিত হোন।")
}

bb_ll <- round(st_bbox(st_transform(study_area, CRS_LL)), 3)
message(sprintf("GEE script-এর REGION-এ এটা বসান: [%.3f, %.3f, %.3f, %.3f]",
                bb_ll["xmin"], bb_ll["ymin"], bb_ll["xmax"], bb_ll["ymax"]))

st_write(city,       p_proc("city.gpkg"),       delete_dsn = TRUE, quiet = TRUE)
st_write(study_area, p_proc("study_area.gpkg"), delete_dsn = TRUE, quiet = TRUE)

cent <- suppressWarnings(st_point_on_surface(city))
g <- ggplot() +
  geom_sf(data = study_area, fill = "grey95", colour = "grey60", linetype = 2) +
  geom_sf(data = city, fill = "#cfe3f2", colour = "grey30", linewidth = 0.2) +
  geom_sf_text(data = cent, aes(label = name), size = 1.8) +
  labs(title = sprintf("Study area: %d admin units (%.0f km2), 2 km buffer",
                       nrow(city), area_km2)) +
  theme_map()
save_map(g, "01_study_area.png", w = 8, h = 9)
