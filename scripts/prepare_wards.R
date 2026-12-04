# =====================================================================
# prepare_wards.R  —  Equity analysis-এর একক (unit) তৈরি
# ---------------------------------------------------------------------
# ধাপ ৯ (08_equity.R)-এর আগে একবার চালাবেন।
#
# ঢাকার ward polygon ওপেন data হিসেবে পাওয়া যায়নি। তাই default একক =
# Meta-র Relative Wealth Index (RWI)-এর tile (zoom 14, প্রায় 2.4 km x 2.2 km)।
# প্রতিটা tile-এর জন্য RWI একটা সম্পদের সূচক (0-এর বেশি = দেশের গড়ের চেয়ে
# সচ্ছল, কম = দরিদ্র)। প্রতিটা tile একটা একক, তাই কোনো interpolation লাগে না।
#
# আপনাকে যা করতে হবে:
#   1. HDX-এ "Relative Wealth Index" dataset (Data for Good at Meta) খুলুন।
#      Bangladesh-এর CSV নামান (নামে "bgd" বা "bangladesh" থাকবে)।
#   2. data/raw/rwi_bangladesh.csv নামে রাখুন।
#   3. চালান। Console-এ কতগুলো tile পাওয়া গেল আর RWI-এর পরিসর দেখাবে।
#      ঢাকার জন্য প্রায় 60-70টা tile আসা উচিত।
#
# অন্য বিকল্প (UNITS):
#   "rwi"       RWI tile (default)
#   "admin"     01_study_area.R-এর boundary একক (এখন শুধু DNCC আর DSCC, তাই অকেজো)
#   "ward_file" ভবিষ্যতে আসল ward polygon পেলে (WARD_FILE, ID_COL, NAME_COL দিন)
#
# Output: data/raw/wards.gpkg  (column: ward_id, ward_name)
#         data/raw/ward_attributes.csv  (rwi; "rwi" মোডে নিজেই তৈরি হয়)
#   ("wards" নাম রাখা হয়েছে যাতে 08_equity.R বদলাতে না হয়)
# =====================================================================
source("scripts/00_config.R")

UNITS     <- "rwi"
RWI_FILE  <- p_raw("rwi_bangladesh.csv")
RWI_ZOOM  <- 14
MIN_UNIT_KM2 <- 0.5     # city boundary-তে কেটে এর চেয়ে ছোট হলে tile বাদ

WARD_FILE <- NA
ID_COL    <- NA
NAME_COL  <- NA

city <- st_read(p_proc("city.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
city_union <- st_union(city)

# ---- Bing quadkey -> tile-এর সীমানা ----------------------------------
quadkey_bounds <- function(qk) {
  z <- nchar(qk); x <- 0; y <- 0
  for (i in seq_len(z)) {
    d <- as.integer(substr(qk, i, i)); m <- 2^(z - i)
    if (d %in% c(1, 3)) x <- x + m
    if (d %in% c(2, 3)) y <- y + m
  }
  n <- 2^z
  lat <- function(yy) atan(sinh(pi * (1 - 2 * yy / n))) * 180 / pi
  c(xmin = x / n * 360 - 180, xmax = (x + 1) / n * 360 - 180,
    ymin = lat(y + 1), ymax = lat(y))
}
box <- function(b) st_polygon(list(rbind(c(b["xmin"], b["ymin"]), c(b["xmax"], b["ymin"]),
                                         c(b["xmax"], b["ymax"]), c(b["xmin"], b["ymax"]),
                                         c(b["xmin"], b["ymin"]))))

if (UNITS == "rwi") {
  if (!file.exists(RWI_FILE)) stop("RWI file নেই: ", RWI_FILE, call. = FALSE)
  r <- read_csv(RWI_FILE, show_col_types = FALSE, col_types = cols(.default = "c"))
  names(r) <- tolower(names(r))
  need <- c("latitude", "longitude", "rwi")
  if (!all(need %in% names(r))) stop("RWI CSV-তে এই column লাগবে: ", paste(need, collapse = ", "),
                                    ". পাওয়া গেছে: ", paste(names(r), collapse = ", "), call. = FALSE)
  r$latitude <- as.numeric(r$latitude); r$longitude <- as.numeric(r$longitude)
  r$rwi <- as.numeric(r$rwi)
  r$error <- if ("error" %in% names(r)) as.numeric(r$error) else NA

  # আগে ঢাকার আশেপাশের সারিগুলো রাখি (পুরো দেশের file বড়)
  bb <- st_bbox(st_transform(st_buffer(city_union, 3000), CRS_LL))
  r <- r[r$longitude > bb["xmin"] & r$longitude < bb["xmax"] &
         r$latitude > bb["ymin"] & r$latitude < bb["ymax"], ]
  if (nrow(r) == 0) stop("ঢাকার এলাকায় কোনো RWI সারি নেই। ঠিক দেশের file নিয়েছেন কি?", call. = FALSE)

  if ("quadkey" %in% names(r)) {
    qk <- gsub("\\D", "", r$quadkey)
    qk <- ifelse(nchar(qk) < RWI_ZOOM, formatC(qk, width = RWI_ZOOM, flag = "0"), qk)
    geoms <- lapply(qk, function(q) box(quadkey_bounds(q)))
  } else {
    # [সংশোধন, Nov 2026] আগে tile-এর কেন্দ্র থেকে আনুমানিক মাপের বর্গ বানানো
    # হতো। পাশাপাশি দুই tile-এর সীমানা তখন হুবহু মিলত না (সরু ফাঁক থাকত),
    # তাই 08-এর queen contiguity-তে গড়ে মাত্র 1.7টা প্রতিবেশী আসত।
    # এখন কেন্দ্রের lon/lat থেকে আসল zoom-14 tile (x, y) বের করে তার সঠিক
    # সীমানা নেওয়া হয়; পাশের tile-এর সাথে সীমানা হুবহু মেলে।
    nz <- 2^RWI_ZOOM
    lat_r <- r$latitude * pi / 180
    tx <- floor((r$longitude + 180) / 360 * nz)
    ty <- floor((1 - log(tan(lat_r) + 1 / cos(lat_r)) / pi) / 2 * nz)
    if (anyDuplicated(paste(tx, ty))) warning("একাধিক RWI সারি একই tile-এ পড়েছে। RWI file দেখুন।")
    tile_lat <- function(yy) atan(sinh(pi * (1 - 2 * yy / nz))) * 180 / pi
    geoms <- lapply(seq_len(nrow(r)), function(i)
      box(c(xmin = tx[i] / nz * 360 - 180, xmax = (tx[i] + 1) / nz * 360 - 180,
            ymin = tile_lat(ty[i] + 1), ymax = tile_lat(ty[i]))))
    qk <- sprintf("t%05d", seq_len(nrow(r)))
  }
  tiles <- st_sf(ward_id = qk, ward_name = paste("RWI tile", qk),
                 rwi = r$rwi, rwi_error = r$error,
                 geometry = st_sfc(geoms, crs = CRS_LL)) |> st_transform(CRS_M)

  # city boundary দিয়ে কাটা; একই tile-এর টুকরোগুলো জোড়া
  inter <- suppressWarnings(st_intersection(tiles, st_sf(geometry = city_union)))
  inter <- inter[!st_is_empty(inter), ]
  inter <- suppressWarnings(st_collection_extract(inter, "POLYGON"))
  units <- inter |>
    dplyr::group_by(ward_id) |>
    dplyr::summarise(ward_name = dplyr::first(ward_name), rwi = dplyr::first(rwi),
                     rwi_error = dplyr::first(rwi_error), .groups = "drop")
  units$area_km2 <- as.numeric(st_area(units)) / 1e6
  small <- units$area_km2 < MIN_UNIT_KM2
  if (any(small)) message(sprintf("%d টা ছোট টুকরো (< %.1f km2, সীমানায় কাটা) বাদ দেওয়া হলো।", sum(small), MIN_UNIT_KM2))
  units <- units[!small, ]

  message(sprintf("RWI tiles inside the city: %d (median area %.1f km2)", nrow(units), median(units$area_km2)))
  message(sprintf("RWI range: %.2f to %.2f (0 = national average)", min(units$rwi, na.rm = TRUE), max(units$rwi, na.rm = TRUE)))

  # 08_equity.R-এর জন্য attribute file নিজেই বানাই
  attrs <- data.frame(ward_id = units$ward_id, rwi = units$rwi, rwi_error = units$rwi_error)
  write_csv(attrs, p_raw("ward_attributes.csv"))
  units <- units[, c("ward_id", "ward_name")]
  unit_label <- "RWI tiles"

} else if (UNITS == "admin") {
  units <- st_sf(ward_id = as.character(city$pcode %||% city$name),
                 ward_name = as.character(city$name), geometry = st_geometry(city))
  unit_label <- "admin units"

} else {
  adm <- st_read(WARD_FILE, quiet = TRUE)
  cu <- st_transform(city_union, st_crs(adm))
  inside <- lengths(st_intersects(suppressWarnings(st_point_on_surface(adm)), cu)) > 0
  adm <- adm[inside, ]
  if (is.na(ID_COL) || is.na(NAME_COL)) {
    message("Column গুলো:"); print(names(adm)); print(head(st_drop_geometry(adm)))
    stop("উপরের তালিকা দেখে ID_COL আর NAME_COL বসিয়ে আবার চালান।", call. = FALSE)
  }
  units <- st_sf(ward_id = as.character(adm[[ID_COL]]),
                 ward_name = as.character(adm[[NAME_COL]]), geometry = st_geometry(adm))
  unit_label <- "wards"
}

units <- st_make_valid(units) |> st_transform(CRS_M)
st_write(units, p_raw("wards.gpkg"), delete_dsn = TRUE, quiet = TRUE)
message(sprintf("%d %s saved: %s", nrow(units), unit_label, p_raw("wards.gpkg")))

g <- ggplot() +
  geom_sf(data = city, fill = NA, colour = "firebrick", linewidth = 0.6) +
  geom_sf(data = units, fill = "grey95", colour = "grey40", linewidth = 0.2) +
  labs(title = sprintf("%d %s used for the equity analysis", nrow(units), unit_label)) +
  theme_map()
if (UNITS == "rwi") {
  u2 <- merge(units, read_csv(p_raw("ward_attributes.csv"), show_col_types = FALSE,
                              col_types = cols(ward_id = "c")), by = "ward_id")
  g <- ggplot() +
    geom_sf(data = u2, aes(fill = rwi), colour = "white", linewidth = 0.2) +
    geom_sf(data = city, fill = NA, colour = "grey30", linewidth = 0.4) +
    scale_fill_distiller(palette = "RdYlBu", direction = 1, name = "RWI\n(+ = wealthier)") +
    labs(title = sprintf("Relative Wealth Index, %d tiles", nrow(units))) +
    theme_map()
}
save_map(g, "00_units_check.png")
