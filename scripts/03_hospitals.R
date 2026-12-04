# =====================================================================
# 03_hospitals.R  —  Hospital data পরিষ্কার করা ও emergency tag
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে (দুই ধাপে):
#
# ধাপ ক) প্রথমবার চালানোর আগে
#   1. HDX-এ "Bangladesh Health Facilities (OpenStreetMap Export)" খুঁজুন।
#   2. points আর polygons, দুটোরই GeoJSON (বা shapefile) zip নামান।
#   3. Unzip করে সব ফাইল data/raw/hotosm/ folder-এ রাখুন।
#   4. Script চালান। এটা outputs/tables/hospitals_for_review.csv বানাবে।
#
# ধাপ খ) হাতে যাচাই (সবচেয়ে গুরুত্বপূর্ণ, ২-৪ দিন লাগতে পারে)
#   1. hospitals_for_review.csv Excel-এ খুলুন।
#   2. প্রতিটা সারিতে:
#        keep      = yes / no   (বন্ধ, ভুল, ডুপ্লিকেট হলে no)
#        emergency = yes / no   (24 ঘণ্টা emergency বিভাগ আছে কি না)
#        source_note = কোথা থেকে যাচাই করলেন (DGHS registry, website...)
#   3. OSM-এ নেই এমন বড় hospital থাকলে নতুন সারি যোগ করুন
#      (id খালি রাখুন, name, type = hospital, lon, lat দিন)।
#   4. ফাইলটা data/raw/hospitals_reviewed.csv নামে save করুন।
#   5. Script আবার চালান। এবার reviewed ফাইল থেকে final data বানাবে।
#
# Output: data/processed/hospitals.gpkg
# =====================================================================
source("scripts/00_config.R")

study_area <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
reviewed_file <- p_raw("hospitals_reviewed.csv")

if (!file.exists(reviewed_file)) {
  # ---------------- ধাপ ক: OSM থেকে প্রথম তালিকা -----------------
  files <- list.files(p_raw("hotosm"), pattern = "\\.(geojson|shp|gpkg)$",
                      full.names = TRUE, recursive = TRUE)
  if (length(files) == 0) stop("data/raw/hotosm/ folder-এ HDX-এর ফাইল রাখুন।")

  get_col <- function(d, col) if (col %in% names(d)) as.character(d[[col]]) else rep(NA_character_, nrow(d))
  read_one <- function(f) {
    d <- st_read(f, quiet = TRUE)
    d <- st_transform(d, CRS_M)
    d <- suppressWarnings(st_point_on_surface(st_zm(d)))   # polygon হলে ভেতরের একটা বিন্দু
    st_sf(osm_id = get_col(d, "osm_id"),
          name = get_col(d, "name"),
          amenity = get_col(d, "amenity"),
          healthcare = get_col(d, "healthcare"),
          emergency_osm = get_col(d, "emergency"),
          beds = get_col(d, "beds"),
          geometry = st_geometry(d))
  }
  h <- do.call(rbind, lapply(files, read_one))

  h$type <- ifelse(h$amenity %in% "hospital" | h$healthcare %in% "hospital", "hospital",
             ifelse(h$amenity %in% "clinic" | h$healthcare %in% "clinic", "clinic", NA))
  h <- h[!is.na(h$type), ]
  h <- h[lengths(st_intersects(h, study_area)) > 0, ]

  # ডুপ্লিকেট: একই জিনিস point আর polygon দুইভাবে থাকতে পারে।
  # 50 মিটারের মধ্যে একই নাম (বা নাম নেই) হলে একটা রাখি।
  near <- st_is_within_distance(h, h, dist = 50)
  drop <- rep(FALSE, nrow(h))
  for (i in seq_len(nrow(h))) {
    if (drop[i]) next
    j <- setdiff(near[[i]], i)
    j <- j[j > i & (is.na(h$name[j]) | is.na(h$name[i]) | h$name[j] == h$name[i])]
    drop[j] <- TRUE
  }
  h <- h[!drop, ]

  ll <- st_coordinates(st_transform(h, CRS_LL))
  review <- data.frame(
    id = seq_len(nrow(h)), osm_id = h$osm_id, name = h$name, type = h$type,
    lon = round(ll[, 1], 6), lat = round(ll[, 2], 6),
    beds_osm = h$beds, emergency_osm = h$emergency_osm,
    keep = "yes", emergency = "", source_note = ""
  )
  review <- review[order(review$type, review$name), ]
  write_excel_csv(review, p_tab("hospitals_for_review.csv"), na = "")
  message(sprintf("%d hospitals, %d clinics found.",
                  sum(review$type == "hospital"), sum(review$type == "clinic")))
  message("এখন outputs/tables/hospitals_for_review.csv যাচাই করে ",
          "data/raw/hospitals_reviewed.csv নামে save করুন, তারপর আবার চালান।")

} else {
  # ---------------- ধাপ খ: যাচাই করা তালিকা থেকে final -----------
  r <- read_csv(reviewed_file, show_col_types = FALSE)
  r <- r[tolower(r$keep) %in% c("yes", "y", "1"), ]
  r$emergency <- tolower(r$emergency) %in% c("yes", "y", "1")
  r$id <- seq_len(nrow(r))
  h <- st_as_sf(r, coords = c("lon", "lat"), crs = CRS_LL) |> st_transform(CRS_M)
  st_write(h, p_proc("hospitals.gpkg"), delete_dsn = TRUE, quiet = TRUE)

  message(sprintf("Final: %d hospitals, %d clinics; %d with emergency.",
                  sum(h$type == "hospital"), sum(h$type == "clinic"), sum(h$emergency)))

  city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
  # [সংশোধন, Nov 2026] Legend-এর নাম একই ধাঁচে (আগে: clinic / Emergency / hospital)
  h$cls <- factor(ifelse(h$type == "hospital" & h$emergency, "Hospital, 24-h emergency",
                  ifelse(h$type == "hospital", "Hospital, other", "Clinic (sensitivity only)")),
                  levels = c("Hospital, 24-h emergency", "Hospital, other", "Clinic (sensitivity only)"))
  g <- ggplot() +
    geom_sf(data = city, fill = "grey95", colour = "grey60") +
    geom_sf(data = h, aes(colour = cls), size = 1) +
    scale_colour_manual(values = c(`Hospital, 24-h emergency` = "firebrick",
                                   `Hospital, other` = "steelblue",
                                   `Clinic (sensitivity only)` = "grey50")) +
    labs(title = "Hospitals used in the study", colour = NULL) +
    theme_map()
  save_map(g, "03_hospitals.png")
}
