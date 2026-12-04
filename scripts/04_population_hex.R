# =====================================================================
# 04_population_hex.R  —  250 m hexagon grid আর WorldPop population
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে:
#   1. WorldPop (hub.worldpop.org) থেকে Bangladesh-এর 100 m population
#      count raster নামান। সাম্প্রতিক বছর নিন (Census 2022-এর কাছাকাছি)।
#      "constrained" version থাকলে সেটা নিন (শুধু building আছে এমন জায়গায়
#      মানুষ বসায়, শহরে বেশি নির্ভুল)।
#   2. ফাইলটা data/raw/worldpop.tif নামে রাখুন।
#   3. Script চালান।
#   4. Console-এ মোট population দেখুন। DNCC + DSCC মিলিয়ে কয়েক মিলিয়ন
#      (Census 2022-এর city corporation সংখ্যার কাছাকাছি) হওয়া উচিত।
#      Paper-এ এই তুলনাটা লিখবেন।
#
# Output: data/processed/hex.gpkg
# =====================================================================
source("scripts/00_config.R")

WORLDPOP_FILE <- p_raw("worldpop.tif")
city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
city_union <- st_union(city)

# ---- Hexagon grid (শুধু city-র ভেতরে; এগুলোই origin) -------------
hex <- st_make_grid(city_union, cellsize = HEX_M, square = FALSE)
hex <- st_sf(hex_id = seq_along(hex), geometry = hex)
hex <- hex[lengths(st_intersects(hex, city_union)) > 0, ]
hex$hex_id <- seq_len(nrow(hex))
message("Hexagons: ", nrow(hex))

# কোন hexagon কোন city corporation-এ
cent <- suppressWarnings(st_centroid(hex))
hex$city <- city$name[as.integer(sapply(st_intersects(cent, city), function(x) x[1]))]

# ---- Population ---------------------------------------------------
wp <- rast(WORLDPOP_FILE)
hex$pop <- exact_extract(wp, st_transform(hex, crs(wp)), "sum", progress = FALSE)
hex$pop[is.na(hex$pop)] <- 0
# যে hexagon-এর কেন্দ্র কোনো city corporation-এ পড়ে না (সীমানার একদম বাইরে)
hex$edge_outside <- is.na(hex$city)

# [সংশোধন, Nov 2026] CLIP_POP_TO_CITY = TRUE হলে hexagon-এর শুধু city-র
# ভেতরের অংশের population নেওয়া হয়, আর প্রতিটা অংশ তার নিজের city
# corporation-এ গোনা হয়। তখন scaling-এর পর মোট ঠিক Census-এর সমান।
if (exists("CLIP_POP_TO_CITY") && isTRUE(CLIP_POP_TO_CITY)) {
  pieces <- suppressWarnings(st_intersection(hex[, "hex_id"], city[, "name"]))
  # [Revision] সীমানা ছোঁয়া জায়গায় line/point টুকরো আসে; শুধু polygon রাখা হয়
  pieces <- pieces[st_geometry_type(pieces) %in% c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION"), ]
  pieces <- suppressWarnings(st_collection_extract(pieces, "POLYGON"))
  pieces$pop <- exact_extract(wp, st_transform(pieces, crs(wp)), "sum", progress = FALSE)
  pieces$pop[is.na(pieces$pop)] <- 0
  # hexagon-এর city = যে corporation-এ তার population বেশি
  pd <- st_drop_geometry(pieces)
  pd <- pd[order(pd$hex_id, -pd$pop), ]
  main_city <- pd$name[!duplicated(pd$hex_id)]
  names(main_city) <- pd$hex_id[!duplicated(pd$hex_id)]
  hex$city <- unname(main_city[as.character(hex$hex_id)])
  hex$pop  <- as.numeric(tapply(pd$pop, pd$hex_id, sum)[as.character(hex$hex_id)])
  hex$pop[is.na(hex$pop)] <- 0
  message("CLIP_POP_TO_CITY = TRUE: population taken only from inside the city boundary.")
}

message(sprintf("WorldPop total in hexagons: %s", format(round(sum(hex$pop)), big.mark = ",")))
print(round(tapply(hex$pop, hex$city, sum)))

# ---- Census 2022-এর মোট সংখ্যায় মেলানো (scaling) --------------------
# WorldPop ঘন শহরে মানুষ কম গোনে। তাই প্রতিটা city corporation-এর
# hexagon-এর population একই অনুপাতে বাড়িয়ে Census 2022-এর মোটের সমান করা
# হয়। কোথায় মানুষ বেশি-কম, সেই বণ্টন WorldPop-এরই থাকে।
# মূল WorldPop সংখ্যা pop_wp column-এ রাখা থাকে।
hex$pop_wp <- hex$pop
if (exists("CENSUS_POP") && !is.null(CENSUS_POP)) {
  f <- CENSUS_POP / tapply(hex$pop_wp, hex$city, sum)[names(CENSUS_POP)]
  if (any(is.na(f))) stop("CENSUS_POP-এর নাম hex$city-র সাথে মেলেনি: ",
                          paste(names(CENSUS_POP)[is.na(f)], collapse = ", "), call. = FALSE)
  overall <- sum(CENSUS_POP) / sum(hex$pop_wp[hex$city %in% names(CENSUS_POP)])
  k <- ifelse(hex$city %in% names(f), f[hex$city], overall)
  hex$pop <- hex$pop_wp * k
  message("\nScaling factor (Census 2022 / WorldPop):")
  print(round(f, 3))
  message(sprintf("Total population after scaling: %s", format(round(sum(hex$pop)), big.mark = ",")))

  # ---- [সংশোধন, Nov 2026] Census-এর সাথে তুলনা, paper-এর জন্য ----------
  chk <- data.frame(
    unit = c(names(CENSUS_POP), "Edge hexagons (centre outside both corporations)", "Total"),
    census_2022 = c(CENSUS_POP, NA, sum(CENSUS_POP)),
    worldpop_raw = c(tapply(hex$pop_wp, hex$city, sum)[names(CENSUS_POP)],
                     sum(hex$pop_wp[is.na(hex$city)]), sum(hex$pop_wp)),
    scaling_factor = c(f, overall, NA),
    population_modelled = c(tapply(hex$pop, hex$city, sum)[names(CENSUS_POP)],
                            sum(hex$pop[is.na(hex$city)]), sum(hex$pop)),
    hexagons = c(as.numeric(table(hex$city)[names(CENSUS_POP)]), sum(is.na(hex$city)), nrow(hex))
  )
  chk[, 2:5] <- round(chk[, 2:5], 3)
  print(chk, row.names = FALSE)
  write_csv(chk, p_tab("04_population_check.csv"))
  message("Census তুলনা: ", p_tab("04_population_check.csv"),
          "  (05-এ রাস্তা ছাড়া hexagon বাদ গেলে 'Population analysed' আরও একটু কমে)")
}

st_write(hex, p_proc("hex.gpkg"), delete_dsn = TRUE, quiet = TRUE)

g <- ggplot(hex) +
  geom_sf(aes(fill = pop), colour = NA) +
  scale_fill_viridis_c(trans = "sqrt", name = "Population\nper hexagon") +
  labs(title = "WorldPop population, 250 m hexagons") +
  theme_map()
save_map(g, "04_population.png")
