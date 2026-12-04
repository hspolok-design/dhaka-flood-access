# =====================================================================
# 00_config.R  —  সব setting এক জায়গায়
# ---------------------------------------------------------------------
# প্রতিটা script-এর শুরুতে এটা source() করা হয়। নিজে আলাদা করে চালাতে হবে না।
# কিছু বদলাতে চাইলে (speed, buffer, threshold) শুধু এই ফাইলেই বদলাবেন।
#
# আপনাকে যা করতে হবে:
#   1. RStudio-তে File > New Project > New Directory দিয়ে একটা project খুলুন
#      (যেমন "dhaka_flood_access")। এই scripts/ folder-টা তার ভেতরে রাখুন।
#   2. প্রথমবার এই ফাইলটা একবার চালান (Source)। দরকারি package install হবে।
# =====================================================================

# ---- 1. Package --------------------------------------------------------
pkgs <- c(
  "sf", "terra", "exactextractr",          # vector ও raster
  "igraph",                                # routing
  "dplyr", "tidyr", "readr", "ggplot2",    # data ও plot
  "spdep", "spatialreg"                    # spatial regression
)
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages(
  invisible(lapply(pkgs, library, character.only = TRUE))
)
sf_use_s2(FALSE)          # planar geometry; UTM-এ কাজ করছি তাই দরকার নেই

# ---- 2. Folder ---------------------------------------------------------
# RStudio Project খোলা থাকলে working directory = project folder
DIR_RAW  <- "data/raw"          # আপনি যা download করবেন, এখানে রাখবেন
DIR_PROC <- "data/processed"    # script যা বানাবে
DIR_MAP  <- "outputs/maps"
DIR_TAB  <- "outputs/tables"
for (d in c(DIR_RAW, DIR_PROC, DIR_MAP, DIR_TAB)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
p_raw  <- function(f) file.path(DIR_RAW, f)
p_proc <- function(f) file.path(DIR_PROC, f)
p_map  <- function(f) file.path(DIR_MAP, f)
p_tab  <- function(f) file.path(DIR_TAB, f)

# ---- 3. Coordinate system ---------------------------------------------
CRS_LL <- 4326    # WGS84 lon/lat  (OSM, WorldPop, routing)
CRS_M  <- 32646   # UTM zone 46N, মিটারে  (buffer, hexagon, দূরত্ব)

# ---- 4. Study area -----------------------------------------------------
BUFFER_M <- 2000  # city boundary-র চারপাশে buffer (মিটার)
HEX_M    <- 250   # hexagon-এর আকার (পাশাপাশি দুই কেন্দ্রের দূরত্ব, মিটার)
MAX_SNAP_M <- 500 # hexagon কেন্দ্র থেকে নিকটতম রাস্তা এর চেয়ে দূরে হলে বাদ

# Census 2022 (BBS) population, WorldPop-কে এই মোটে মেলানো হয় (04-এ)।
# নামগুলো city.gpkg-এর name-এর সাথে হুবহু মিলতে হবে। Scaling না চাইলে NULL দিন।
# Source: BBS via Prothom Alo, "Over 10.2m people live in Dhaka city"
CENSUS_POP <- c(`Dhaka North City Corporation` = 5979537,
                `Dhaka South City Corporation` = 4299345)

# [সংশোধন, Nov 2026] সীমানার ওপরে পড়া hexagon পুরোটাই রাখা হয়, তাই
# hexagon-এর মোট population Census-এর মোটের চেয়ে প্রায় 1% বেশি আসে
# (10.39 M বনাম 10.28 M)। 04 এখন এই পার্থক্য 04_population_check.csv-এ লেখে।
#   FALSE = আগের মতো (paper-এর বর্তমান সংখ্যা এটা দিয়েই)
#   TRUE  = population শুধু city সীমানার ভেতরের অংশ থেকে নেওয়া হয়, মোট
#           ঠিক Census-এর সমান হয়। TRUE করলে 04 থেকে 10 আবার চালাতে হবে
#           আর paper-এর সব সংখ্যা সামান্য (~1%) বদলাবে।
CLIP_POP_TO_CITY <- TRUE   # [Revision, Nov 2026] reviewer comment: মোট এখন ঠিক Census-এর সমান

# ---- 5. Road speed (km/h) ---------------------------------------------
# এগুলো ধরে নেওয়া (assumed) congested speed। Paper-এ লিখবেন যে এগুলো
# assumption, আর 10_sensitivity.R দিয়ে low/high পরীক্ষা করবেন।
# Dhaka-র traffic speed নিয়ে প্রকাশিত কোনো study পেলে সেটা cite করে
# এই সংখ্যাগুলো সেই অনুযায়ী বদলান।
SPEED_KMH <- c(
  motorway = 40, motorway_link = 30,
  trunk = 25,    trunk_link = 20,
  primary = 20,  primary_link = 18,
  secondary = 18, secondary_link = 15,
  tertiary = 15, tertiary_link = 12,
  unclassified = 12, residential = 12,
  living_street = 8, service = 8, road = 10
)
# Sensitivity-র জন্য গুণক: low = ভিড়ের সময়, high = রাত বা ambulance
SPEED_FACTOR <- c(low = 0.6, mid = 1.0, high = 1.5)

# ---- 6. Accessibility threshold ---------------------------------------
TIME_THRESHOLDS_MIN <- c(15, 30, 45)

# ---- 7. Flood scenario setting ----------------------------------------
# S1: GEE থেকে আসা Sentinel-1 flood mask-এর ফাইলের নাম
S1_MASK_FILE <- p_raw("s1_flood_mask.tif")
# S2: FABDEM-এর সবচেয়ে নিচু কত শতাংশ এলাকা ডুবে ধরা হবে
S2_LOW_PERCENTILE <- 0.15
# S2: আশেপাশের চেয়ে কত মিটার নিচু হলে "depression" ধরা হবে
S2_TPI_DEPTH_M   <- 1.0
S2_TPI_WINDOW_M  <- 300
# [নতুন, Nov 2026] TPI threshold sensitivity-র জন্য বিকল্প মান (মিটার)।
# NA = TPI rule বাদ। মূল মান S2_TPI_DEPTH_M (1.0) আলাদা করে লাগবে না।
S2_TPI_TEST_M    <- c(NA, 0.5, 1.5, 2.0)

# সেতু আর culvert-এ ভুল "ডোবা" বাদ দেওয়া (06-এ)। নদী/খাল পার হওয়ার
# জায়গা থেকে কত মিটারের মধ্যের রাস্তা শুকনো ধরা হবে।
FIX_CROSSINGS <- TRUE
CROSSING_BUFFER_M <- 60
# কোন ধরনের পানিপথ পার হওয়া ধরা হবে। "drain" আর "ditch" যোগ করলে ছোট
# নালার ওপরের culvert-ও ধরা পড়বে, কিন্তু ঢাকায় নালা সব জায়গায়, তাই আসল
# জলাবদ্ধতাও বাদ পড়ে যেতে পারে। 06_bridge_culvert_reset.csv দেখে ঠিক করুন।
CROSSING_TYPES <- c("river", "canal", "stream")

# হাতে যাচাই করা রাস্তা (Google Maps, Street View, স্থানীয় জ্ঞান):
# এখানে যে OSM way_id থাকবে, সেগুলো সব scenario-তে শুকনো ধরা হবে।
# প্রতিটার পাশে কারণ লিখে রাখুন; paper-এর supplementary-তে তালিকা দেবেন।
FORCE_DRY_WAYS <- c(
  "247213748"   # Jahurul Islam Avenue: culvert, বাস্তবে ডোবে না (user verified, Nov 2026)
)

# S3: সংবাদে রিপোর্ট করা জলাবদ্ধ জায়গা (hotspot) থেকে S3_RADIUS_M মিটারের
# মধ্যের রাস্তা ডোবা ধরা হয়। S3_RADII_M-এর বাকি মানগুলো sensitivity-র জন্য।
HOTSPOT_FILE <- p_raw("hotspots.csv")
S3_RADIUS_M  <- 200
S3_RADII_M   <- c(100, 200, 300)

# Robustness: রাস্তা বন্ধ না করে শুধু ধীর করলে (0.25 = স্বাভাবিকের 25% speed)
SLOW_FACTOR <- 0.25

# ---- 7b. Equity --------------------------------------------------------
# Ward boundary: data/raw/wards.gpkg  (column: ward_id)
# Ward attribute: data/raw/ward_attributes.csv  (column: ward_id + নিচের variable)
WARD_VARS <- c("rwi", "pop_density_k", "dist_center_km")   # rwi = Relative Wealth Index (prepare_wards.R)
# "কেন্দ্র" ধরা হয়েছে Zero Point / Gulistan এলাকা (lon, lat)। দরকার হলে বদলান।
CENTER_LONLAT <- c(90.4106, 23.7276)
# [সংশোধন, Nov 2026] Spatial weights: দুই এককের সীমানার মাঝে এর চেয়ে কম
# (মিটার) ফাঁক থাকলেও প্রতিবেশী ধরা হয় (সীমানার ছোটখাটো অমিল ঢাকতে)।
NB_SNAP_M <- 10

# ---- 8. Critical link ---------------------------------------------------
RANK_BY <- "auto"          # "auto", "ph" (population-hours) বা "reconnect" (cut-off মানুষ)
N_CANDIDATE_LINKS <- Inf  # [Revision 2, Dec 2026] সব flooded OSM way পরীক্ষা হয় (আগে dry-flow অনুযায়ী প্রথম 200)।
                          # S2-তে ~5,400 way, প্রতিটা <1 সেকেন্ড; প্রথমবার 1-2 ঘণ্টা লাগতে পারে, পরে cache থেকে আসে।

# ---- 8b. [Revision, Nov 2026] Reviewer-এর জন্য বাড়তি পরীক্ষা (13_revision_analyses.R) ----
SLOW_TEST        <- c(0.10, 0.50)  # 25% ছাড়া অন্য residual speed
CROSSING_TEST_M  <- c(0, 30)       # 0 = শুধু bridge tag আর যাচাই করা culvert; 30 = ছোট radius
N_CANDIDATE_EXTRA <- 200           # 201-400 নম্বর candidate-ও পরীক্ষা (ranking টেকে কি না)
SAMPLE_STEP_M    <- 30             # রাস্তা বরাবর কত মিটার পরপর উচ্চতা দেখা হবে (midpoint check)
EDGE_TILE_KM2    <- 2.5            # এর চেয়ে ছোট (শহরের ভেতরে <50%) RWI tile বাদ দিয়ে sensitivity
N_BOOT           <- 1000           # validation ratio-র bootstrap

# ---- 8c. [Revision 2, Dec 2026] দ্বিতীয় reviewer-এর জন্য (09 আর 16_revision2.R) ----
ALT_RADII_M    <- c(250, 500)   # cut-off hexagon-এর বিকল্প access node খোঁজার radius
ALT_RANK_M     <- 250           # critical-link ranking-এ বিকল্প-node নিয়মের radius
WIDE_BUFFER_M  <- 5000          # চওড়া routing buffer (মূল 2 km-এর বদলে) পরীক্ষা
GATE_RADII_M   <- c(100, 200)   # বড় hospital campus: এই দূরত্বের সব node-কে gate ধরা
EVENT_GAP_DAYS <- 4             # hotspot report-গুলো এর চেয়ে কম দিনের ব্যবধানে হলে একই event
BLOCK_M        <- 2000          # validation-এ spatial block bootstrap-এর block মাপ
S1_SENS_FILES  <- c(lenient = p_raw("s1_flood_mask_lenient.tif"), strict = p_raw("s1_flood_mask_strict.tif"))

# ---- 9. ছোট helper function -------------------------------------------
# [সংশোধন, Nov 2026] Journal-এর জন্য map-এর ওপরের title/subtitle বাদ দিতে
# PUB_MAPS <- TRUE করুন। Caption-এ বর্ণনা থাকবে, ছবির ভেতরে নয়।
PUB_MAPS <- FALSE
save_map <- function(plot, file, w = 7, h = 7) {
  if (isTRUE(PUB_MAPS)) plot <- plot + labs(title = NULL, subtitle = NULL)
  ggsave(p_map(file), plot, width = w, height = h, dpi = 300, bg = "white")
  message("Map saved: ", p_map(file))
}
# Legend-এ scenario-র পড়ার মতো নাম (Lorenz curve ইত্যাদিতে)
SCEN_LABELS <- c(S0 = "S0 (dry)", S1 = "S1 closed", S1_slow = "S1 slowed",
                 S2 = "S2 closed", S2_slow = "S2 slowed",
                 S3 = "S3 closed", S3_slow = "S3 slowed")
theme_map <- function() {
  theme_minimal(base_size = 10) +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          panel.grid = element_blank(), legend.position = "right")
}
# osmdata শুধু 01 আর 02-তে লাগে, তাই সেখানে load হয়
need_osmdata <- function() {
  if (!requireNamespace("osmdata", quietly = TRUE))
    install.packages("osmdata", repos = "https://cloud.r-project.org")
  library(osmdata)
}

source("scripts/00_functions.R")
message("Config loaded.")
