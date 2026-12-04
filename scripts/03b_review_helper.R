# =====================================================================
# 03b_review_helper.R  —  Hospital তালিকা যাচাই সহজ করার সাহায্যকারী
# ---------------------------------------------------------------------
# 03_hospitals.R প্রথমবার চালানোর পর এটা চালান। এটা কোনো সিদ্ধান্ত
# নিজে নেয় না; শুধু পরামর্শ দেয়। keep আর emergency আপনিই পূরণ করবেন।
#
# যা যোগ করে (নতুন column):
#   check_order       কোন সারি আগে দেখবেন (1 = আগে)
#   map               click করলে Google Maps-এ সেই জায়গা খোলে
#   flag_unnamed      নাম নেই
#   flag_name         নামে এমন শব্দ যা hospital না-ও হতে পারে
#                     (diagnostic, pharmacy, chamber, dental ...)
#   dup_group         একই নম্বর = সম্ভাব্য duplicate (100 m-এর মধ্যে, বা
#                     1 km-এর মধ্যে একই নাম)। একটা রেখে বাকিগুলো keep = no
#   emergency_suggest "likely" = নাম বা OSM tag দেখে emergency থাকার সম্ভাবনা।
#                     এটা শুধু পরামর্শ, Google Maps/website দেখে নিশ্চিত হন
#
# Output: outputs/tables/hospitals_review_helper.csv
#   Excel-এ খুলুন, keep আর emergency পূরণ করুন, তারপর
#   File > Save As > "CSV UTF-8 (Comma delimited)" দিয়ে
#   data/raw/hospitals_reviewed.csv নামে save করুন।
#   (বাড়তি column থাকলে সমস্যা নেই, 03_hospitals.R সেগুলো উপেক্ষা করে।)
# =====================================================================
source("scripts/00_config.R")

r <- read_csv(p_tab("hospitals_for_review.csv"), show_col_types = FALSE,
              col_types = cols(.default = "c"))
r$lon <- as.numeric(r$lon); r$lat <- as.numeric(r$lat)
pts <- st_as_sf(r, coords = c("lon", "lat"), crs = CRS_LL, remove = FALSE) |> st_transform(CRS_M)

nm <- tolower(ifelse(is.na(r$name), "", r$name))
norm <- trimws(gsub("\\s+", " ", gsub("[^a-z0-9ঀ-৿ ]", " ",
          gsub("hospital|ltd|limited|pvt|private|\\(.*?\\)", "", nm))))

# ---- নাম নেই / সন্দেহজনক নাম ----------------------------------------
r$flag_unnamed <- ifelse(nm == "", "yes", "")
bad_words <- "diagnostic|pharma|drug|chamber|dental|dentist|lab\\b|laboratory|imaging|consultation|optic|physiotherapy|homeo|herbal|ডায়াগনস্টিক|ফার্মেসী|ফার্মেসি"
r$flag_name <- ifelse(grepl(bad_words, nm), "check", "")

# ---- সম্ভাব্য duplicate ----------------------------------------------
near <- st_is_within_distance(pts, pts, dist = 100)
same_name <- st_is_within_distance(pts, pts, dist = 1000)
edges <- do.call(rbind, lapply(seq_len(nrow(r)), function(i) {
  j <- near[[i]]
  k <- same_name[[i]]; k <- k[norm[k] == norm[i] & norm[i] != ""]
  j <- setdiff(union(j, k), i); j <- j[j > i]
  if (length(j)) cbind(i, j) else NULL
}))
r$dup_group <- ""
if (!is.null(edges)) {
  g <- igraph::graph_from_edgelist(edges, directed = FALSE)
  g <- igraph::add_vertices(g, max(0, nrow(r) - igraph::vcount(g)))
  comp <- igraph::components(g)
  big <- which(comp$csize > 1)
  memb <- comp$membership
  r$dup_group <- ifelse(memb %in% big, as.character(match(memb, big)), "")
}

# ---- Emergency-র সম্ভাবনা ---------------------------------------------
likely <- paste(c(
  "medical college", "medical university", "institute", "general hospital",
  "specialized", "specialised", "combined military", "\\bcmh\\b", "police hospital",
  "\\b(250|500|1000)\\s*bed", "sadar", "national", "trauma", "burn",
  "\\bbsmmu\\b", "\\bbirdem\\b", "kurmitola", "mugda", "suhrawardy", "mitford",
  "salimullah", "evercare", "square", "united", "labaid", "popular", "ibn sina",
  "apollo", "holy family", "anwer khan", "enam", "ad-din", "shishu", "children",
  "মেডিকেল কলেজ", "ইনস্টিটিউট", "জেনারেল হাসপাতাল"
), collapse = "|")
r$emergency_suggest <- ifelse(grepl(likely, nm) | tolower(r$emergency_osm) %in% "yes", "likely", "")

# ---- Google Maps link (Excel-এ click করা যায়) -------------------------
r$map <- sprintf('=HYPERLINK("https://www.google.com/maps/search/?api=1&query=%.6f,%.6f","open map")',
                 r$lat, r$lon)

# ---- কোন সারি আগে দেখবেন --------------------------------------------
# 1 = emergency-র সম্ভাবনা, 2 = duplicate, 3 = সন্দেহজনক/নামহীন,
# 4 = বাকি hospital, 5 = clinic (এখন দেখার দরকার নেই)
r$check_order <- ifelse(r$type == "clinic", 5,
                 ifelse(r$emergency_suggest == "likely", 1,
                 ifelse(r$dup_group != "", 2,
                 ifelse(r$flag_unnamed == "yes" | r$flag_name == "check", 3, 4))))
r <- r[order(r$check_order, suppressWarnings(as.numeric(r$dup_group)), r$name), ]

front <- c("check_order", "id", "name", "type", "keep", "emergency", "source_note",
           "emergency_suggest", "dup_group", "flag_unnamed", "flag_name", "map")
r <- r[, c(front, setdiff(names(r), front))]

write_excel_csv(r, p_tab("hospitals_review_helper.csv"), na = "")

h <- r$type == "hospital"
message(sprintf("Hospitals: %d | emergency likely: %d | in duplicate groups: %d | unnamed: %d | name to check: %d",
                sum(h), sum(h & r$emergency_suggest == "likely"), sum(h & r$dup_group != ""),
                sum(h & r$flag_unnamed == "yes"), sum(h & r$flag_name == "check")))
message("খুলুন: ", p_tab("hospitals_review_helper.csv"))
