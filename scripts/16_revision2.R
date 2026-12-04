# =====================================================================
# 16_revision2.R  —  দ্বিতীয় reviewer-এর জন্য বাড়তি হিসাব (Dec 2026)
# ---------------------------------------------------------------------
# চালানোর আগে: 06, 07, 08, 09 (নতুন version), 13 চালানো থাকতে হবে।
# প্রতিটা অংশ আলাদা CSV লেখে: outputs/tables/16*.csv
# কোনো অংশ data না পেলে সেটা বাদ দিয়ে বাকিগুলো চলে (console-এ কারণ দেখায়)।
#
#   A. চওড়া routing buffer (5 km): cut-off, PH, প্রধান corridor        [comment C5]
#   B. পুরো directed graph (SCC ছাড়া), আসল access point                [C7]
#   C. বিকল্প access node: radius, নদী/খাল ও ডোবা রাস্তা বাধা, quintile [C17, C25]
#   D. Map-এ দেখানো সব way-এর crosswalk table                           [C29]
#   E. Population-এর হিসাব (census থেকে RWI পর্যন্ত), scaling test      [C8, C21]
#   F. S1: রাস্তার ওপর overlay নিয়ম আর mask sensitivity                 [C9]
#   G. S2: প্রতিটা ধাপের দৈর্ঘ্য/সংখ্যা, Demra way বিকল্প নিয়মে          [C10]
#   H. S3: article/event/location গণনা, leave-one-event-out              [C11]
#   I. Crossing exemption বদলালে প্রধান road-এর rank                     [C12]
#   J. Routing-এর দিক যাচাই (origin -> hospital)                         [C14]
#   K. Hospital isolation-এর দুই হিসাব মেলানো                            [C18]
#   L. বিকল্প node নিয়মে S2-S3 paired RWI contrast                       [C25]
#   M. Sensitivity: একই origin-এ rank stability, cohort                  [C26]
#   N. Validation: spatial block আর event bootstrap                      [C27]
#   O. Hospital: শহরে বনাম buffer-এ, বড় campus-এ একাধিক gate             [C6]
#
# সময়: A-তে নতুন রাস্তা নামাতে হয় (Geofabrik pbf থাকলে দ্রুত); বাকিগুলো
# মিলিয়ে ~30-60 মিনিট।
# =====================================================================
source("scripts/00_config.R")
t_start <- Sys.time()

net  <- readRDS(p_proc("network.rds"))
org  <- readRDS(p_proc("origins.rds"))
fe   <- readRDS(p_proc("flood_edges.rds"))
hex  <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
hosp <- st_read(p_proc("hospitals.gpkg"), quiet = TRUE)
city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
sa   <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
e <- net$edges
stopifnot(nrow(fe) == nrow(e))

ok  <- hex$has_road
pop <- hex$pop
P   <- sum(pop[ok])
base_t <- edge_time_s(e, SPEED_FACTOR["mid"])
first <- !duplicated(e$seg_id)
km <- function(f) sum(e$len_m[first & f %in% TRUE]) / 1000
wtab <- function(d, f) { write_csv(d, p_tab(f)); message("Written: ", p_tab(f)) }
section <- function(x) message("\n==== ", x, " ====")
safely <- function(label, expr) tryCatch(expr, error = function(err) message("  ", label, " skipped: ", conditionMessage(err)))
T0  <- hex$T_all_S0
T0e <- hex$T_emg_S0
cent <- suppressWarnings(st_centroid(hex))
hosp_h <- hosp[hosp$type == "hospital", ]

route <- function(time_s = base_t, closed = NULL, targets = org$hosp_all) {
  g <- make_graph(net, time_s, closed)
  ifelse(ok, time_to_nearest(g, hex$vid, targets), NA)
}
slow_t <- function(f, factor = SLOW_FACTOR, speed = SPEED_FACTOR["mid"]) edge_time_s(e, speed, f, factor)
metrics <- function(T1, T0, label, w = pop) {
  P_ <- sum(w[ok])
  cut <- is.finite(T0) & !is.finite(T1)
  L <- ifelse(is.finite(T0) & is.finite(T1), T1 - T0, NA)
  data.frame(test = label,
             mean_extra_min = sum(w * L, na.rm = TRUE) / sum(w[!is.na(L)]),
             pop_hours_lost = sum(w * L, na.rm = TRUE) / 60,
             cohort_pop = sum(w[!is.na(L)]),
             pop_cut_off = sum(w[cut]), cut_off_pct = 100 * sum(w[cut]) / P_)
}
ww <- NULL
if (file.exists(p_proc("waterways.gpkg"))) {
  ww <- st_read(p_proc("waterways.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
  ww <- ww[ww$waterway %in% CROSSING_TYPES, ]
}

# ---- RWI tile আর population-weighted quintile (08-এর মতো) -------------
wards <- NULL; attrs <- NULL; hid <- rep(NA_character_, nrow(hex))
# (safely()-এর ভেতরের কোড global environment-এ চলে, তাই সাধারণ <- দিয়েই বাইরের variable বদলায়)
safely("RWI tiles", {
  wards <- st_read(p_raw("wards.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
  wards$ward_id <- as.character(wards$ward_id)
  attrs <- read_csv(p_raw("ward_attributes.csv"), show_col_types = FALSE, col_types = cols(ward_id = "c"))
  hid <- wards$ward_id[as.integer(sapply(st_intersects(cent, wards), function(x) x[1]))]
})
rwi_of <- function(id) if (is.null(attrs)) rep(NA, length(id)) else attrs$rwi[match(id, attrs$ward_id)]
quintiles <- function(w = pop) {
  f <- ok & !is.na(hid) & !is.na(rwi_of(hid))
  tp <- tapply(w[f], hid[f], sum); tr <- rwi_of(names(tp))
  o <- order(tr); cp <- cumsum(tp[o]) / sum(tp)
  q <- integer(length(tp)); q[o] <- pmin(5, ceiling(cp * 5 - 1e-9))
  q[match(hid, names(tp))]
}
q_main <- quintiles()
# quintile-এর population-weighted গড় (tile-এর গড়ের population-weighted গড়, 08-এর মতো)
q_means <- function(x, w = pop, q = q_main) {
  f <- ok & !is.na(q)
  sapply(1:5, function(k) { g <- f & q == k & is.finite(x); sum(x[g] * w[g]) / sum(w[g]) })
}

# =====================================================================
# segment-এর বন্যা নিয়ম (06-এর মতো): নতুন বা বাদ পড়া segment-এ লাগে (A, B)
# segs: data.frame(x1, y1, x2, y2, mid_x, mid_y, way_id, bridge)
# =====================================================================
S2_TH <- quantile(fe$elev[first], S2_LOW_PERCENTILE, na.rm = TRUE)
dem_cache <- NULL
load_dem <- function(area) {
  dem_files <- list.files(p_raw("fabdem"), pattern = "\\.tif$", full.names = TRUE)
  if (length(dem_files) == 0) stop("FABDEM নেই (data/raw/fabdem/)")
  dem <- if (length(dem_files) == 1) rast(dem_files) else vrt(dem_files)
  dem <- crop(dem, ext(project(vect(area), crs(dem))) * 1.05)
  dem <- project(dem, paste0("EPSG:", CRS_M), res = 30, method = "bilinear")
  w <- 2 * floor(S2_TPI_WINDOW_M / 30 / 2) + 1
  list(dem = dem, tpi = dem - focal(dem, w = matrix(1, w, w), fun = mean, na.rm = TRUE))
}
flag_rule <- function(segs, dem, crossings = NULL, hotspots = NULL) {
  mid <- vect(as.matrix(segs[, c("mid_x", "mid_y")]), crs = paste0("EPSG:", CRS_M))
  el <- terra::extract(dem$dem, mid, ID = FALSE)[, 1]
  tp <- terra::extract(dem$tpi, mid, ID = FALSE)[, 1]
  s2 <- (el <= S2_TH | tp <= -S2_TPI_DEPTH_M) & !is.na(el)
  s2[is.na(s2)] <- FALSE
  mids <- st_as_sf(segs[, c("mid_x", "mid_y")], coords = c("mid_x", "mid_y"), crs = CRS_M)
  s3 <- if (!is.null(hotspots)) lengths(st_is_within_distance(mids, hotspots, dist = S3_RADIUS_M)) > 0 else rep(FALSE, nrow(segs))
  br <- !is.na(segs$bridge) & !tolower(segs$bridge) %in% c("no", "")
  nx <- if (!is.null(crossings) && nrow(crossings) > 0) lengths(st_is_within_distance(mids, crossings, dist = CROSSING_BUFFER_M)) > 0 else rep(FALSE, nrow(segs))
  fx <- br | nx | segs$way_id %in% FORCE_DRY_WAYS
  data.frame(S2 = s2 & !fx, S3 = s3 & !fx, elev = el)
}
crossings_of <- function(roads_sf, water_sf) {
  xg <- st_intersection(st_geometry(roads_sf), st_geometry(water_sf))
  xg <- xg[st_geometry_type(xg) %in% c("POINT", "MULTIPOINT")]
  if (!length(xg)) return(NULL)
  st_cast(st_cast(st_sf(geometry = xg), "MULTIPOINT"), "POINT")
}
hs_all <- NULL
if (file.exists(HOTSPOT_FILE)) {
  hs_raw <- read_csv(HOTSPOT_FILE, show_col_types = FALSE)
  hs_all <- st_as_sf(hs_raw, coords = c("lon", "lat"), crs = CRS_LL) |> st_transform(CRS_M)
}
edge_key <- function(d) paste(round(d$x1, 1), round(d$y1, 1), round(d$x2, 1), round(d$y2, 1))

# একটা আলাদা network-এ (A, B) origin থেকে সময়
route_net <- function(nt, time_s, closed, o_v, t_v) {
  g <- igraph::make_graph(rbind(nt$edges$from, nt$edges$to), n = nrow(nt$vertices), directed = TRUE)
  igraph::E(g)$weight <- time_s
  if (!is.null(closed) && any(closed)) g <- igraph::delete_edges(g, which(closed))
  time_to_nearest(g, o_v, t_v)
}

# =====================================================================
section("A. Wider routing buffer (graph and destinations)")
safely("A", {
  wide <- st_buffer(st_union(city), WIDE_BUFFER_M)
  wide_ll <- st_transform(wide, CRS_LL)
  rfile <- p_proc("roads_wide.gpkg"); wfile <- p_proc("waterways_wide.gpkg"); hfile <- p_proc("hospitals_ring_osm.gpkg")
  if (!file.exists(rfile)) {
    message("  চওড়া এলাকার রাস্তা নামানো হচ্ছে (একবারই) ...")
    if (file.exists(p_raw("bangladesh-latest.osm.pbf"))) {
      if (!requireNamespace("osmextract", quietly = TRUE)) install.packages("osmextract")
      lines <- osmextract::oe_read(p_raw("bangladesh-latest.osm.pbf"), layer = "lines",
                                   extra_tags = c("oneway", "junction", "bridge", "tunnel", "layer"),
                                   boundary = wide_ll, boundary_type = "clipsrc", force_vectortranslate = TRUE)
      rw <- lines[!is.na(lines$highway), ]
      wl <- lines[!is.na(lines$waterway) & lines$waterway %in% CROSSING_TYPES, ]
      pts <- osmextract::oe_read(p_raw("bangladesh-latest.osm.pbf"), layer = "points", extra_tags = c("amenity", "healthcare"),
                                 boundary = wide_ll, boundary_type = "clipsrc", force_vectortranslate = TRUE)
      pol <- osmextract::oe_read(p_raw("bangladesh-latest.osm.pbf"), layer = "multipolygons", extra_tags = c("healthcare"),
                                 boundary = wide_ll, boundary_type = "clipsrc", force_vectortranslate = TRUE)
      col_or_na <- function(d, k) if (k %in% names(d)) d[[k]] else rep(NA, nrow(d))
      pol$osm_id <- ifelse(is.na(col_or_na(pol, "osm_id")), col_or_na(pol, "osm_way_id"), pol$osm_id)
      hp <- rbind(pts[(col_or_na(pts, "amenity") %in% "hospital") | (col_or_na(pts, "healthcare") %in% "hospital"), c("osm_id", "name")],
                  suppressWarnings(st_centroid(pol[(col_or_na(pol, "amenity") %in% "hospital") | (col_or_na(pol, "healthcare") %in% "hospital"), c("osm_id", "name")])))
    } else {
      need_osmdata()
      bbw <- st_bbox(wide_ll)
      get_osm <- function(key, value, what) {
        for (srv in c("https://overpass-api.de/api/interpreter", "https://overpass.kumi.systems/api/interpreter",
                      "https://overpass.private.coffee/api/interpreter")) {
          set_overpass_url(srv)
          r <- tryCatch(osmdata_sf(opq(bbox = bbw, timeout = 900, memsize = 2e9) |> add_osm_feature(key = key, value = value)),
                        error = function(err) NULL)
          if (!is.null(r)) return(r)
        }
        stop("Overpass কাজ করেনি; Geofabrik pbf data/raw/-এ রেখে আবার চালান")
      }
      rw <- get_osm("highway", names(SPEED_KMH))$osm_lines
      wl <- get_osm("waterway", CROSSING_TYPES)$osm_lines
      hq <- get_osm("amenity", "hospital")
      hp <- rbind(if (!is.null(hq$osm_points)) hq$osm_points[!is.na(hq$osm_points$name), c("osm_id", "name")],
                  if (!is.null(hq$osm_polygons)) suppressWarnings(st_centroid(hq$osm_polygons[, c("osm_id", "name")])))
    }
    keep <- intersect(c("osm_id", "name", "highway", "oneway", "junction", "bridge", "tunnel"), names(rw))
    rw <- st_transform(rw[rw$highway %in% names(SPEED_KMH), keep], CRS_M)
    rw <- rw[lengths(st_intersects(rw, wide)) > 0, ]
    if (!"oneway" %in% names(rw)) rw$oneway <- NA
    st_write(rw, rfile, delete_dsn = TRUE, quiet = TRUE)
    st_write(st_transform(wl[, intersect(c("osm_id", "waterway"), names(wl))], CRS_M), wfile, delete_dsn = TRUE, quiet = TRUE)
    st_write(st_transform(hp, CRS_M), hfile, delete_dsn = TRUE, quiet = TRUE)
  }
  rw <- st_read(rfile, quiet = TRUE); wl <- st_read(wfile, quiet = TRUE); hp <- st_read(hfile, quiet = TRUE)
  net_w <- build_network(rw)
  ew <- net_w$edges
  message(sprintf("  Wide network: %d edges, %.0f km", nrow(ew), sum(ew$len_m[!duplicated(ew$seg_id)]) / 1000))

  # মূল network-এর বন্যা flag key দিয়ে কপি; না মিললে নিয়ম দিয়ে হিসাব
  key_m <- edge_key(e); key_w <- edge_key(ew)
  m <- match(key_w, key_m)
  mids_w <- st_as_sf(ew[, c("mid_x", "mid_y")], coords = c("mid_x", "mid_y"), crs = CRS_M)
  in_sa <- lengths(st_intersects(mids_w, st_union(sa))) > 0
  segs_w <- ew[, c("x1", "y1", "x2", "y2", "mid_x", "mid_y", "way_id", "bridge")]
  need <- is.na(m)
  dem <- load_dem(st_sf(geometry = wide))
  water_all <- st_sf(geometry = c(st_geometry(st_transform(wl, CRS_M)), if (!is.null(ww)) st_geometry(ww)))
  xw <- crossings_of(rw, water_all)
  fr <- flag_rule(segs_w[need, ], dem, xw, hs_all)
  flags <- function(s, ext) {
    f <- fe[[s]][m] %in% TRUE
    f[need & in_sa] <- fr[[s]][in_sa[need]]
    f[need & !in_sa] <- if (ext == "rule") fr[[s]][!in_sa[need]] else FALSE
    f
  }
  firstw <- !duplicated(ew$seg_id)
  km_w <- function(f) sum(ew$len_m[firstw & f]) / 1000
  ring_rule <- function(s) { r <- rep(FALSE, nrow(ew)); r[need] <- fr[[s]]; r & !in_sa }
  match_log <- data.frame(measure = c("Wide edges (directed)", "Edges matched to main network", "Edges inside 2 km area not matched",
                                      "Edges in the 2-5 km ring", "Road km in the ring", "Ring km flooded by S2 rule", "Ring km flooded by S3 rule",
                                      "Main-area km flooded, S2", "Main-area km flooded, S3"),
                          value = c(nrow(ew), sum(!need), sum(need & in_sa), sum(!in_sa), km_w(!in_sa),
                                    km_w(ring_rule("S2")), km_w(ring_rule("S3")), km_w(flags("S2", "dry")), km_w(flags("S3", "dry"))))
  wtab(match_log, "16A_wide_network_match.csv")

  ov_w <- snap_to_network(cent, net_w)$vid
  hv_c <- snap_to_network(hosp_h, net_w)$vid
  ring <- st_difference(wide, st_union(sa))
  hp_r <- hp[lengths(st_intersects(hp, ring)) > 0, ]
  hv_r <- if (nrow(hp_r)) snap_to_network(hp_r, net_w)$vid else integer()
  write_csv(data.frame(name = hp_r$name, osm_id = hp_r$osm_id), p_tab("16A_ring_hospitals_osm.csv"))
  tw <- edge_time_s(ew, SPEED_FACTOR["mid"])
  res <- list(); Tw <- list()
  for (dest in c("curated", "curated_plus_ring")) {
    tv <- if (dest == "curated") hv_c else c(hv_c, hv_r)
    T0w <- ifelse(ok, route_net(net_w, tw, NULL, ov_w, tv), NA)
    for (s in c("S2", "S3")) for (ext in c("dry", "rule")) {
      f <- flags(s, ext)
      Tc <- ifelse(ok, route_net(net_w, tw, f, ov_w, tv), NA)
      Ts <- ifelse(ok, route_net(net_w, edge_time_s(ew, SPEED_FACTOR["mid"], f, SLOW_FACTOR), NULL, ov_w, tv), NA)
      mc <- metrics(Tc, T0w, ""); ms <- metrics(Ts, T0w, "")
      res[[paste(dest, s, ext)]] <- data.frame(destinations = dest, scenario = s, ring_flooding = ext,
        dry_mean_min = weighted.mean(T0w[ok & is.finite(T0w)], pop[ok & is.finite(T0w)]),
        dry_unreachable_pop = sum(pop[ok & !is.finite(T0w)]),
        closure_cut_off_pop = mc$pop_cut_off, closure_cut_off_pct = mc$cut_off_pct, closure_pop_hours = mc$pop_hours_lost,
        slow_mean_extra_min = ms$mean_extra_min, slow_pop_hours = ms$pop_hours_lost,
        main_cut_off_pop = sum(pop[hex[[paste0("cut_all_", s)]] %in% TRUE]),
        cut_off_in_main_not_wide = sum(pop[hex[[paste0("cut_all_", s)]] %in% TRUE & is.finite(Tc)]),
        cut_off_in_wide_not_main = sum(pop[!(hex[[paste0("cut_all_", s)]] %in% TRUE) & is.finite(T0w) & !is.finite(Tc)]))
      if (dest == "curated" && ext == "dry") Tw[[s]] <- list(Tc = Tc, f = f, T0w = T0w, tv = tv)
    }
  }
  wtab(do.call(rbind, res), "16A_wide_buffer_outcomes.csv")

  # প্রধান corridor: 09-এর top-10 (দুই ranking) চওড়া network-এ একা খুলে
  cr <- list()
  for (s in c("S2", "S3")) {
    cl <- read_csv(p_tab(paste0("09_critical_links_", s, ".csv")), show_col_types = FALSE, col_types = cols(way_id = "c"))
    ids <- unique(c(cl$way_id[cl$rank_ph <= 10], cl$way_id[cl$rank_reconnect <= 10]))
    W <- Tw[[s]]; okk <- ok
    for (w in ids) {
      Tr <- ifelse(ok, route_net(net_w, tw, W$f & ew$way_id != w, ov_w, W$tv), NA)
      fin <- is.finite(W$Tc) & is.finite(Tr)
      cr[[paste(s, w)]] <- data.frame(scenario = s, way_id = w,
        rank_ph_main = cl$rank_ph[match(w, cl$way_id)], rank_reconnect_main = cl$rank_reconnect[match(w, cl$way_id)],
        ph_main = cl$ph_recovered[match(w, cl$way_id)], reconnect_main = cl$pop_reconnected[match(w, cl$way_id)],
        ph_wide = sum(pop[fin] * (W$Tc[fin] - Tr[fin]), na.rm = TRUE) / 60,
        reconnect_wide = sum(pop[!is.finite(W$Tc) & is.finite(W$T0w) & is.finite(Tr)]))
    }
  }
  crd <- do.call(rbind, cr)
  crd <- do.call(rbind, lapply(split(crd, crd$scenario), function(d) {
    d$rank_ph_wide_within_set <- rank(-d$ph_wide, ties.method = "first")
    d$rank_reconnect_wide_within_set <- rank(-d$reconnect_wide, ties.method = "first"); d }))
  wtab(crd, "16A_wide_buffer_corridors.csv")
})

# =====================================================================
section("B. Full directed graph without SCC pruning")
safely("B", {
  ea <- net$edges_all
  if (is.null(ea)) stop("network.rds-এ edges_all নেই; 02_roads.R (v7+) আবার চালান")
  va <- net$vertices
  key_e <- paste(e$from, e$to, e$way_id); key_a <- paste(ea$from, ea$to, ea$way_id)
  m <- match(key_a, key_e)
  need <- is.na(m)
  dem <- load_dem(sa)
  roads_sf <- st_read(p_proc("roads.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
  xa <- if (!is.null(ww)) crossings_of(roads_sf, ww) else NULL
  fr <- flag_rule(ea[need, c("x1", "y1", "x2", "y2", "mid_x", "mid_y", "way_id", "bridge")], dem, xa, hs_all)
  flags <- function(s) { f <- fe[[s]][m] %in% TRUE; f[need] <- fr[[s]]; f }
  vs_all <- st_as_sf(va, coords = c("x", "y"), crs = CRS_M)
  o_any <- va$vid[st_nearest_feature(cent, vs_all)]
  h_any <- va$vid[st_nearest_feature(hosp_h, vs_all)]
  na_ <- list(edges = ea, vertices = va)
  ta <- edge_time_s(ea, SPEED_FACTOR["mid"])
  T0a <- ifelse(ok, route_net(na_, ta, NULL, o_any, h_any), NA)
  outside <- ok & !va$in_net[o_any]
  res <- list(data.frame(scenario = "S0", graph = "full directed",
                         baseline_unreachable_pop = sum(pop[ok & !is.finite(T0a)]),
                         baseline_unreachable_hexagons = sum(ok & !is.finite(T0a)),
                         origins_nearest_node_outside_scc = sum(outside), their_pop = sum(pop[outside]),
                         of_which_reach_hospital_full_graph = sum(outside & is.finite(T0a)),
                         artificial_access_pop_in_main = sum(pop[outside & !is.finite(T0a)]),
                         newly_disconnected_pop = NA, newly_disconnected_pct = NA, pop_hours_lost = NA,
                         main_newly_disconnected_pop = NA, mean_dry_min = weighted.mean(T0a[ok & is.finite(T0a)], pop[ok & is.finite(T0a)])))
  for (s in c("S2", "S3")) {
    f <- flags(s)
    Tc <- ifelse(ok, route_net(na_, ta, f, o_any, h_any), NA)
    mc <- metrics(Tc, T0a, s)
    res[[s]] <- data.frame(scenario = s, graph = "full directed",
                           baseline_unreachable_pop = sum(pop[ok & !is.finite(T0a)]),
                           baseline_unreachable_hexagons = sum(ok & !is.finite(T0a)),
                           origins_nearest_node_outside_scc = sum(outside), their_pop = sum(pop[outside]),
                           of_which_reach_hospital_full_graph = sum(outside & is.finite(T0a)),
                           artificial_access_pop_in_main = sum(pop[outside & !is.finite(T0a)]),
                           newly_disconnected_pop = mc$pop_cut_off, newly_disconnected_pct = mc$cut_off_pct,
                           pop_hours_lost = mc$pop_hours_lost,
                           main_newly_disconnected_pop = sum(pop[hex[[paste0("cut_all_", s)]] %in% TRUE]),
                           mean_dry_min = weighted.mean(T0a[ok & is.finite(T0a)], pop[ok & is.finite(T0a)]))
  }
  wtab(do.call(rbind, res), "16B_full_directed_graph.csv")
  pe <- paste(e$from, e$to)
  wtab(data.frame(measure = c("Directed edges (SCC)", "Undirected segments", "Parallel edges (same from-to, kept; shortest used)",
                              "OSM ways", "One-way segments (one direction only)", "Directed edges outside SCC (full graph)"),
                  value = c(nrow(e), sum(first), sum(duplicated(pe)), length(unique(e$way_id)),
                            sum(table(e$seg_id) == 1), nrow(ea) - nrow(e))),
       "16B_graph_construction.csv")
})

# =====================================================================
section("C. Alternative access nodes: radius, barriers and wealth quintiles")
cut_rule <- list()
safely("C", {
  cr_all <- list()
  roads_first <- edges_to_sf(e[first, ])
  res <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    f <- fe[[s]] %in% TRUE
    cutv <- hex[[paste0("cut_all_", s)]] %in% TRUE
    gs <- add_super_sink(make_graph(net, base_t, f), org$hosp_all)
    d <- time_all_vertices(gs$g, gs$sink)
    fl_lines <- roads_first[f[first], ]
    rules <- list(single = NULL)
    for (r in ALT_RADII_M) {
      rules[[paste0("alt", r, "_no_barrier")]] <- alt_node_table(cent, which(cutv), net, r, NULL)
      rules[[paste0("alt", r, "_waterways")]]  <- alt_node_table(cent, which(cutv), net, r, ww)
      rules[[paste0("alt", r, "_waterways_flooded_roads")]] <-
        alt_node_table(cent, which(cutv), net, r, rbind(if (!is.null(ww)) st_sf(geometry = st_geometry(ww)),
                                                         st_sf(geometry = st_geometry(fl_lines))))
    }
    for (rn in names(rules)) {
      cr <- if (rn == "single") cutv else cutv & !alt_reach(d, rules[[rn]], nrow(hex))
      cr_all[[paste(s, rn)]] <- cr
      qm <- q_means(as.numeric(cr))
      res[[paste(s, rn)]] <- data.frame(scenario = s, rule = rn, radius_m = ifelse(rn == "single", 0, as.numeric(gsub("\\D.*", "", sub("alt", "", rn)))),
                                        cut_off_pop = sum(pop[cr]), cut_off_pct = 100 * sum(pop[cr]) / P,
                                        share_of_single_node_cut_off = 100 * sum(pop[cr]) / sum(pop[cutv]),
                                        q1_pct = 100 * qm[1], q2_pct = 100 * qm[2], q3_pct = 100 * qm[3],
                                        q4_pct = 100 * qm[4], q5_pct = 100 * qm[5],
                                        q1_minus_q5_pp = 100 * (qm[1] - qm[5]), q1_q5_ratio = qm[1] / qm[5])
    }
  }
  wtab(do.call(rbind, res), "16C_alt_nodes_quintiles.csv")
  for (s in c("S2", "S3")) {
    k <- grep(paste0("^", s, " "), names(cr_all), value = TRUE)
    cut_rule[[s]] <- setNames(cr_all[k], sub(paste0("^", s, " "), "", k))
  }
  # 09-এর ranking: single-node বনাম বিকল্প-node নিয়ম পাশাপাশি
  rk <- list()
  for (s in c("S2", "S3")) {
    f9 <- p_tab(paste0("09_critical_links_", s, ".csv"))
    if (!file.exists(f9)) next
    cl <- read_csv(f9, show_col_types = FALSE, col_types = cols(way_id = "c"))
    if (!"rank_reconnect_alt" %in% names(cl)) next
    top <- cl[cl$rank_reconnect <= 10 | cl$rank_reconnect_alt <= 10, ]
    rk[[s]] <- data.frame(scenario = s, way_id = top$way_id, name = top$name,
                          rank_reconnect_single = top$rank_reconnect, rank_reconnect_alt = top$rank_reconnect_alt,
                          reconnected_single = top$pop_reconnected, reconnected_alt = top$pop_reconnected_alt,
                          spearman_all_ways = suppressWarnings(cor(cl$pop_reconnected, cl$pop_reconnected_alt, method = "spearman")))
  }
  if (length(rk)) wtab(do.call(rbind, rk), "16C_rank_single_vs_alt.csv")
})

# =====================================================================
section("D. Crosswalk of mapped ways (Table 5, Fig. 5, Fig. S2)")
safely("D", {
  out <- list()
  for (s in c("S2", "S3")) {
    cl <- read_csv(p_tab(paste0("09_critical_links_", s, ".csv")), show_col_types = FALSE, col_types = cols(way_id = "c"))
    jt <- read_csv(p_tab(paste0("09_top10_joint_", s, ".csv")), show_col_types = FALSE)
    for (b in c("rank_ph", "rank_reconnect")) {
      d <- cl[cl[[b]] <= 10, ]; d <- d[order(d[[b]]), ]
      out[[paste(s, b)]] <- data.frame(scenario = s, ranked_by = ifelse(b == "rank_ph", "population-hours", "residents reconnected"),
                                       rank = d[[b]], way_id = d$way_id, name = d$name, highway = d$highway,
                                       flooded_length_m = d$len_m, ph_recovered = d$ph_recovered,
                                       ph_recovered_pct_of_PH_lost = d$ph_recovered_pct, residents_reconnected = d$pop_reconnected,
                                       other_rank = d[[setdiff(c("rank_ph", "rank_reconnect"), b)]])
    }
  }
  wtab(do.call(rbind, out), "16D_crosswalk_mapped_ways.csv")
})

# =====================================================================
section("E. Population accounting and scaling test")
safely("E", {
  in_own <- mapply(function(p, h) length(p) > 0 && h %in% p, st_within(cent, hex), seq_len(nrow(hex)))
  no_tile <- ok & is.na(hid)
  no_rwi <- ok & !is.na(hid) & is.na(rwi_of(hid))
  matched <- ok & !no_tile & !no_rwi
  acc <- data.frame(step = c("Census 2022 total (DNCC + DSCC)", "Population in hexagons (scaled)",
                             "Hexagons", "Excluded: no road within 500 m", "Modeled (routing population)",
                             "Hexagon centroid outside its clipped polygon (kept, snapped from centroid)",
                             "Modeled, centroid in no RWI tile", "Modeled, tile without RWI value",
                             "Modeled and linked to an RWI tile (Table 6 population)", "RWI tiles used"),
                    hexagons = c(NA, nrow(hex), nrow(hex), sum(!ok), sum(ok), sum(!in_own), sum(no_tile), sum(no_rwi), sum(matched),
                                 length(unique(hid[matched]))),
                    population = c(sum(CENSUS_POP), sum(pop), sum(pop), sum(pop[!ok]), P, sum(pop[!in_own]),
                                   sum(pop[no_tile]), sum(pop[no_rwi]), sum(pop[matched]), NA))
  wtab(acc, "16E_population_flow.csv")
  cmp <- function(f, lab) data.frame(group = lab, hexagons = sum(f), pop = sum(pop[f]),
                                     S2_slow_mean_extra = weighted.mean(hex$L_all_S2_slow[f & !is.na(hex$L_all_S2_slow)], pop[f & !is.na(hex$L_all_S2_slow)]),
                                     S2_cut_off_pct = 100 * sum(pop[f & hex$cut_all_S2 %in% TRUE]) / sum(pop[f]),
                                     S3_slow_mean_extra = weighted.mean(hex$L_all_S3_slow[f & !is.na(hex$L_all_S3_slow)], pop[f & !is.na(hex$L_all_S3_slow)]),
                                     S3_cut_off_pct = 100 * sum(pop[f & hex$cut_all_S3 %in% TRUE]) / sum(pop[f]))
  wtab(rbind(cmp(matched, "Linked to RWI tile"), cmp(ok & !matched, "Not linked")), "16E_unmatched_vs_matched.csv")
  um <- hex[ok & !matched, ]
  if (nrow(um)) {
    g <- ggplot() + geom_sf(data = city, fill = "grey97", colour = "grey50") +
      { if (!is.null(wards)) geom_sf(data = wards, fill = NA, colour = "grey70", linewidth = 0.2) } +
      geom_sf(data = um, fill = "firebrick", colour = NA) + theme_map()
    save_map(g, "16E_unmatched_hexagons.png", w = 5, h = 6)
  }
  # scaling: corporation-wise factor, আর unscaled / area-based weight দিয়ে মূল তুলনা
  fac <- tapply(hex$pop, hex$city, sum) / tapply(hex$pop_wp, hex$city, sum)
  area <- as.numeric(st_area(hex))
  w_area <- ave(area, hex$city, FUN = function(a) a / sum(a)) * CENSUS_POP[hex$city]
  weights <- list(scaled = pop, unscaled_worldpop = hex$pop_wp, uniform_density_within_corporation = as.numeric(w_area))
  sc <- list()
  for (wn in names(weights)) {
    w <- weights[[wn]]; w[is.na(w)] <- 0
    q <- quintiles(w)
    Ls <- hex$L_all_S2_slow; cut2 <- as.numeric(hex$cut_all_S2 %in% TRUE); cut3 <- as.numeric(hex$cut_all_S3 %in% TRUE)
    m2 <- q_means(Ls, w, q); c2 <- q_means(cut2, w, q); l3 <- q_means(hex$L_all_S3_slow, w, q); c3 <- q_means(cut3, w, q)
    sc[[wn]] <- data.frame(weights = wn, S2_slow_mean_extra = weighted.mean(Ls[ok & !is.na(Ls)], w[ok & !is.na(Ls)]),
                           S2_cut_off_pct = 100 * sum(w[ok & cut2 == 1]) / sum(w[ok]),
                           S3_cut_off_pct = 100 * sum(w[ok & cut3 == 1]) / sum(w[ok]),
                           S2_slow_q1_q5_ratio = m2[1] / m2[5], S2_slow_q1_minus_q5_min = m2[1] - m2[5],
                           S2_cut_q1_q5_ratio = c2[1] / c2[5], S3_slow_q1_q5_ratio = l3[1] / l3[5], S3_cut_q1_q5_ratio = c3[1] / c3[5])
  }
  out <- do.call(rbind, sc)
  out$scaling_factor_DNCC <- fac[grep("North", names(fac))][1]; out$scaling_factor_DSCC <- fac[grep("South", names(fac))][1]
  wtab(out, "16E_population_weight_test.csv")
})

# =====================================================================
section("F. S1 overlay rule and mask sensitivity")
safely("F", {
  if (!file.exists(S1_MASK_FILE)) stop("S1 mask নেই")
  seg <- e[first, ]
  pts_xy <- rbind(data.frame(i = seq_len(nrow(seg)), k = 1, x = seg$x1, y = seg$y1),
                  data.frame(i = seq_len(nrow(seg)), k = 2, x = seg$mid_x, y = seg$mid_y),
                  data.frame(i = seq_len(nrow(seg)), k = 3, x = seg$x2, y = seg$y2))
  pv <- vect(pts_xy, geom = c("x", "y"), crs = paste0("EPSG:", CRS_M))
  flag_from <- function(r) {
    v <- terra::extract(r, project(pv, crs(r)), ID = FALSE)[, 1]; v[is.na(v)] <- 0
    hit <- matrix(v == 1, ncol = 3)
    list(any = rowSums(hit) > 0, mid = hit[, 2], two = rowSums(hit) >= 2)
  }
  m0 <- rast(S1_MASK_FILE)
  masks <- list(main = m0,
                dilated_1px = focal(m0, w = 3, fun = "max", na.rm = TRUE),
                dilated_2px = focal(m0, w = 5, fun = "max", na.rm = TRUE))
  for (nm in names(S1_SENS_FILES)) if (file.exists(S1_SENS_FILES[[nm]])) masks[[nm]] <- rast(S1_SENS_FILES[[nm]])
  exempt <- fe$fix_bridge[first] | fe$fix_cross[first] | fe$fix_manual[first]
  res <- list()
  for (mn in names(masks)) {
    fl <- flag_from(masks[[mn]])
    for (rule in c("any", "mid", "two")) {
      if (mn != "main" && rule != "any") next
      fs <- fl[[rule]] & !exempt
      f <- fs[match(e$seg_id, seg$seg_id)]
      Tc <- route(base_t, f); Ts <- route(slow_t(f))
      mc <- metrics(Tc, T0, ""); ms <- metrics(Ts, T0, "")
      res[[paste(mn, rule)]] <- data.frame(mask = mn, overlay_rule = c(any = "any of start, midpoint, end", mid = "midpoint only", two = "at least two of three points")[rule],
        segments = sum(fs), ways = length(unique(seg$way_id[fs])), km = sum(seg$len_m[fs]) / 1000,
        mask_km2 = global(masks[[mn]] * cellSize(masks[[mn]], unit = "km"), "sum", na.rm = TRUE)[1, 1],
        closure_cut_off_pop = mc$pop_cut_off, closure_pop_hours = mc$pop_hours_lost,
        slow_mean_extra_min = ms$mean_extra_min, hexagons_any_change = sum(abs(Ts - T0) > 1e-9, na.rm = TRUE))
    }
  }
  wtab(do.call(rbind, res), "16F_s1_overlay_and_mask.csv")
})

# =====================================================================
section("G. S2 processing stages and the Demra way under variants")
safely("G", {
  sg <- data.frame(len = e$len_m[first], elev = fe$elev[first], tpi = fe$tpi[first], raw = fe$raw_S2[first] %in% TRUE,
                   fin = fe$S2[first] %in% TRUE, br = fe$fix_bridge[first], cx = fe$fix_cross[first], mn = fe$fix_manual[first],
                   mx = e$mid_x[first], my = e$mid_y[first])
  E <- sg$elev <= S2_TH & !is.na(sg$elev); Tt <- sg$tpi <= -S2_TPI_DEPTH_M & !is.na(sg$tpi)
  inside <- lengths(st_intersects(st_as_sf(sg, coords = c("mx", "my"), crs = CRS_M), st_union(city))) > 0
  row <- function(stage, f, unit_note = "") data.frame(stage = stage, segments = sum(f), km = sum(sg$len[f]) / 1000,
                                                        pct_of_segments = 100 * sum(f) / nrow(sg), pct_of_length = 100 * sum(sg$len[f]) / sum(sg$len),
                                                        km_inside_city = sum(sg$len[f & inside]) / 1000)
  st <- rbind(row("1. All undirected segments (network, incl. 2 km buffer)", rep(TRUE, nrow(sg))),
              row("2. Segments with a FABDEM value at the midpoint", !is.na(sg$elev)),
              row(sprintf("3. Elevation rule: midpoint <= %.4f m (15th percentile of segments, unweighted)", S2_TH), E),
              row("4. TPI rule: midpoint TPI <= -1 m", Tt),
              row("5. Either rule (before exemptions)", sg$raw),
              row("5a. Elevation rule only", sg$raw & E & !Tt),
              row("5b. TPI rule only", sg$raw & Tt & !E),
              row("5c. Both rules", sg$raw & E & Tt),
              row("6. Exempted: bridge tag", sg$raw & sg$br),
              row("7. Exempted: within 60 m of a crossing (not bridge-tagged)", sg$raw & sg$cx & !sg$br),
              row("8. Exempted: verified culvert", sg$raw & sg$mn & !sg$br & !sg$cx),
              row("9. Final S2 (routing input)", sg$fin),
              row("9a. Final S2, elevation rule (alone or with TPI)", sg$fin & E),
              row("9b. Final S2, TPI rule only", sg$fin & Tt & !E))
  st$threshold_length_weighted_m <- { o <- order(sg$elev); k <- !is.na(sg$elev[o]); sg$elev[o][k][which(cumsum(sg$len[o][k]) / sum(sg$len[o][k]) >= S2_LOW_PERCENTILE)[1]] }
  wtab(st, "16G_s2_stage_table.csv")
  cols <- grep("^S2(_p\\d+|_tpi.*)?$", names(fe), value = TRUE)
  raw <- fe$raw_S2 %in% TRUE
  vars <- c(setNames(lapply(cols, function(cn) fe[[cn]] %in% TRUE), cols),
            list(structure_only = raw & !(fe$fix_bridge | fe$fix_manual),
                 crossing_30m = raw & !(fe$fix_bridge | fe$fix_manual | fe$dist_cross_m <= 30)))
  cl <- tryCatch(read_csv(p_tab("09_critical_links_S2.csv"), show_col_types = FALSE, col_types = cols(way_id = "c")), error = function(err) NULL)
  ways <- unique(c("504809140", if (!is.null(cl)) cl$way_id[cl$rank_ph <= 10 | cl$rank_reconnect <= 10]))
  wl <- tapply(e$len_m[first], e$way_id[first], sum)
  out <- do.call(rbind, lapply(ways, function(w) {
    sel <- first & e$way_id == w
    data.frame(way_id = w, name = e$name[match(w, e$way_id)], way_km = if (w %in% names(wl)) wl[[w]] / 1000 else NA,
               t(sapply(vars, function(f) sum(e$len_m[sel & f]) / 1000)))
  }))
  wtab(out, "16G_top_ways_flooded_km_by_variant.csv")
})

# =====================================================================
section("H. S3 inventory and leave-one-event-out")
safely("H", {
  if (is.null(hs_all)) stop("hotspots.csv নেই")
  hs <- hs_all
  dt <- as.Date(hs_raw$date, tryFormats = c("%d-%m-%y", "%Y-%m-%d", "%d/%m/%Y"))
  o <- order(dt); ev <- integer(length(dt)); ev[o] <- cumsum(c(1, diff(dt[o]) > EVENT_GAP_DAYS))
  hs$event <- ev
  dup <- st_is_within_distance(hs, hs, dist = 50)
  loc_id <- sapply(seq_along(dup), function(i) min(dup[[i]]))
  dom <- sub("^https?://(www\\.)?([^/]+).*$", "\\2", hs_raw$source)
  lang <- ifelse(grepl("bangla\\.|jugantor|banglatribune|prothomalo\\.com/bangladesh|kalerkantho|samakal|ittefaq\\.com\\.bd/[0-9]", dom), "Bangla", "English")
  inv <- data.frame(measure = c("Hotspot records", "Unique locations (records within 50 m merged)", "Locations reported more than once",
                                "Articles (unique URLs)", "Outlets", "Events (reports <= gap days apart)", "First report", "Last report"),
                    value = c(nrow(hs), length(unique(loc_id)), sum(table(loc_id) > 1), length(unique(hs_raw$source)),
                              length(unique(dom)), max(ev), format(min(dt)), format(max(dt))))
  wtab(inv, "16H_s3_inventory.csv")
  wtab(data.frame(event = hs$event, date = dt, name = hs_raw$name, outlet = dom, language = lang, source = hs_raw$source,
                  location_group = loc_id), "16H_s3_records_by_event.csv")
  wtab(do.call(rbind, lapply(split(data.frame(ev, dt, dom, lang, src = hs_raw$source), ev), function(d)
    data.frame(event = d$ev[1], from = min(d$dt), to = max(d$dt), records = nrow(d), articles = length(unique(d$src)),
               outlets = paste(unique(d$dom), collapse = "; "), languages = paste(unique(d$lang), collapse = "; ")))),
    "16H_s3_events.csv")
  seg <- e[first, ]
  mids <- st_as_sf(seg[, c("mid_x", "mid_y")], coords = c("mid_x", "mid_y"), crs = CRS_M)
  exempt <- fe$fix_bridge[first] | fe$fix_cross[first] | fe$fix_manual[first]
  run_s3 <- function(fs, lab) {
    f <- fs[match(e$seg_id, seg$seg_id)]
    Ts <- route(slow_t(f)); Tc <- route(base_t, f)
    ms <- metrics(Ts, T0, ""); mc <- metrics(Tc, T0, "")
    qs <- q_means(ifelse(is.finite(T0) & is.finite(Ts), Ts - T0, NA)); qc <- q_means(as.numeric(is.finite(T0) & !is.finite(Tc)))
    data.frame(variant = lab, flooded_km = sum(seg$len_m[fs]) / 1000, slow_mean_extra_min = ms$mean_extra_min,
               slow_pop_hours = ms$pop_hours_lost, closure_cut_off_pct = mc$cut_off_pct, closure_pop_hours = mc$pop_hours_lost,
               slow_q1_q5_ratio = qs[1] / qs[5], cut_q1_q5_ratio = qc[1] / qc[5])
  }
  res <- list(run_s3(fe$S3[first] %in% TRUE, "All events (main)"))
  # নিয়ম: midpoint বনাম পুরো segment-এর কোনো অংশ 200 m-এর মধ্যে
  lines_first <- edges_to_sf(seg)
  any_int <- lengths(st_is_within_distance(lines_first, hs, dist = S3_RADIUS_M)) > 0
  res[[length(res) + 1]] <- run_s3(any_int & !exempt, "Any part of segment within 200 m")
  for (k in sort(unique(ev))) {
    res[[length(res) + 1]] <- run_s3(lengths(st_is_within_distance(mids, hs[ev != k, ], dist = S3_RADIUS_M)) > 0 & !exempt,
                                     sprintf("Leave out event %d", k))
    res[[length(res) + 1]] <- run_s3(lengths(st_is_within_distance(mids, hs[ev == k, ], dist = S3_RADIUS_M)) > 0 & !exempt,
                                     sprintf("Event %d only", k))
  }
  wtab(do.call(rbind, res), "16H_s3_event_tests.csv")
})

# =====================================================================
section("I. Crossing exemptions and candidate ranks")
safely("I", {
  ov <- hex$vid[ok]; popk <- pop[ok]
  g0 <- make_graph(net, base_t)
  flow <- edge_pop_flow(g0, ov, org$hosp_all, popk)
  out <- list(); joint <- list()
  for (s in c("S2", "S3")) {
    raw <- fe[[paste0("raw_", s)]] %in% TRUE
    vars <- list(base = fe[[s]] %in% TRUE, structure_only = raw & !(fe$fix_bridge | fe$fix_manual),
                 crossing_30m = raw & !(fe$fix_bridge | fe$fix_manual | fe$dist_cross_m <= 30))
    cl <- read_csv(p_tab(paste0("09_critical_links_", s, ".csv")), show_col_types = FALSE, col_types = cols(way_id = "c"))
    ids <- unique(c(cl$way_id[cl$rank_ph <= 20], cl$way_id[cl$rank_reconnect <= 20]))
    for (v in names(vars)) {
      F <- vars[[v]]
      Tf <- time_to_nearest(make_graph(net, base_t, F), ov, org$hosp_all)
      gains <- t(sapply(ids, function(w) {
        if (!any(F & e$way_id == w)) return(c(0, 0))
        Tr <- time_to_nearest(make_graph(net, base_t, F & e$way_id != w), ov, org$hosp_all)
        fin <- is.finite(Tf) & is.finite(Tr)
        c(sum(popk[fin] * (Tf[fin] - Tr[fin])) / 60, sum(popk[!is.finite(Tf) & is.finite(Tr)]))
      }))
      out[[paste(s, v)]] <- data.frame(scenario = s, variant = v, way_id = ids, name = cl$name[match(ids, cl$way_id)],
                                       still_flooded_km = sapply(ids, function(w) km(F & e$way_id == w)),
                                       ph_recovered = gains[, 1], reconnected = gains[, 2])
      top_ph <- ids[order(-gains[, 1])][1:10]; top_rc <- ids[order(-gains[, 2])][1:10]
      for (tt in list(list("population-hours", top_ph), list("reconnection", top_rc))) {
        Tj <- time_to_nearest(make_graph(net, base_t, F & !(e$way_id %in% tt[[2]])), ov, org$hosp_all)
        fin <- is.finite(Tf) & is.finite(Tj)
        joint[[paste(s, v, tt[[1]])]] <- data.frame(scenario = s, variant = v, top10_by = tt[[1]],
          joint_ph_recovered = sum(popk[fin] * (Tf[fin] - Tj[fin])) / 60,
          ph_lost_total = sum(popk[is.finite(Tf)] * (Tf - T0[ok])[is.finite(Tf)]) / 60,
          joint_reconnected = sum(popk[!is.finite(Tf) & is.finite(Tj)]), cut_off_total = sum(popk[!is.finite(Tf)]),
          ways = paste(tt[[2]], collapse = ";"))
      }
    }
  }
  o <- do.call(rbind, out)
  o <- do.call(rbind, lapply(split(o, paste(o$scenario, o$variant)), function(d) {
    d$rank_ph_in_set <- rank(-d$ph_recovered, ties.method = "first"); d$rank_reconnect_in_set <- rank(-d$reconnected, ties.method = "first"); d }))
  wtab(o, "16I_exemption_candidate_ranks.csv")
  wtab(do.call(rbind, joint), "16I_exemption_joint.csv")
  # crossing নিয়মে শুকনো করা কিন্তু dry-day পথে পড়া segment (সবচেয়ে বেশি flow আগে)
  raw2 <- fe$raw_S2 %in% TRUE
  ap <- which(first & raw2 & fe$fix_cross & !fe$fix_bridge & flow > 0)
  ap <- head(ap[order(-flow[ap])], 30)
  if (length(ap) == 0) stop("crossing নিয়মে শুকনো করা কোনো segment dry-day পথে নেই")
  xy <- st_coordinates(st_transform(st_as_sf(e[ap, ], coords = c("mid_x", "mid_y"), crs = CRS_M), CRS_LL))
  wtab(data.frame(way_id = e$way_id[ap], name = e$name[ap], highway = e$highway[ap], dry_flow_pop = round(flow[ap]),
                  dist_to_crossing_m = round(fe$dist_cross_m[ap], 1), lon = round(xy[, 1], 6), lat = round(xy[, 2], 6)),
       "16I_high_impact_approaches_S2.csv")
})

# =====================================================================
section("J. Routing direction check")
safely("J", {
  g0 <- make_graph(net, base_t)
  set.seed(16)
  smp <- sample(which(ok & is.finite(T0)), min(300, sum(ok & is.finite(T0))))
  ut <- unique(org$hosp_all)
  d_out <- igraph::distances(g0, v = unique(hex$vid[smp]), to = ut, mode = "out", algorithm = "dijkstra") / 60
  tf <- apply(d_out, 1, min)[match(hex$vid[smp], unique(hex$vid[smp]))]
  n30 <- rowSums(d_out <= 30)[match(hex$vid[smp], unique(hex$vid[smp]))]
  wtab(data.frame(measure = c("Sampled origins", "Max |forward - reverse search| nearest hospital (min)",
                              "Max |forward - reported| hospitals within 30 min"),
                  value = c(length(smp), max(abs(tf - T0[smp])), max(abs(n30 - hex$n_30min[smp])))),
       "16J_direction_check.csv")
})

# =====================================================================
section("K. Hospital isolation reconciliation")
safely("K", {
  hm <- hosp_h; hm$vid <- snap_to_network(hm, net)$vid
  ovp <- hex$vid[ok & pop > 0]
  res <- list()
  for (s in c("S2", "S3")) {
    g <- make_graph(net, base_t, fe[[s]] %in% TRUE)
    deg <- igraph::degree(g, v = hm$vid, mode = "in")
    uv <- unique(hm$vid)
    dmin <- apply(igraph::distances(g, v = uv, to = unique(ovp), mode = "in", algorithm = "dijkstra"), 1, min)
    unreach <- !is.finite(dmin[match(hm$vid, uv)])
    flooded <- deg == 0
    cos_o <- hm$vid %in% ovp
    shared <- duplicated(hm$vid) | duplicated(hm$vid, fromLast = TRUE)
    res[[s]] <- data.frame(scenario = s, facilities = nrow(hm), access_nodes = length(uv),
      flooded_facilities = sum(flooded), flooded_nodes = length(unique(hm$vid[flooded])),
      unreachable_facilities = sum(unreach), unreachable_nodes = length(unique(hm$vid[unreach])),
      both = sum(flooded & unreach), flooded_only = sum(flooded & !unreach), unreachable_only = sum(!flooded & unreach),
      flooded_only_with_origin_on_same_node = sum(flooded & !unreach & cos_o),
      facilities_sharing_node = sum(shared), origins_on_a_hospital_node = sum(ok & hex$vid %in% hm$vid),
      pop_on_a_hospital_node = sum(pop[ok & hex$vid %in% hm$vid]),
      emergency_flooded = sum(flooded & hm$emergency), emergency_unreachable = sum(unreach & hm$emergency))
  }
  wtab(do.call(rbind, res), "16K_isolation_reconciliation.csv")
})

# =====================================================================
section("L. Paired S2-S3 RWI contrast under alternative access nodes")
safely("L", {
  if (is.null(wards) || length(cut_rule) < 2) stop("wards বা অংশ C-এর ফল নেই")
  tile_share <- function(cr) {
    f <- ok & !is.na(hid)
    tapply(pop[f] * cr[f], hid[f], sum) / tapply(pop[f], hid[f], sum)
  }
  res <- list()
  for (rn in intersect(names(cut_rule$S2), names(cut_rule$S3))) {
    a <- tile_share(cut_rule$S2[[rn]]); b <- tile_share(cut_rule$S3[[rn]])
    d <- wards[wards$ward_id %in% names(a), ]
    d$diff <- as.numeric(a[d$ward_id] - b[d$ward_id])
    d$rwi <- rwi_of(d$ward_id)
    tp <- tapply(pop[ok & !is.na(hid)], hid[ok & !is.na(hid)], sum)
    d$pop_density_k <- as.numeric(tp[d$ward_id]) / (as.numeric(st_area(d)) / 1e6) / 1000
    d <- d[complete.cases(st_drop_geometry(d)[, c("diff", "rwi", "pop_density_k")]), ]
    lw <- nb2listw(poly2nb(d, queen = TRUE, snap = NB_SNAP_M), style = "W", zero.policy = TRUE)
    for (sp in list(c("M1", "diff ~ rwi"), c("M2", "diff ~ rwi + pop_density_k"))) {
      m <- lagsarlm(as.formula(sp[2]), data = d, listw = lw, zero.policy = TRUE)
      cf <- summary(m)$Coef
      res[[paste(rn, sp[1])]] <- data.frame(rule = rn, spec = sp[1], n = nrow(d), rwi = cf["rwi", 1], se = cf["rwi", 2], p = cf["rwi", 4])
    }
  }
  wtab(do.call(rbind, res), "16L_paired_contrast_alt_nodes.csv")
})

# =====================================================================
section("M. Sensitivity: cohorts, connectivity boundary and rank stability")
safely("M", {
  Tb <- hex$T_all_S2
  Lb <- ifelse(is.finite(T0) & is.finite(Tb), Tb - T0, NA)
  arterial <- e$highway %in% c("trunk", "trunk_link", "primary", "primary_link", "secondary", "secondary_link")
  T0c <- route(base_t, NULL, org$hosp_with_clinics)
  runs <- list(list("Base case (S2 closure)", T0, Tb),
               list("Clinics added", T0c, route(base_t, fe$S2 %in% TRUE, org$hosp_with_clinics)),
               list("Arterial speeds x 0.5", route(base_t / ifelse(arterial, 0.5, 1)), route(base_t / ifelse(arterial, 0.5, 1), fe$S2 %in% TRUE)))
  for (s in grep("^S2_p|^S2_tpi", names(fe), value = TRUE)) runs[[length(runs) + 1]] <- list(s, T0, route(base_t, fe[[s]] %in% TRUE))
  res <- lapply(runs, function(r) {
    Ta <- r[[2]]; Tv <- r[[3]]
    L <- ifelse(is.finite(Ta) & is.finite(Tv), Tv - Ta, NA)
    sh <- !is.na(L) & !is.na(Lb)
    cut_v <- ok & is.finite(Ta) & !is.finite(Tv); cut_b <- ok & hex$cut_all_S2 %in% TRUE
    data.frame(test = r[[1]], cohort_pop = sum(pop[!is.na(L)]), pop_hours_lost = sum(pop * L, na.rm = TRUE) / 60,
               mean_extra_cohort_min = sum(pop * L, na.rm = TRUE) / sum(pop[!is.na(L)]),
               cut_off_pop = sum(pop[cut_v]), newly_cut_vs_base = sum(pop[cut_v & !cut_b]), no_longer_cut_vs_base = sum(pop[cut_b & !cut_v]),
               shared_finite_hexagons = sum(sh), spearman_hex_loss_shared = if (sum(sh) > 2) cor(L[sh], Lb[sh], method = "spearman") else NA)
  })
  wtab(do.call(rbind, res), "16M_sensitivity_cohorts.csv")
})

# =====================================================================
section("N. Validation with spatial block and event bootstrap")
safely("N", {
  if (is.null(hs_all)) stop("hotspots.csv নেই")
  seg <- e[first, ]
  mids <- st_as_sf(seg, coords = c("mid_x", "mid_y"), crs = CRS_M)
  inside <- lengths(st_intersects(mids, st_union(city))) > 0
  seg <- seg[inside, ]; mids <- mids[inside, ]
  s2f <- fe$S2[first][inside] %in% TRUE
  fl <- mids[s2f, ]
  hit <- function(p) as.numeric(st_distance(p, fl[st_nearest_feature(p, fl), ], by_element = TRUE)) <= 150
  hh <- hit(hs_all)
  set.seed(42); u <- sample(nrow(seg), min(2000, nrow(seg)))
  hu <- hit(mids[u, ])
  blk <- function(p) { xy <- st_coordinates(p); paste(floor(xy[, 1] / BLOCK_M), floor(xy[, 2] / BLOCK_M)) }
  bh <- blk(hs_all); bu <- blk(mids[u, ])
  dt <- as.Date(hs_raw$date, tryFormats = c("%d-%m-%y", "%Y-%m-%d", "%d/%m/%Y"))
  o <- order(dt); ev <- integer(length(dt)); ev[o] <- cumsum(c(1, diff(dt[o]) > EVENT_GAP_DAYS))
  rs <- function(x, g) { ub <- unique(g); s <- sample(ub, length(ub), replace = TRUE); unlist(lapply(s, function(b) x[g == b])) }
  set.seed(161)
  b_block <- replicate(N_BOOT, mean(rs(hh, bh)) / mean(rs(hu, bu)))
  b_event <- replicate(N_BOOT, mean(rs(hh, ev)) / mean(sample(hu, replace = TRUE)))
  wtab(data.frame(measure = c("Sampling unit", "Hotspots within 150 m of S2 road", "Hotspots (n)", "Control segments (n)",
                              "Control hit rate", "Controls that are themselves S2-flooded (%)", "Ratio",
                              "Block bootstrap 95% low", "Block bootstrap 95% high", "Hotspot blocks", "Control blocks",
                              "Event bootstrap 95% low", "Event bootstrap 95% high", "Events"),
                  value = c("undirected graph segment with midpoint inside the city", sum(hh), length(hh), length(hu),
                            round(mean(hu), 4), round(100 * mean(s2f[u]), 2), round(mean(hh) / mean(hu), 3),
                            round(quantile(b_block, 0.025, na.rm = TRUE), 3), round(quantile(b_block, 0.975, na.rm = TRUE), 3),
                            length(unique(bh)), length(unique(bu)),
                            round(quantile(b_event, 0.025, na.rm = TRUE), 3), round(quantile(b_event, 0.975, na.rm = TRUE), 3),
                            max(ev))), "16N_validation_block_bootstrap.csv")
})

# =====================================================================
section("O. Hospitals: city vs buffer, multiple gates")
safely("O", {
  hin <- lengths(st_intersects(hosp_h, st_union(city))) > 0
  sn <- snap_to_network(hosp_h, net)
  wtab(data.frame(group = c("Hospitals", "Emergency hospitals", "Clinics"),
                  inside_city = c(sum(hin), sum(hin & hosp_h$emergency), sum(lengths(st_intersects(hosp[hosp$type != "hospital", ], st_union(city))) > 0)),
                  in_2km_buffer = c(sum(!hin), sum(!hin & hosp_h$emergency), sum(lengths(st_intersects(hosp[hosp$type != "hospital", ], st_union(city))) == 0)),
                  median_snap_m = c(median(sn$snap_m), median(sn$snap_m[hosp_h$emergency]), NA),
                  max_snap_m = c(max(sn$snap_m), max(sn$snap_m[hosp_h$emergency]), NA)), "16O_hospitals_city_buffer.csv")
  vin <- net$vertices[net$vertices$in_net, ]
  vs <- st_as_sf(vin, coords = c("x", "y"), crs = CRS_M)
  res <- list()
  for (r in c(0, GATE_RADII_M)) {
    gates <- function(h) unique(c(snap_to_network(h, net)$vid, if (r > 0) vin$vid[unlist(st_is_within_distance(h, vs, dist = r))]))
    ta <- gates(hosp_h); te <- gates(hosp_h[hosp_h$emergency, ])
    T0g <- route(base_t, NULL, ta); T0ge <- route(base_t, NULL, te)
    row <- data.frame(gate_rule = if (r == 0) "single nearest node" else sprintf("all nodes within %d m", r),
                      gate_nodes = length(ta), dry_mean_min = weighted.mean(T0g[ok & is.finite(T0g)], pop[ok & is.finite(T0g)]),
                      dry_mean_emergency_min = weighted.mean(T0ge[ok & is.finite(T0ge)], pop[ok & is.finite(T0ge)]))
    for (s in c("S2", "S3")) {
      f <- fe[[s]] %in% TRUE
      mc <- metrics(route(base_t, f, ta), T0g, ""); ms <- metrics(route(slow_t(f), NULL, ta), T0g, "")
      row[[paste0(s, "_closure_cut_off_pop")]] <- mc$pop_cut_off
      row[[paste0(s, "_closure_pop_hours")]] <- mc$pop_hours_lost
      row[[paste0(s, "_slow_mean_extra_min")]] <- ms$mean_extra_min
    }
    res[[as.character(r)]] <- row
  }
  wtab(do.call(rbind, res), "16O_hospital_gates.csv")
})

writeLines(capture.output(sessionInfo()), p_tab("16_sessionInfo.txt"))
message(sprintf("\n16 finished in %.1f min", as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
