# =====================================================================
# 13_revision_analyses.R  —  Reviewer-এর প্রশ্নের জন্য বাড়তি হিসাব
# ---------------------------------------------------------------------
# চালানোর আগে 01-12 নতুন করে চালানো থাকতে হবে (CLIP_POP_TO_CITY = TRUE)।
# প্রতিটা অংশ আলাদা CSV লেখে: outputs/tables/13_*.csv
# কোনো অংশ data না পেলে সেটা বাদ দিয়ে বাকিগুলো চলে।
#
#   A. Network: SCC-তে কী বাদ গেল, hexagon-এর মাপ, বাদ পড়া origin
#   B. Cut-off origin-এর বিকল্প access node
#   C. S2 rule: elevation, TPI আর overlap (km); midpoint বনাম রাস্তা বরাবর
#   D. Bridge/crossing exemption: কারণ অনুযায়ী km, structure-only ও 30 m
#   E. Residual speed (10%, 25%, 50%)
#   F. Slow variant-এর sensitivity (Table 8-এর সঙ্গী)
#   G. S3 buffer (100/200/300 m)
#   H. 30-min outcome দুই সংজ্ঞায়, S1 শূন্য প্রভাব যাচাই
#   I. Slow বনাম closure একই cohort-এ
#   J. Gini একই cohort-এ, extra time-এর concentration curve
#   K. Hospital isolation overlap, DMCH-এর ভূমিকা
#   L. Clinic যোগে কতজন reconnect
#   M. Critical link: 201-400 candidate, worked example, বাকি cut-off-এর ভাগ
#   N. Hotspot validation: CI, length-weighted, road-class matched
#   O. সমান দৈর্ঘ্যে S2 বনাম S3 তুলনা
#   P. 2 km buffer যথেষ্ট কি না
# =====================================================================
source("scripts/00_config.R")
t_start <- Sys.time()

net  <- readRDS(p_proc("network.rds"))
org  <- readRDS(p_proc("origins.rds"))
fe   <- readRDS(p_proc("flood_edges.rds"))
hex  <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
hosp <- st_read(p_proc("hospitals.gpkg"), quiet = TRUE)
city <- st_read(p_proc("city.gpkg"), quiet = TRUE)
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

# প্রতিটা hexagon থেকে নিকটতম target পর্যন্ত সময় (রাস্তা নেই এমন hexagon = NA)
route <- function(time_s = base_t, closed = NULL, targets = org$hosp_all) {
  g <- make_graph(net, time_s, closed)
  ifelse(ok, time_to_nearest(g, hex$vid, targets), NA)
}
slow_t <- function(f, factor = SLOW_FACTOR, speed = SPEED_FACTOR["mid"]) edge_time_s(e, speed, f, factor)
metrics <- function(T1, T0, label) {
  cut <- is.finite(T0) & !is.finite(T1)
  L <- ifelse(is.finite(T0) & is.finite(T1), T1 - T0, NA)
  data.frame(test = label,
             mean_extra_min = sum(pop * L, na.rm = TRUE) / sum(pop[!is.na(L)]),
             pop_hours_lost = sum(pop * L, na.rm = TRUE) / 60,
             pop_cut_off = sum(pop[cut]), cut_off_pct = 100 * sum(pop[cut]) / P,
             reach_over30_pct_of_all = 100 * sum(pop[ok & is.finite(T1) & T1 > 30]) / P,
             unable_within30_pct_of_all = 100 * sum(pop[ok & (!is.finite(T1) | T1 > 30)]) / P)
}
T0  <- hex$T_all_S0
T0e <- hex$T_emg_S0

# ---- RWI quintile (08-এর মতো, tile-এর জনসংখ্যা দিয়ে) -----------------
tile <- NULL
safely("RWI tiles", {
  wards <- st_read(p_raw("wards.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
  wards$ward_id <- as.character(wards$ward_id)
  attrs <- read_csv(p_raw("ward_attributes.csv"), show_col_types = FALSE, col_types = cols(ward_id = "c"))
  cent <- suppressWarnings(st_centroid(hex))
  hid <- wards$ward_id[as.integer(sapply(st_intersects(cent, wards), function(x) x[1]))]
  tp <- tapply(pop[ok & !is.na(hid)], hid[ok & !is.na(hid)], sum)
  tr <- attrs$rwi[match(names(tp), attrs$ward_id)]
  keep <- !is.na(tr); tp <- tp[keep]; tr <- tr[keep]
  o <- order(tr); cp <- cumsum(tp[o]) / sum(tp)
  q <- integer(length(tp)); q[o] <- pmin(5, ceiling(cp * 5 - 1e-9))
  tile <<- data.frame(ward_id = hid, q = q[match(hid, names(tp))])
})
q_ratio <- function(x) {
  if (is.null(tile)) return(NA)
  f <- ok & !is.na(tile$q)
  d <- data.frame(id = tile$ward_id[f], q = tile$q[f], x = x[f], w = pop[f])
  tm <- do.call(rbind, lapply(split(d, d$id), function(z) {
    g <- is.finite(z$x)
    data.frame(q = z$q[1], w = sum(z$w), x = if (any(g)) sum(z$x[g] * z$w[g]) / sum(z$w[g]) else NA)
  }))
  tm <- tm[!is.na(tm$x), ]
  m <- sapply(1:5, function(k) { z <- tm[tm$q == k, ]; sum(z$x * z$w) / sum(z$w) })
  m[1] / m[5]
}
with_q <- function(m, Ts, Tc, T0) {
  Ls <- ifelse(is.finite(T0) & is.finite(Ts), Ts - T0, NA)
  m$q1_q5_slow_extra <- q_ratio(Ls)
  m$q1_q5_cut_off <- q_ratio(as.numeric(is.finite(T0) & !is.finite(Tc)))
  m
}

# =====================================================================
section("A. Network, hexagons, excluded origins")
safely("A", {
  out <- list()
  if (!is.null(net$edges_all)) {
    ea <- net$edges_all; fa <- !duplicated(ea$seg_id)
    v <- net$vertices
    vs_all <- st_as_sf(v, coords = c("x", "y"), crs = CRS_M)
    near_any <- function(pts) v$vid[st_nearest_feature(pts, vs_all)]
    h_any <- near_any(hosp)
    cent <- suppressWarnings(st_centroid(hex))
    o_any <- near_any(cent)
    outside_o <- ok & !v$in_net[o_any]
    # পুরো directed graph-এ (SCC ছাড়া) একই origin থেকে hospital পর্যন্ত সময়
    ga <- igraph::make_graph(rbind(ea$from, ea$to), n = nrow(v), directed = TRUE)
    igraph::E(ga)$weight <- edge_time_s(ea, SPEED_FACTOR["mid"])
    hmain <- hosp$type == "hospital"
    Tfull <- time_to_nearest(ga, o_any, h_any[hmain])
    out <- data.frame(
      measure = c("Vertices (all)", "Vertices outside largest SCC", "Road km (all)", "Road km outside SCC",
                  "Hospitals whose nearest vertex is outside SCC", "Origins (with road) whose nearest vertex is outside SCC",
                  "Population of those origins", "Of those, reach a hospital on the full graph",
                  "Population of origins reaching a hospital on full graph but not counted in SCC",
                  "Mean dry time on full graph for those origins (min)"),
      value = c(nrow(v), sum(!v$in_net), sum(ea$len_m[fa]) / 1000,
                sum(ea$len_m[fa]) / 1000 - km(rep(TRUE, nrow(e))),
                sum(!v$in_net[h_any[hmain]]), sum(outside_o), sum(pop[outside_o]),
                sum(outside_o & is.finite(Tfull)),
                sum(pop[outside_o & is.finite(Tfull)]),
                if (any(outside_o & is.finite(Tfull))) weighted.mean(Tfull[outside_o & is.finite(Tfull)], pop[outside_o & is.finite(Tfull)]) else NA))
  } else {
    message("  network.rds-এ edges_all নেই। 02_roads.R নতুন version দিয়ে আবার চালান।")
  }
  # hexagon geometry: st_make_grid-এর cellsize = পাশাপাশি দুই কেন্দ্রের দূরত্ব (flat-to-flat)
  A <- as.numeric(st_area(hex[1, ]))
  side <- sqrt(2 * A / (3 * sqrt(3)))
  hx <- data.frame(measure = c("Hexagon area (m2)", "Hexagon side (m)", "Hexagon flat-to-flat width = centre spacing (m)",
                               "Hexagons (all)", "Hexagons excluded (no road within 500 m)",
                               "Population excluded", "Population excluded (%)",
                               "Mean origin snap distance (m)", "95th percentile snap distance (m)"),
                   value = c(A, side, sqrt(3) * side, nrow(hex), sum(!ok), sum(pop[!ok]),
                             100 * sum(pop[!ok]) / sum(pop), mean(hex$snap_m[ok]),
                             quantile(hex$snap_m[ok], 0.95)))
  wtab(rbind(if (is.data.frame(out)) out, hx), "13A_network_hexagons.csv")
})

# =====================================================================
section("B. Alternative access nodes for cut-off origins")
safely("B", {
  vin <- net$vertices[net$vertices$in_net, ]
  vs <- st_as_sf(vin, coords = c("x", "y"), crs = CRS_M)
  cent <- suppressWarnings(st_centroid(hex))
  res <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    cutv <- hex[[paste0("cut_all_", s)]] %in% TRUE
    if (!any(cutv)) next
    g <- make_graph(net, base_t, fe[[s]] %in% TRUE)
    for (r in c(250, 500)) {
      nb <- st_is_within_distance(cent[cutv, ], vs, dist = r)
      cand_v <- unique(vin$vid[unlist(nb)])
      tt <- setNames(time_to_nearest(g, cand_v, org$hosp_all), cand_v)
      alt <- sapply(nb, function(ix) any(is.finite(tt[as.character(vin$vid[ix])])))
      res[[paste(s, r)]] <- data.frame(scenario = s, radius_m = r, cut_off_hexagons = sum(cutv),
                                       cut_off_pop = sum(pop[cutv]),
                                       hexagons_with_connected_alt_node = sum(alt),
                                       pop_with_connected_alt_node = sum(pop[cutv][alt]),
                                       pct_of_cut_off_pop = 100 * sum(pop[cutv][alt]) / sum(pop[cutv]))
    }
  }
  wtab(do.call(rbind, res), "13B_alt_access_nodes.csv")
})

# =====================================================================
section("C. S2 rule components and midpoint check")
safely("C", {
  sg <- data.frame(seg = e$seg_id[first], len = e$len_m[first], elev = fe$elev[first], tpi = fe$tpi[first],
                   S2 = fe$S2[first] %in% TRUE, raw = fe$raw_S2[first] %in% TRUE,
                   x1 = e$x1[first], y1 = e$y1[first], x2 = e$x2[first], y2 = e$y2[first],
                   mx = e$mid_x[first], my = e$mid_y[first])
  th  <- quantile(sg$elev, S2_LOW_PERCENTILE, na.rm = TRUE)
  o <- order(sg$elev); okk <- !is.na(sg$elev[o])
  th_len <- sg$elev[o][okk][which(cumsum(sg$len[o][okk]) / sum(sg$len[o][okk]) >= S2_LOW_PERCENTILE)[1]]
  E <- sg$elev <= th & !is.na(sg$elev); Tt <- sg$tpi <= -S2_TPI_DEPTH_M & !is.na(sg$tpi)
  inside <- lengths(st_intersects(st_as_sf(sg, coords = c("mx", "my"), crs = CRS_M), st_union(city))) > 0
  kmv <- function(f) sum(sg$len[f]) / 1000
  comp <- data.frame(
    measure = c("Threshold, count of segments (m)", "Threshold if weighted by length (m)",
                "Segments used for percentile (undirected, incl. 2 km buffer)",
                "S2 total (km)", "Elevation rule only (km)", "TPI rule only (km)", "Both rules (km)",
                "S2 km with midpoint in the 2 km buffer (outside city)",
                "Exempted before routing (km, all reasons)"),
    value = c(th, th_len, sum(!is.na(sg$elev)), kmv(sg$S2), kmv(sg$S2 & E & !Tt), kmv(sg$S2 & Tt & !E),
              kmv(sg$S2 & E & Tt), kmv(sg$S2 & !inside), kmv(sg$raw & !sg$S2)))
  wtab(comp, "13C_s2_rule_components.csv")

  dem_files <- list.files(p_raw("fabdem"), pattern = "\\.tif$", full.names = TRUE)
  if (length(dem_files) == 0) stop("FABDEM নেই")
  study_area <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
  dem <- if (length(dem_files) == 1) rast(dem_files) else vrt(dem_files)
  dem <- crop(dem, ext(project(vect(study_area), crs(dem))) * 1.05)
  dem <- project(dem, paste0("EPSG:", CRS_M), res = 30, method = "bilinear")
  n <- pmax(1, floor(sg$len / SAMPLE_STEP_M))
  id <- rep(seq_len(nrow(sg)), n)
  k <- sequence(n); fr <- (k - 0.5) / n[id]
  px <- sg$x1[id] + fr * (sg$x2[id] - sg$x1[id]); py <- sg$y1[id] + fr * (sg$y2[id] - sg$y1[id])
  z <- terra::extract(dem, vect(cbind(px, py), crs = paste0("EPSG:", CRS_M)), ID = FALSE)[, 1]
  share_low <- as.numeric(tapply(z <= th, id, mean, na.rm = TRUE))
  E_len <- share_low >= 0.5 & !is.na(share_low)
  mp <- data.frame(measure = c("Sample points", "Segments longer than 2 x step (n)",
                               "Elevation rule, midpoint (km)", "Elevation rule, >= 50% of sampled length (km)",
                               "Both (km)", "Midpoint only (km)", "Sampling only (km)",
                               "Agreement (% of km flagged by either)"),
                   value = c(length(z), sum(sg$len > 2 * SAMPLE_STEP_M), kmv(E), kmv(E_len), kmv(E & E_len),
                             kmv(E & !E_len), kmv(E_len & !E), 100 * kmv(E & E_len) / kmv(E | E_len)))
  wtab(mp, "13C_midpoint_vs_sampling.csv")
})

# =====================================================================
section("D. Bridge and crossing exemptions")
safely("D", {
  rows <- list(); runs <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    raw <- fe[[paste0("raw_", s)]] %in% TRUE
    rows[[s]] <- data.frame(scenario = s,
      km_before_exemption = km(raw), km_after = km(fe[[s]]),
      km_exempt_bridge_tag = km(raw & fe$fix_bridge),
      km_exempt_crossing_60m_only = km(raw & fe$fix_cross & !fe$fix_bridge),
      km_exempt_verified_culvert = km(raw & fe$fix_manual & !fe$fix_bridge & !fe$fix_cross))
    vars <- list(base = fe[[s]] %in% TRUE)
    for (r in CROSSING_TEST_M) {
      nm <- if (r == 0) "structure_only" else sprintf("crossing_%dm", r)
      vars[[nm]] <- raw & !(fe$fix_bridge | fe$fix_manual | (r > 0 & fe$dist_cross_m <= r))
    }
    for (v in names(vars)) {
      f <- vars[[v]]
      m <- metrics(route(slow_t(f)), T0, paste(s, v, "slow"))
      mc <- metrics(route(base_t, f), T0, paste(s, v, "closure"))
      sq <- sapply(c("504809140", "149329827"), function(w) km(f & e$way_id == w))
      runs[[paste(s, v)]] <- data.frame(scenario = s, variant = v, flooded_km = km(f),
                                        slow_mean_extra_min = m$mean_extra_min, slow_pop_hours = m$pop_hours_lost,
                                        closure_cut_off_pct = mc$cut_off_pct, closure_pop_hours = mc$pop_hours_lost,
                                        km_flooded_way_504809140 = sq[1], km_flooded_way_149329827 = sq[2])
    }
  }
  wtab(do.call(rbind, rows), "13D_exemption_by_reason.csv")
  wtab(do.call(rbind, runs), "13D_exemption_tests.csv")
})

# =====================================================================
section("E. Residual speed")
safely("E", {
  res <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    f <- fe[[s]] %in% TRUE
    for (k in sort(unique(c(SLOW_TEST, SLOW_FACTOR)))) {
      ts <- slow_t(f, k)
      m <- metrics(route(ts), T0, sprintf("%s slow %.0f%%", s, 100 * k))
      Te <- route(ts, targets = org$hosp_emg)
      m$emg_over30_pct_of_all <- 100 * sum(pop[ok & is.finite(Te) & Te > 30]) / P
      m$emg_pop_hours_lost <- sum(pop * ifelse(is.finite(T0e) & is.finite(Te), Te - T0e, 0), na.rm = TRUE) / 60
      res[[length(res) + 1]] <- m
    }
  }
  wtab(do.call(rbind, res), "13E_residual_speed.csv")
})

# =====================================================================
section("F. Slow-variant sensitivity")
safely("F", {
  f2 <- fe$S2 %in% TRUE
  Lb <- hex$L_all_S2_slow
  arterial <- e$highway %in% c("trunk", "trunk_link", "primary", "primary_link", "secondary", "secondary_link")
  sp <- function(L) { g <- !is.na(L) & !is.na(Lb); cor(L[g], Lb[g], method = "spearman") }
  run1 <- function(label, t_dry, t_fl, targets = org$hosp_all) {
    a <- route(t_dry, targets = targets); b <- route(t_fl, targets = targets)
    m <- metrics(b, a, label); m$spearman_vs_base <- sp(ifelse(is.finite(a) & is.finite(b), b - a, NA)); m
  }
  res <- list(
    run1("Base case", base_t, slow_t(f2)),
    run1("All speeds x 0.6", edge_time_s(e, 0.6), edge_time_s(e, 0.6, f2, SLOW_FACTOR)),
    run1("All speeds x 1.5", edge_time_s(e, 1.5), edge_time_s(e, 1.5, f2, SLOW_FACTOR)),
    run1("Arterial speeds x 0.5", base_t / ifelse(arterial, 0.5, 1),
         edge_time_s(e, 1, f2, SLOW_FACTOR) / ifelse(arterial, 0.5, 1)),
    run1("Clinics added", base_t, slow_t(f2), org$hosp_with_clinics))
  for (s in grep("^S2_p|^S2_tpi", names(fe), value = TRUE))
    res[[length(res) + 1]] <- run1(s, base_t, slow_t(fe[[s]] %in% TRUE))
  wtab(do.call(rbind, res), "13F_slow_sensitivity.csv")
})

# =====================================================================
section("G. S3 buffer")
safely("G", {
  res <- list()
  for (s in intersect(c("S3_r100", "S3", "S3_r300"), names(fe))) {
    f <- fe[[s]] %in% TRUE
    Ts <- route(slow_t(f)); Tc <- route(base_t, f)
    ms <- metrics(Ts, T0, paste(s, "slow")); mc <- metrics(Tc, T0, paste(s, "closure"))
    res[[s]] <- with_q(data.frame(scenario = s, flooded_km = km(f),
                                  slow_mean_extra_min = ms$mean_extra_min, slow_pop_hours = ms$pop_hours_lost,
                                  closure_pop_cut_off = mc$pop_cut_off, closure_cut_off_pct = mc$cut_off_pct,
                                  closure_pop_hours = mc$pop_hours_lost), Ts, Tc, T0)
  }
  wtab(do.call(rbind, res), "13G_s3_buffers.csv")
})

# =====================================================================
section("H. 30-minute outcomes (two definitions) and S1 check")
safely("H", {
  res <- list()
  for (k in c("all", "emg")) {
    t0 <- hex[[paste0("T_", k, "_S0")]]
    for (s in sub(paste0("^T_", k, "_"), "", grep(paste0("^T_", k, "_"), names(hex), value = TRUE))) {
      t1 <- hex[[paste0("T_", k, "_", s)]]
      reach <- ok & is.finite(t1)
      L <- ifelse(is.finite(t0) & is.finite(t1), t1 - t0, NA)
      res[[paste(k, s)]] <- data.frame(
        destination = ifelse(k == "all", "any hospital", "emergency hospital"), scenario = s,
        residents_all = P, residents_reachable = sum(pop[reach]),
        reachable_over30 = sum(pop[reach & t1 > 30]),
        reachable_over30_pct_of_reachable = 100 * sum(pop[reach & t1 > 30]) / sum(pop[reach]),
        reachable_over30_pct_of_all = 100 * sum(pop[reach & t1 > 30]) / P,
        cut_off = sum(pop[ok & !is.finite(t1)]),
        unable_within30_pct_of_all = 100 * sum(pop[ok & (!is.finite(t1) | t1 > 30)]) / P,
        mean_extra_min = if (s == "S0") 0 else sum(pop * L, na.rm = TRUE) / sum(pop[!is.na(L)]),
        max_extra_min = if (s == "S0") 0 else max(L, na.rm = TRUE),
        hexagons_with_any_change = if (s == "S0") 0 else sum(abs(L) > 1e-9, na.rm = TRUE))
    }
  }
  wtab(do.call(rbind, res), "13H_threshold_outcomes.csv")
  if ("S1" %in% names(fe) && !all(is.na(fe$S1))) {
    f1 <- fe$S1 %in% TRUE
    g0 <- make_graph(net, base_t)
    on_route <- edge_pop_flow(g0, hex$vid[ok], org$hosp_all, pop[ok]) > 0
    on_route_e <- edge_pop_flow(g0, hex$vid[ok], org$hosp_emg, pop[ok]) > 0
    wtab(data.frame(measure = c("S1 flooded segments (undirected)", "S1 flooded OSM ways", "S1 flooded road km",
                                "S1 segments on a dry-day route to the nearest hospital",
                                "S1 segments on a dry-day route to the nearest emergency hospital"),
                    value = c(sum(f1 & first), length(unique(e$way_id[f1])), km(f1),
                              sum(f1 & first & on_route), sum(f1 & first & on_route_e))),
         "13H_s1_exposure.csv")
  }
})

# =====================================================================
section("I. Slow vs closure on the same residents")
safely("I", {
  res <- list()
  for (k in c("all", "emg")) for (s in c("S2", "S3")) {
    t0 <- hex[[paste0("T_", k, "_S0")]]; tc <- hex[[paste0("T_", k, "_", s)]]
    ts <- hex[[paste0("T_", k, "_", s, "_slow")]]
    if (is.null(tc) || is.null(ts)) next
    co <- ok & is.finite(t0) & is.finite(tc)
    res[[paste(k, s)]] <- data.frame(destination = k, scenario = s, cohort_pop = sum(pop[co]),
      mean_extra_closure = weighted.mean(tc[co] - t0[co], pop[co]),
      mean_extra_slow_same_cohort = weighted.mean(ts[co] - t0[co], pop[co]),
      mean_extra_slow_all = weighted.mean((ts - t0)[ok & is.finite(ts) & is.finite(t0)], pop[ok & is.finite(ts) & is.finite(t0)]),
      hexagons_closure_shorter_than_slow = sum(co & tc < ts - 1e-6))
  }
  wtab(do.call(rbind, res), "13I_paired_slow_closure.csv")
})

# =====================================================================
section("J. Gini on a fixed cohort and loss concentration")
safely("J", {
  res <- list(); conc <- list()
  for (s in c("S2_slow", "S2", "S3_slow", "S3")) {
    t1 <- hex[[paste0("T_all_", s)]]; if (is.null(t1)) next
    co <- ok & is.finite(T0) & is.finite(t1)
    res[[s]] <- data.frame(scenario = s, cohort_pop = sum(pop[co]),
                           gini_dry_all = weighted_gini(T0[ok & is.finite(T0)], pop[ok & is.finite(T0)]),
                           gini_dry_cohort = weighted_gini(T0[co], pop[co]),
                           gini_flood_cohort = weighted_gini(t1[co], pop[co]),
                           top10pct_share_of_extra_time = NA, top1pct_share_of_extra_time = NA)
    if (grepl("_slow$", s)) {
      L <- (t1 - T0)[co]; w <- pop[co]; o <- order(-L)
      cs <- data.frame(scenario = s, pop_share = c(0, cumsum(w[o]) / sum(w)),
                       loss_share = c(0, cumsum((w * L)[o]) / sum(w * L)))
      res[[s]]$top10pct_share_of_extra_time <- approx(cs$pop_share, cs$loss_share, xout = 0.10)$y
      res[[s]]$top1pct_share_of_extra_time <- approx(cs$pop_share, cs$loss_share, xout = 0.01)$y
      conc[[s]] <- cs[unique(round(seq(1, nrow(cs), length.out = min(nrow(cs), 500)))), ]
    }
  }
  wtab(do.call(rbind, res), "13J_gini_fixed_cohort.csv")
  cc <- do.call(rbind, conc)
  wtab(cc, "13J_loss_concentration.csv")
  cc$scenario <- ifelse(cc$scenario == "S2_slow", "S2 (terrain), slowed", "S3 (waterlogging), slowed")
  g <- ggplot(cc, aes(100 * pop_share, 100 * loss_share, linetype = scenario)) +
    geom_abline(slope = 1, intercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_vline(xintercept = 10, colour = "grey80", linewidth = 0.3) +
    geom_line(linewidth = 0.7) + coord_equal(xlim = c(0, 100), ylim = c(0, 100)) +
    labs(x = "Residents ranked by extra travel time, largest first (%)",
         y = "Cumulative share of total extra travel time (%)", linetype = NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  save_map(g, "13J_loss_concentration.png", w = 5.5, h = 5.5)
})

# =====================================================================
section("K. Hospital isolation and the DMCH case")
safely("K", {
  iso <- read_csv(p_tab("07_hospitals_isolated_list.csv"), show_col_types = FALSE)
  if (nrow(iso) == 0) iso <- data.frame(scenario = "none", name = NA, on_fully_flooded_road = FALSE, unreachable_from_any_origin = FALSE)
  ov <- do.call(rbind, lapply(split(iso, iso$scenario), function(d) data.frame(
    scenario = d$scenario[1], on_flooded_road_only = sum(d$on_fully_flooded_road & !d$unreachable_from_any_origin),
    unreachable_only = sum(!d$on_fully_flooded_road & d$unreachable_from_any_origin),
    both = sum(d$on_fully_flooded_road & d$unreachable_from_any_origin))))
  hm <- hosp[hosp$type == "hospital", ]; hm$vid <- snap_to_network(hm, net)$vid
  ov$hospitals_sharing_a_vertex <- sum(duplicated(hm$vid) | duplicated(hm$vid, fromLast = TRUE))
  ov$pop_zero_length_dry_trip <- sum(pop[ok & T0 == 0])
  wtab(ov, "13K_hospital_isolation_overlap.csv")
  dm <- which(grepl("dhaka medical college", tolower(hm$name)) & hm$emergency)
  if (length(dm) > 0 && "T_emg_S3_slow" %in% names(hex)) {
    g0 <- make_graph(net, base_t)
    uv <- unique(hex$vid)
    d0 <- as.numeric(igraph::distances(g0, v = hm$vid[dm[1]], to = uv, mode = "in"))[match(hex$vid, uv)] / 60
    nearest_dm <- ok & is.finite(T0e) & abs(d0 - T0e) < 1e-6
    Le <- ifelse(is.finite(T0e) & is.finite(hex$T_emg_S3_slow), hex$T_emg_S3_slow - T0e, NA)
    La <- hex$L_all_S3_slow
    wtab(data.frame(
      measure = c("Residents whose nearest emergency hospital is DMCH (dry)",
                  "Their share of emergency PH lost under S3 slow (%)",
                  "Their mean extra time to emergency care, S3 slow (min)",
                  "Mean extra time to emergency care, all other residents (min)",
                  "Emergency PH / any-hospital PH, S3 slow",
                  "DMCH on fully flooded road in S3", "DMCH unreachable from any origin in S3"),
      value = c(sum(pop[nearest_dm]),
                100 * sum((pop * Le)[nearest_dm], na.rm = TRUE) / sum(pop * Le, na.rm = TRUE),
                weighted.mean(Le[nearest_dm & !is.na(Le)], pop[nearest_dm & !is.na(Le)]),
                weighted.mean(Le[!nearest_dm & !is.na(Le) & ok], pop[!nearest_dm & !is.na(Le) & ok]),
                sum(pop * Le, na.rm = TRUE) / sum(pop * La, na.rm = TRUE),
                any(iso$scenario == "S3" & grepl("dhaka medical college", tolower(iso$name)) & iso$on_fully_flooded_road),
                any(iso$scenario == "S3" & grepl("dhaka medical college", tolower(iso$name)) & iso$unreachable_from_any_origin))),
      "13K_dmch.csv")
  }
})

# =====================================================================
section("L. Clinics and reconnection")
safely("L", {
  res <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    f <- fe[[s]] %in% TRUE
    Th <- route(base_t, f); Tc <- route(base_t, f, org$hosp_with_clinics)
    T0c <- route(base_t, NULL, org$hosp_with_clinics)
    res[[s]] <- data.frame(scenario = s, cut_off_hospitals_only = sum(pop[ok & is.finite(T0) & !is.finite(Th)]),
                           cut_off_with_clinics = sum(pop[ok & is.finite(T0c) & !is.finite(Tc)]),
                           reconnected_by_clinics = sum(pop[ok & !is.finite(Th) & is.finite(Tc)]),
                           hexagons_reconnected = sum(ok & !is.finite(Th) & is.finite(Tc)))
  }
  wtab(do.call(rbind, res), "13L_clinic_reconnection.csv")
})

# =====================================================================
section("M. Critical links: extra candidates, worked example, remaining cut-off")
safely("M", {
  ov <- hex$vid[ok]; popk <- pop[ok]
  g0 <- make_graph(net, base_t)
  flow <- edge_pop_flow(g0, ov, org$hosp_all, popk)
  ph_of <- function(t_new, t_ref) { f <- is.finite(t_ref) & is.finite(t_new); sum(popk[f] * (t_ref[f] - t_new[f])) / 60 }
  ext <- list(); ex <- list(); part <- list()
  for (s in intersect(c("S2", "S3"), names(fe))) {
    F <- fe[[s]] %in% TRUE
    cache <- p_proc(paste0("09_cache_", s, ".rds"))
    if (!file.exists(cache)) { message("  ", cache, " নেই; আগে 09 চালান।"); next }
    cand <- readRDS(cache)$cand
    T_f <- hex[[paste0("T_all_", s)]][ok]; T_0 <- T0[ok]
    PH_total <- ph_of(T_0, T_f); cut_total <- sum(popk[!is.finite(T_f)])
    all_c <- aggregate(cbind(flow = flow[F]), by = list(way_id = e$way_id[F]), FUN = max)
    all_c <- all_c[order(-all_c$flow), ]; all_c <- all_c[all_c$flow > 0, ]
    extra <- head(all_c[!all_c$way_id %in% cand$way_id, ], N_CANDIDATE_EXTRA)
    extra$ph_recovered <- NA; extra$pop_reconnected <- NA
    message(sprintf("  %s: testing %d extra candidates ...", s, nrow(extra)))
    for (k in seq_len(nrow(extra))) {
      T_r <- time_to_nearest(make_graph(net, base_t, F & e$way_id != extra$way_id[k]), ov, org$hosp_all)
      extra$ph_recovered[k] <- ph_of(T_r, T_f); extra$pop_reconnected[k] <- sum(popk[!is.finite(T_f) & is.finite(T_r)])
    }
    tenth_ph <- sort(cand$ph_recovered, decreasing = TRUE)[min(10, nrow(cand))]
    tenth_rc <- sort(cand$pop_reconnected, decreasing = TRUE)[min(10, nrow(cand))]
    ext[[s]] <- data.frame(scenario = s, flooded_ways_with_dry_flow = nrow(all_c), candidates_main = nrow(cand),
                           candidates_extra_tested = nrow(extra),
                           extra_entering_top10_by_ph = sum(extra$ph_recovered > tenth_ph),
                           extra_entering_top10_by_reconnect = sum(extra$pop_reconnected > tenth_rc),
                           best_extra_ph = max(c(0, extra$ph_recovered)), tenth_main_ph = tenth_ph,
                           best_extra_reconnect = max(c(0, extra$pop_reconnected)), tenth_main_reconnect = tenth_rc)
    write_csv(extra, p_tab(paste0("13M_extra_candidates_", s, ".csv")))
    # worked example (S2 rank-1 road)
    w <- if (s == "S2") "504809140" else cand$way_id[which.max(cand$ph_recovered)]
    T_r <- time_to_nearest(make_graph(net, base_t, F & e$way_id != w), ov, org$hosp_all)
    co <- is.finite(T_f) & is.finite(T_r)
    ben <- co & (T_f - T_r) > 1e-9
    ex[[s]] <- data.frame(scenario = s, way_id = w, PH_lost_closure = PH_total,
                          PH_after_restoring = sum(popk[co] * (T_r[co] - T_0[co])) / 60,
                          PH_recovered = ph_of(T_r, T_f), PH_recovered_pct = 100 * ph_of(T_r, T_f) / PH_total,
                          residents_with_shorter_trip = sum(popk[ben]),
                          mean_saving_min_among_them = if (any(ben)) weighted.mean((T_f - T_r)[ben], popk[ben]) else 0,
                          newly_reconnected = sum(popk[!is.finite(T_f) & is.finite(T_r)]),
                          cut_off_total = cut_total)
    # residents still cut off after restoring the top-10 reconnection set
    top <- cand$way_id[order(-cand$pop_reconnected, -cand$ph_recovered)][1:min(10, nrow(cand))]
    T_10 <- time_to_nearest(make_graph(net, base_t, F & !(e$way_id %in% top)), ov, org$hosp_all)
    closed <- F & !(e$way_id %in% top)
    inc_dry <- tabulate(c(e$from[!closed], e$to[!closed]), nbins = nrow(net$vertices)) > 0
    for (lab in c("full flood", "after top-10 restored")) {
      tt <- if (lab == "full flood") T_f else T_10
      cl <- if (lab == "full flood") F else closed
      inc <- tabulate(c(e$from[!cl], e$to[!cl]), nbins = nrow(net$vertices)) > 0
      still <- !is.finite(tt)
      iso_node <- still & !inc[ov]
      part[[paste(s, lab)]] <- data.frame(scenario = s, state = lab, cut_off_pop = sum(popk[still]),
                                          isolated_access_node_pop = sum(popk[iso_node]),
                                          multi_link_barrier_pop = sum(popk[still & !iso_node]))
    }
  }
  wtab(do.call(rbind, ext), "13M_candidate_stability.csv")
  wtab(do.call(rbind, ex), "13M_worked_example.csv")
  wtab(do.call(rbind, part), "13M_cutoff_partition.csv")
})

# =====================================================================
section("N. Hotspot validation with uncertainty")
safely("N", {
  hs <- read_csv(HOTSPOT_FILE, show_col_types = FALSE) |> st_as_sf(coords = c("lon", "lat"), crs = CRS_LL) |> st_transform(CRS_M)
  seg <- e[first, ]
  mids <- st_as_sf(seg, coords = c("mid_x", "mid_y"), crs = CRS_M)
  inside <- lengths(st_intersects(mids, st_union(city))) > 0
  seg <- seg[inside, ]; mids <- mids[inside, ]
  fl <- mids[fe$S2[first][inside] %in% TRUE, ]
  hit <- function(p) as.numeric(st_distance(p, fl[st_nearest_feature(p, fl), ], by_element = TRUE)) <= 150
  hh <- hit(hs)
  set.seed(42); u <- sample(nrow(seg), 2000)
  set.seed(43); lw <- sample(nrow(seg), 2000, prob = seg$len_m)
  # road class of the road nearest to each hotspot; controls sampled with the same class mix
  cls_h <- seg$highway[st_nearest_feature(hs, mids)]
  tab <- table(cls_h)
  set.seed(44)
  mt <- unlist(lapply(names(tab), function(c) { ix <- which(seg$highway == c); if (length(ix)) ix[sample.int(length(ix), round(2000 * tab[[c]] / sum(tab)), replace = TRUE)] }))
  hu <- hit(mids[u, ]); hl <- hit(mids[lw, ]); hm <- hit(mids[mt, ])
  set.seed(45)
  boot <- replicate(N_BOOT, mean(sample(hh, replace = TRUE)) / mean(sample(hu, replace = TRUE)))
  bt <- binom.test(sum(hh), length(hh))
  r <- function(x, lab) { b <- binom.test(sum(x), length(x)); data.frame(sample = lab, n = length(x), hit_rate = mean(x), ci_low = b$conf.int[1], ci_high = b$conf.int[2]) }
  out <- rbind(r(hh, "Reported hotspots"), r(hu, "Random segments, uniform (seed 42)"),
               r(hl, "Random segments, length-weighted"), r(hm, "Random segments, matched on road class"))
  out$ratio_hotspot_to_sample <- out$hit_rate[1] / out$hit_rate
  out$ratio_ci_low <- c(NA, quantile(boot, 0.025), NA, NA); out$ratio_ci_high <- c(NA, quantile(boot, 0.975), NA, NA)
  wtab(out, "13N_validation_uncertainty.csv")
})

# =====================================================================
section("O. S2 and S3 at matched exposed length")
safely("O", {
  if (!all(c("S2_tpi_none", "S3") %in% names(fe))) stop("S2_tpi_none বা S3 নেই")
  target <- km(fe$S3)
  sg <- data.frame(seg = e$seg_id[first], len = e$len_m[first], elev = fe$elev[first], ok = fe$S2_tpi_none[first] %in% TRUE)
  sg <- sg[sg$ok, ]; sg <- sg[order(sg$elev), ]
  keep <- sg$seg[cumsum(sg$len) / 1000 <= target]
  f2m <- e$seg_id %in% keep
  res <- list()
  for (v in list(list("S2 matched (lowest roads, elevation only)", f2m), list("S3 (200 m)", fe$S3 %in% TRUE))) {
    f <- v[[2]]; Ts <- route(slow_t(f)); Tc <- route(base_t, f)
    ms <- metrics(Ts, T0, v[[1]]); mc <- metrics(Tc, T0, v[[1]])
    res[[v[[1]]]] <- with_q(data.frame(scenario = v[[1]], flooded_km = km(f),
                                       slow_mean_extra_min = ms$mean_extra_min, slow_pop_hours = ms$pop_hours_lost,
                                       closure_cut_off_pct = mc$cut_off_pct, closure_pop_hours = mc$pop_hours_lost), Ts, Tc, T0)
  }
  wtab(do.call(rbind, res), "13O_matched_extent.csv")
})

# =====================================================================
section("P. Is the 2 km routing buffer wide enough?")
safely("P", {
  sa <- st_read(p_proc("study_area.gpkg"), quiet = TRUE)
  outer <- st_cast(st_boundary(st_union(sa)), "MULTILINESTRING")
  mids <- st_as_sf(e, coords = c("mid_x", "mid_y"), crs = CRS_M)
  near_edge <- as.numeric(st_distance(mids, outer)) <= 500
  in_city <- lengths(st_intersects(mids, st_union(city))) > 0
  res <- list()
  for (sc in list(list("S0", base_t), list("S2_slow", slow_t(fe$S2 %in% TRUE)))) {
    g <- make_graph(net, sc[[2]])
    s <- add_super_sink(g, org$hosp_all)
    ovv <- hex$vid[ok]; agg <- tapply(pop[ok], ovv, sum); uo <- as.integer(names(agg))
    sp <- suppressWarnings(igraph::shortest_paths(s$g, from = s$sink, to = uo, mode = "in", output = "epath")$epath)
    m <- igraph::ecount(g)
    use_edge <- sapply(sp, function(p) { x <- as.integer(p); x <- x[x <= m]; any(near_edge[x]) })
    use_buf  <- sapply(sp, function(p) { x <- as.integer(p); x <- x[x <= m]; any(!in_city[x]) })
    res[[sc[[1]]]] <- data.frame(scenario = sc[[1]],
                                 pop_route_within_500m_of_buffer_edge = sum(agg[use_edge]),
                                 pct = 100 * sum(agg[use_edge]) / P,
                                 pop_route_enters_buffer = sum(agg[use_buf]),
                                 pct_enters_buffer = 100 * sum(agg[use_buf]) / P)
  }
  hin <- lengths(st_intersects(hosp[hosp$type == "hospital", ], st_union(city))) > 0
  T_in <- route(base_t, NULL, snap_to_network(hosp[hosp$type == "hospital", ][hin, ], net)$vid)
  out <- do.call(rbind, res)
  out$hospitals_in_buffer <- sum(!hin)
  out$pop_nearest_hospital_in_buffer <- sum(pop[ok & T_in > T0 + 1e-6])
  wtab(out, "13P_buffer_check.csv")
})

# repository-র জন্য R আর package version
writeLines(capture.output(sessionInfo()), p_tab("13_sessionInfo.txt"))
message(sprintf("\n13 finished in %.1f min", as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
