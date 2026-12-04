# =====================================================================
# 09_critical_links.R  —  কোন রাস্তা শুকনো রাখলে সবচেয়ে বেশি লাভ (O4)
# ---------------------------------------------------------------------
# পদ্ধতি:
#   1. শুকনো দিনে প্রতিটা hexagon থেকে নিকটতম hospital-এর পথে কোন রাস্তা
#      দিয়ে কত মানুষ যায় (population flow) বের করি।
#   2. Flooded রাস্তাগুলোকে OSM way (একটা নামের রাস্তার অংশ) ধরে দল করি।
#      যেগুলো দিয়ে সবচেয়ে বেশি মানুষ যেত, সেগুলো candidate।
#   3. একটা একটা candidate "শুকনো" করে (বাকি flood যেমন আছে) আবার
#      routing চালাই। কত population-hours ফেরত আসে আর কত মানুষ আবার
#      hospital-এ যেতে পারে, মাপি।
#   4. সেরা ১০টা একসাথে শুকনো করলে মোট কত ফেরত আসে, সেটাও মাপি।
#
# আপনাকে যা করতে হবে:
#   - 07 চালানো থাকলেই হবে। N_CANDIDATE_LINKS (00_config.R) বাড়ালে
#     বেশি রাস্তা পরীক্ষা হবে, সময় বেশি লাগবে (প্রতিটা ~1 সেকেন্ড)।
#   - Top 10 table-এর রাস্তার নাম Google Maps-এ খুঁজে দেখুন, সেগুলো
#     সংবাদপত্রে জলাবদ্ধ বলে আসে কি না। Discussion-এ কাজে লাগবে।
#
# Output: outputs/tables/09_critical_links_S*.csv, outputs/maps/09_*.png
# =====================================================================
source("scripts/00_config.R")

net <- readRDS(p_proc("network.rds"))
org <- readRDS(p_proc("origins.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
hex <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
e <- net$edges
city <- st_read(p_proc("city.gpkg"), quiet = TRUE)

ok  <- hex$has_road
ov  <- hex$vid[ok]
pop <- hex$pop[ok]
base_t <- edge_time_s(e, SPEED_FACTOR["mid"])
g0 <- make_graph(net, base_t)

message("Computing dry population flows ...")
flow <- edge_pop_flow(g0, ov, org$hosp_all, pop)

ph_of <- function(t_new, t_ref) {
  f <- is.finite(t_ref) & is.finite(t_new)
  sum(pop[f] * (t_ref[f] - t_new[f])) / 60
}

for (s in intersect(c("S1", "S2", "S3"), names(fe))) {
  if (all(is.na(fe[[s]]))) next
  F <- fe[[s]] %in% TRUE
  if (!any(F)) { message(s, ": কোনো রাস্তা ডোবেনি, বাদ।"); next }
  T_f <- hex[[paste0("T_all_", s)]][ok]
  T_0 <- hex$T_all_S0[ok]
  PH_total <- ph_of(T_0, T_f)            # এই scenario-তে মোট হারানো population-hours
  cut_total <- sum(pop[!is.finite(T_f)])

  # ---- candidate রাস্তা ------------------------------------------
  cand <- aggregate(cbind(flow = flow[F], len_m = e$len_m[F]),
                    by = list(way_id = e$way_id[F]), FUN = max)
  cand$len_m <- as.numeric(tapply(e$len_m[F], e$way_id[F], sum)[cand$way_id]) / 2   # দুই দিক
  # [Revision 2, Dec 2026] ক্রম: dry-day flow (বড় আগে), তারপর way_id। সমান gain হলে এই ক্রমে rank।
  cand <- cand[order(-cand$flow, cand$way_id), ]
  if (is.finite(N_CANDIDATE_LINKS)) cand <- head(cand[cand$flow > 0, ], N_CANDIDATE_LINKS)
  if (nrow(cand) == 0) {
    # ডোবা রাস্তাগুলো দিয়ে শুকনো দিনে কেউ hospital-এ যায় না (যেমন city-র বাইরের রাস্তা)
    message(s, ": ডোবা রাস্তাগুলো কোনো hospital-যাত্রার পথে পড়ে না, তাই critical link নেই। বাদ।")
    write_csv(data.frame(scenario = s, PH_lost_total = PH_total, pop_cut_off_total = cut_total,
                         flooded_roads_total = length(unique(e$way_id[F])),
                         note = "no flooded road lies on any dry-day route to a hospital"),
              p_tab(paste0("09_top10_joint_", s, ".csv")))
    next
  }
  # ---- একটা একটা রাস্তা খুলে পরীক্ষা (ফলাফল cache-এ রাখা হয়) -----
  # একই flood, hospital আর candidate সংখ্যা হলে আগের হিসাব আবার ব্যবহার হয়,
  # তাই map বা table বদলাতে আবার 20 মিনিট লাগে না।
  # [সংশোধন, Nov 2026] hospital-এর সংখ্যা এক থাকলেও তালিকা বদলালে cache বাতিল হবে,
  # তাই hospital vertex-গুলোর যোগফলও signature-এ রাখা হলো।
  sig <- paste("rev2", sum(F), length(org$hosp_all), sum(as.numeric(org$hosp_all)),
               round(sum(pop)), N_CANDIDATE_LINKS, nrow(cand), ALT_RANK_M)
  # [Revision 2] বিকল্প access node (ALT_RANK_M-এর মধ্যে, নদী/খাল পার না হয়ে) শুধু cut-off hexagon-এর জন্য
  cent_ok <- suppressWarnings(st_centroid(st_geometry(hex)[ok]))
  ww <- if (file.exists(p_proc("waterways.gpkg"))) {
    w0 <- st_read(p_proc("waterways.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
    w0[w0$waterway %in% CROSSING_TYPES, ]
  } else NULL
  alt_tab <- alt_node_table(cent_ok, which(!is.finite(T_f)), net, ALT_RANK_M, ww)
  gs <- add_super_sink(make_graph(net, base_t, F), org$hosp_all)
  d_f <- time_all_vertices(gs$g, gs$sink)
  cut_alt_f <- !is.finite(T_f) & !alt_reach(d_f, alt_tab, length(ov))
  cache_file <- p_proc(paste0("09_cache_", s, ".rds"))
  cached <- if (file.exists(cache_file)) readRDS(cache_file) else NULL
  if (!is.null(cached) && identical(cached$sig, sig)) {
    message(s, ": আগের হিসাব (cache) ব্যবহার করা হচ্ছে। নতুন করে করতে চাইলে ", cache_file, " মুছুন।")
    cand <- cached$cand
  } else {
    message(sprintf("%s: testing %d candidate roads ...", s, nrow(cand)))
    cand$ph_recovered <- NA; cand$pop_reconnected <- NA; cand$pop_reconnected_alt <- NA
    # [Revision 2] দ্রুত: ডোবা network একবার বানিয়ে প্রতিটা way-এর edge ফিরিয়ে যোগ করা হয়
    eidx <- split(which(F), e$way_id[F])
    pb <- txtProgressBar(max = max(1, nrow(cand)), style = 3)
    for (k in seq_len(nrow(cand))) {
      idx <- eidx[[cand$way_id[k]]]
      g <- igraph::add_edges(gs$g, as.vector(rbind(e$from[idx], e$to[idx])), attr = list(weight = base_t[idx]))
      d <- time_all_vertices(g, gs$sink)
      T_r <- d[ov]
      if (k == 1) {   # আগের পদ্ধতির সাথে মিলিয়ে দেখা
        T_chk <- time_to_nearest(make_graph(net, base_t, F & e$way_id != cand$way_id[k]), ov, org$hosp_all)
        stopifnot(isTRUE(all.equal(T_r, T_chk, tolerance = 1e-8)))
      }
      cand$ph_recovered[k]    <- ph_of(T_r, T_f)
      cand$pop_reconnected[k] <- sum(pop[!is.finite(T_f) & is.finite(T_r)])
      cand$pop_reconnected_alt[k] <- sum(pop[cut_alt_f & (is.finite(T_r) | alt_reach(d, alt_tab, length(ov)))])
      setTxtProgressBar(pb, k)
    }
    close(pb)
    saveRDS(list(sig = sig, cand = cand), cache_file)
  }

  info <- e[!duplicated(e$way_id), c("way_id", "name", "highway")]
  cand <- merge(cand, info, by = "way_id", all.x = TRUE)
  cand$ph_recovered_pct <- 100 * cand$ph_recovered / PH_total

  # ---- দুই রকম ranking ----------------------------------------------
  #  ph        = কত population-hours ফেরত আসে (যারা এখনো পৌঁছাতে পারে, তাদের ঘুরপথ কমে)
  #  reconnect = cut off হওয়া কত মানুষ আবার hospital-এ যেতে পারে
  # দুটো আলাদা ধরনের critical রাস্তা খুঁজে দেয়, তাই দুটোই রিপোর্ট করা হয়।
  # RANK_BY ঠিক করে কোনটা csv-এর মূল "rank" column হবে।
  cand$rank_ph        <- rank(-cand$ph_recovered - 1e-9 * cand$pop_reconnected, ties.method = "first")
  cand$rank_reconnect <- rank(-cand$pop_reconnected - 1e-6 * cand$ph_recovered, ties.method = "first")
  cand$rank_reconnect_alt <- rank(-cand$pop_reconnected_alt - 1e-6 * cand$ph_recovered, ties.method = "first")
  write_csv(data.frame(scenario = s, flooded_ways = nrow(cand), ways_with_dry_flow = sum(cand$flow > 0),
                       ways_any_ph_gain = sum(cand$ph_recovered > 1e-6), ways_any_reconnection = sum(cand$pop_reconnected > 0),
                       ways_zero_gain = sum(cand$ph_recovered <= 1e-6 & cand$pop_reconnected <= 0),
                       cut_off_single_node = cut_total, cut_off_alt_rule = sum(pop[cut_alt_f]), alt_radius_m = ALT_RANK_M),
            p_tab(paste0("09_candidate_summary_", s, ".csv")))
  by <- if (RANK_BY == "auto") ifelse(cut_total > 0.05 * sum(pop), "reconnect", "ph") else RANK_BY
  cand$rank <- if (by == "reconnect") cand$rank_reconnect else cand$rank_ph
  cand <- cand[order(cand$rank), ]
  message(s, ": main ranking by ", ifelse(by == "reconnect", "population reconnected", "population-hours recovered"))

  # ---- সেরা ১০টা একসাথে, দুই ranking-এর জন্যই --------------------
  joint_for <- function(ids, label) {
    g <- make_graph(net, base_t, F & !(e$way_id %in% ids))
    T_10 <- time_to_nearest(g, ov, org$hosp_all)
    data.frame(scenario = s, top10_by = label, PH_lost_total = PH_total,
               pop_cut_off_total = cut_total, flooded_roads_total = length(unique(e$way_id[F])),
               top10_ph_recovered = ph_of(T_10, T_f),
               top10_ph_recovered_pct = if (PH_total > 0) 100 * ph_of(T_10, T_f) / PH_total else 0,
               top10_pop_reconnected = sum(pop[!is.finite(T_f) & is.finite(T_10)]),
               top10_pop_reconnected_pct = 100 * sum(pop[!is.finite(T_f) & is.finite(T_10)]) / max(cut_total, 1),
               # [Revision, Nov 2026] একই ১০টা রাস্তার আলাদা আলাদা লাভের যোগফল (joint-এর পাশে)
               sum_individual_ph_recovered = sum(cand$ph_recovered[cand$way_id %in% ids]),
               sum_individual_pop_reconnected = sum(cand$pop_reconnected[cand$way_id %in% ids]),
               way_ids = paste(ids, collapse = ";"))
  }
  top_ids <- list(
    reconnect = cand$way_id[order(cand$rank_reconnect)][1:min(10, nrow(cand))],
    ph        = cand$way_id[order(cand$rank_ph)][1:min(10, nrow(cand))]
  )
  joint <- rbind(joint_for(top_ids$reconnect, "population reconnected"),
                 joint_for(top_ids$ph, "population-hours recovered"))
  print(joint)
  write_csv(joint, p_tab(paste0("09_top10_joint_", s, ".csv")))

  out <- cand[, c("rank", "rank_ph", "rank_reconnect", "rank_reconnect_alt", "way_id", "name", "highway", "len_m", "flow",
                  "ph_recovered", "ph_recovered_pct", "pop_reconnected", "pop_reconnected_alt")]
  nc <- c("len_m", "flow", "ph_recovered", "ph_recovered_pct", "pop_reconnected", "pop_reconnected_alt")
  out[, nc] <- round(out[, nc], 1)
  write_csv(out, p_tab(paste0("09_critical_links_", s, ".csv")))
  print(head(out, 10))

  # [সংশোধন, Nov 2026] পুরোনো version-এর বানানো একক map (09_critical_links_S2.png)
  # এখনকার ফলাফলের সাথে মেলে না ("0% ... 276,880 people reconnected")। এখন
  # শুধু _ph আর _reconnect map বানানো হয়, তাই পুরোনো ফাইলটা মুছে দিই।
  stale <- p_map(paste0("09_critical_links_", s, ".png"))
  if (file.exists(stale)) { file.remove(stale); message("Removed outdated map: ", stale) }

  # ---- Map: দুই ranking-এর top 10 --------------------------------
  flooded_sf <- edges_to_sf(e[F & !duplicated(e$seg_id), ])
  for (b in c("reconnect", "ph")) {
    ids <- top_ids[[b]]
    rk  <- if (b == "reconnect") cand$rank_reconnect else cand$rank_ph
    top <- edges_to_sf(e[e$way_id %in% ids & F, ])
    top$rank <- factor(rk[match(top$way_id, cand$way_id)], levels = 1:10)
    jr <- joint[joint$top10_by == ifelse(b == "reconnect", "population reconnected", "population-hours recovered"), ]
    g <- ggplot() +
      geom_sf(data = city, fill = "grey97", colour = "grey60") +
      geom_sf(data = flooded_sf, colour = "grey70", linewidth = 0.2) +
      geom_sf(data = top, aes(colour = rank), linewidth = 1.4) +
      labs(title = paste0(s, ": top 10 flooded roads by ",
                          ifelse(b == "reconnect", "people reconnected", "population-hours recovered")),
           subtitle = sprintf("Kept dry together: %s people reconnected (%.0f%% of cut-off); %.0f%% of lost population-hours recovered",
                              format(round(jr$top10_pop_reconnected), big.mark = ","),
                              jr$top10_pop_reconnected_pct, jr$top10_ph_recovered_pct),
           colour = "Rank") +
      theme_map()
    save_map(g, paste0("09_critical_links_", s, "_", b, ".png"))
  }

  # ---- Concentration curve (hypothesis: অল্প রাস্তায় বেশি লাভ) -----
  cc <- do.call(rbind, lapply(c("pop_reconnected", "ph_recovered"), function(m) {
    v <- sort(pmax(cand[[m]], 0), decreasing = TRUE)
    if (sum(v) <= 0) return(NULL)
    data.frame(metric = ifelse(m == "pop_reconnected", "People reconnected", "Population-hours recovered"),
               n = seq_along(v), share = 100 * cumsum(v) / sum(v))
  }))
  if (is.null(cc)) next
  g <- ggplot(cc, aes(n, share, colour = metric)) + geom_line(linewidth = 0.8) +
    # [Revision, Nov 2026] y-axis-এর denominator স্পষ্ট; প্রতিটা line নিজের মাপে আলাদা করে সাজানো
    labs(x = "Candidate roads, ordered separately for each outcome by single-road gain",
         y = sprintf("Share of summed single-road gains\namong the %d candidates (%%)", nrow(cand)),
         colour = NULL,
         title = paste0(s, ": a few roads carry most of the benefit"),
         caption = "Each road restored alone. The 100% endpoint is the sum of single-road gains,\nnot the joint gain of restoring roads together (Fig. 5).") +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom")
  save_map(g, paste0("09_concentration_", s, ".png"), w = 6, h = 4.5)   # [সংশোধন] PUB_MAPS মেনে চলে
}
