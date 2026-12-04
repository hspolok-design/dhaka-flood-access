# =====================================================================
# 07_flood_routing.R  —  Flood-এ travel time আর access loss (O2)
# ---------------------------------------------------------------------
# আপনাকে যা করতে হবে:
#   - কিছু না, 05 আর 06 চালানো থাকলেই হবে।
#   - চালানোর পর outputs/tables/07_scenario_summary.csv দেখুন। এটাই
#     paper-এর মূল ফলাফলের table (Table 3)।
#   - Map-গুলো দেখুন: কোন এলাকায় সময় সবচেয়ে বেশি বাড়ল, কোথায় পুরো
#     cut off হলো।
#
# Scenario:
#   S0       শুকনো
#   S1, S2   flooded রাস্তা বন্ধ
#   S1_slow, S2_slow  flooded রাস্তা বন্ধ নয়, speed SLOW_FACTOR গুণ (robustness)
#
# Output: data/processed/hex_results.gpkg
# =====================================================================
source("scripts/00_config.R")

net <- readRDS(p_proc("network.rds"))
org <- readRDS(p_proc("origins.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
hex <- st_read(p_proc("hex_s0.gpkg"), quiet = TRUE)
stopifnot(nrow(fe) == nrow(net$edges))

base_t <- edge_time_s(net$edges, SPEED_FACTOR["mid"])

# প্রতিটা flood scenario-র দুই রূপ: রাস্তা বন্ধ (Sx) আর রাস্তা ধীর (Sx_slow)
scen <- list(S0 = list(time = base_t, closed = NULL))
for (b in intersect(c("S1", "S2", "S3"), names(fe))) {
  if (all(is.na(fe[[b]]))) next
  f <- fe[[b]] %in% TRUE
  scen[[b]] <- list(time = base_t, closed = f)
  scen[[paste0(b, "_slow")]] <- list(time = edge_time_s(net$edges, SPEED_FACTOR["mid"], f, SLOW_FACTOR),
                                     closed = NULL)
}
scen <- scen[c("S0", grep("^S[1-9]$", names(scen), value = TRUE), grep("_slow$", names(scen), value = TRUE))]

ok  <- hex$has_road
pop <- hex$pop
res <- list()

# [সংশোধন, Nov 2026] কোন hospital পুরো ডোবা রাস্তায় পড়ে, তা নাম ধরে CSV-তে
# লেখার জন্য hospital-গুলোকে আবার network-এ বসাই (05-এর একই পদ্ধতি)।
hosp <- st_read(p_proc("hospitals.gpkg"), quiet = TRUE)
hosp <- hosp[hosp$type == "hospital", ]
hosp$vid <- snap_to_network(hosp, net)$vid
iso_list <- list()

for (s in names(scen)) {
  message("Routing scenario ", s, " ...")
  g <- make_graph(net, scen[[s]]$time, scen[[s]]$closed)
  hex[[paste0("T_all_", s)]] <- ifelse(ok, time_to_nearest(g, hex$vid, org$hosp_all), NA)
  if (length(org$hosp_emg) > 0)
    hex[[paste0("T_emg_", s)]] <- ifelse(ok, time_to_nearest(g, hex$vid, org$hosp_emg), NA)
  if (s %in% c("S1", "S2", "S3")) {
    cnt <- count_within(g, hex$vid, org$hosp_all)
    hex[[paste0("n_30min_", s)]] <- cnt[, "n_30min"]
    # কতগুলো hospital নিজেই ডুবে থাকা রাস্তায় (কোনো রাস্তা দিয়ে ঢোকা যায় না)
    # [সংশোধন, Nov 2026] আগে unique vertex গোনা হতো; দুটো hospital একই
    # vertex-এ বসলে একটা হিসেবে আসত। এখন প্রতিটা hospital আলাদা গোনা হয়।
    # সাথে দ্বিতীয় মাপ: কোনো জনবসতিপূর্ণ hexagon থেকেই পৌঁছানো যায় না এমন hospital।
    deg <- igraph::degree(g, v = hosp$vid, mode = "in")
    uo  <- unique(hex$vid[ok & pop > 0])
    dmin <- apply(igraph::distances(g, v = unique(hosp$vid), to = uo, mode = "in",
                                    algorithm = "dijkstra"), 1, min)
    unreach <- !is.finite(dmin[match(hosp$vid, unique(hosp$vid))])
    res[[s]]$hosp_isolated <- sum(deg == 0)
    iso_list[[s]] <- data.frame(scenario = s, name = hosp$name, emergency = hosp$emergency,
                                on_fully_flooded_road = deg == 0, unreachable_from_any_origin = unreach)
  }
}

# ---- Access loss --------------------------------------------------
for (s in setdiff(names(scen), "S0")) {
  for (k in c("all", "emg")) {
    t0 <- hex[[paste0("T_", k, "_S0")]]; t1 <- hex[[paste0("T_", k, "_", s)]]
    if (is.null(t1)) next
    cut <- is.finite(t0) & !is.finite(t1)
    hex[[paste0("cut_", k, "_", s)]] <- cut
    hex[[paste0("L_", k, "_", s)]] <- ifelse(is.finite(t0) & is.finite(t1), t1 - t0, NA)
  }
}
st_write(hex, p_proc("hex_results.gpkg"), delete_dsn = TRUE, quiet = TRUE)

# ---- Summary table ------------------------------------------------
P <- sum(pop[ok])
row_for <- function(s, k = "all") {
  t <- hex[[paste0("T_", k, "_", s)]]
  fin <- ok & is.finite(t)
  out <- data.frame(
    scenario = s, destination = ifelse(k == "all", "any hospital", "emergency hospital"),
    mean_time_min = sum(t[fin] * pop[fin]) / sum(pop[fin]),
    pop_over_30min_pct = 100 * sum(pop[fin & t > 30]) / P,
    pop_cut_off = 0, pop_cut_off_pct = 0, pop_hours_lost = 0, mean_extra_min = 0
  )
  if (s != "S0") {
    cut <- hex[[paste0("cut_", k, "_", s)]] %in% TRUE
    L <- hex[[paste0("L_", k, "_", s)]]
    out$pop_cut_off <- sum(pop[cut])
    out$pop_cut_off_pct <- 100 * sum(pop[cut]) / P
    out$pop_hours_lost <- sum(pop * L, na.rm = TRUE) / 60
    out$mean_extra_min <- sum(pop * L, na.rm = TRUE) / sum(pop[!is.na(L)])
  }
  out
}
summ <- do.call(rbind, c(lapply(names(scen), row_for),
                         if (length(org$hosp_emg) > 0) lapply(names(scen), row_for, k = "emg")))
summ[, -(1:2)] <- round(summ[, -(1:2)], 2)
print(summ)
write_csv(summ, p_tab("07_scenario_summary.csv"))
for (s in names(res)) message(s, ": ", res[[s]]$hosp_isolated, " hospitals sit on fully flooded roads")

# [সংশোধন, Nov 2026] আগে শুধু console-এ আসত; এখন CSV-তে
if (length(iso_list) > 0) {
iso <- do.call(rbind, iso_list)
iso_sum <- do.call(rbind, lapply(split(iso, iso$scenario), function(d) data.frame(
  scenario = d$scenario[1],
  hospitals_on_fully_flooded_roads = sum(d$on_fully_flooded_road),
  of_which_emergency = sum(d$on_fully_flooded_road & d$emergency),
  hospitals_unreachable_from_any_origin = sum(d$unreachable_from_any_origin),
  of_which_emergency_unreachable = sum(d$unreachable_from_any_origin & d$emergency))))
print(iso_sum, row.names = FALSE)
write_csv(iso_sum, p_tab("07_hospitals_isolated.csv"))
write_csv(iso[iso$on_fully_flooded_road | iso$unreachable_from_any_origin, ],
          p_tab("07_hospitals_isolated_list.csv"))
}

# ---- Map ----------------------------------------------------------
brks <- c(0, 5, 10, 15, 20, 30, 45, Inf)
labs_t <- c("<5", "5-10", "10-15", "15-20", "20-30", "30-45", "45+")
long <- do.call(rbind, lapply(intersect(c("S0", "S1", "S2", "S3"), names(scen)), function(s) {
  t <- hex[[paste0("T_all_", s)]]
  cls <- as.character(cut(t, brks, right = FALSE, labels = labs_t))
  cls[is.infinite(t)] <- "Cut off by flooding"
  cls[is.na(t)] <- "Excluded (no road within 500 m)"   # [Revision] legend-এ "NA"-এর বদলে অর্থ
  st_sf(scenario = s, cls = factor(cls, c(labs_t, "Cut off by flooding", "Excluded (no road within 500 m)")), geometry = st_geometry(hex))
}))
g <- ggplot(long) +
  geom_sf(aes(fill = cls), colour = NA) +
  facet_wrap(~scenario) +
  scale_fill_manual(values = c(setNames(rev(RColorBrewer::brewer.pal(7, "RdYlGn")), labs_t),
                               `Cut off by flooding` = "black", `Excluded (no road within 500 m)` = "grey85"),
                    drop = FALSE, name = "Minutes") +
  labs(title = "Travel time to the nearest hospital: dry vs flooded") +
  theme_map()
save_map(g, "07_travel_time_scenarios.png", w = 12, h = 6)

for (s in intersect(c("S1", "S2", "S3"), names(scen))) {
  hex$Lcls <- cut(hex[[paste0("L_all_", s)]], c(-Inf, 0.5, 2, 5, 10, Inf),
                  labels = c("<0.5", "0.5-2", "2-5", "5-10", "10+"))
  hex$Lcls <- ifelse(hex[[paste0("cut_all_", s)]] %in% TRUE, "Cut off by flooding", as.character(hex$Lcls))
  hex$Lcls[!hex$has_road] <- "Excluded (no road within 500 m)"
  hex$Lcls <- factor(hex$Lcls, c("<0.5", "0.5-2", "2-5", "5-10", "10+", "Cut off by flooding", "Excluded (no road within 500 m)"))
  g <- ggplot(hex) +
    geom_sf(aes(fill = Lcls), colour = NA) +
    scale_fill_manual(values = c(`<0.5` = "#fff5eb", `0.5-2` = "#fdd0a2", `2-5` = "#fd8d3c",
                                 `5-10` = "#d94801", `10+` = "#7f2704", `Cut off by flooding` = "black",
                                 `Excluded (no road within 500 m)` = "grey85"),
                      drop = FALSE, name = "Extra minutes") +
    labs(title = paste0(s, ": extra travel time to the nearest hospital")) +
    theme_map()
  save_map(g, paste0("07_access_loss_", s, ".png"))
}
