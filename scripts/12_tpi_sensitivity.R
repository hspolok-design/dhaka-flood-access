# =====================================================================
# 12_tpi_sensitivity.R  —  S2-এর TPI threshold বদলালে ফলাফল কতটা বদলায়
# ---------------------------------------------------------------------
# S2-তে রাস্তা ডোবে যদি (ক) উচ্চতা সবচেয়ে নিচু 15%-এর মধ্যে পড়ে, অথবা
# (খ) আশেপাশের গড়ের চেয়ে S2_TPI_DEPTH_M (1 m) বা বেশি নিচু হয় (TPI)।
# এই script (খ)-এর মান বদলে দেখে: TPI rule ছাড়া, -0.5 m, -1.0 m (মূল),
# -1.5 m, -2.0 m। (ক) সব ক্ষেত্রে একই থাকে।
#
# প্রতিটা variant-এর জন্য:
#   - কত km রাস্তা ডোবে, তার মধ্যে কত km শুধু TPI-র কারণে
#   - Closure: কত মানুষ cut off, population-hours lost
#   - Slow (25% speed): গড় বাড়তি সময়, population-hours lost, Gini
#   - মূল S2-এর সাথে spatial pattern মেলে কি না (Spearman, cut-off overlap)
#   - RWI quintile: Q1/Q5 ratio (wards.gpkg + ward_attributes.csv থাকলে)
#
# চালানোর আগে: 06 আবার চালান (নতুন S2_tpi* column বানাতে), তারপর এটা।
# 07-11 আবার চালানোর দরকার নেই; মূল S2 বদলায় না।
#
# Output: outputs/tables/12_tpi_sensitivity.csv
# =====================================================================
source("scripts/00_config.R")

net <- readRDS(p_proc("network.rds"))
org <- readRDS(p_proc("origins.rds"))
fe  <- readRDS(p_proc("flood_edges.rds"))
hex <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
e <- net$edges
stopifnot(nrow(fe) == nrow(e))

vars <- c("S2_tpi_none", "S2_tpi050", "S2", "S2_tpi150", "S2_tpi200")
miss <- setdiff(vars, names(fe))
if (length(miss) > 0) stop("flood_edges.rds-এ নেই: ", paste(miss, collapse = ", "),
                           "। আগে 06_flood_scenarios.R আবার চালান।")
tpi_label <- c(S2_tpi_none = "No TPI rule", S2_tpi050 = "TPI <= -0.5 m",
               S2 = "TPI <= -1.0 m (base)", S2_tpi150 = "TPI <= -1.5 m",
               S2_tpi200 = "TPI <= -2.0 m")

ok  <- hex$has_road
pop <- hex$pop
P   <- sum(pop[ok])
T0  <- hex$T_all_S0
base_t <- edge_time_s(e, SPEED_FACTOR["mid"])

# রাস্তার দৈর্ঘ্য segment ধরে (একই segment দুই দিকের edge হিসেবে থাকে)
first <- !duplicated(e$seg_id)
km <- function(f) sum(e$len_m[first & f %in% TRUE]) / 1000
total_km <- sum(e$len_m[first]) / 1000
elev_only <- fe$S2_tpi_none %in% TRUE

# ---- RWI tile (থাকলে) ----------------------------------------------
tile <- NULL
ward_file <- p_raw("wards.gpkg"); attr_file <- p_raw("ward_attributes.csv")
if (file.exists(ward_file) && file.exists(attr_file)) {
  wards <- st_read(ward_file, quiet = TRUE) |> st_transform(CRS_M)
  wards$ward_id <- as.character(wards$ward_id)
  attrs <- read_csv(attr_file, show_col_types = FALSE, col_types = cols(ward_id = "c"))
  if ("rwi" %in% names(attrs)) {
    cent <- suppressWarnings(st_centroid(hex))
    hid <- wards$ward_id[as.integer(sapply(st_intersects(cent, wards), function(x) x[1]))]
    tile <- data.frame(ward_id = hid)
    tile$rwi <- attrs$rwi[match(hid, attrs$ward_id)]
    # 08-এর মতো population-weighted quintile (tile-এর জনসংখ্যা দিয়ে)
    tp <- tapply(pop[ok & !is.na(hid)], hid[ok & !is.na(hid)], sum)
    tr <- attrs$rwi[match(names(tp), attrs$ward_id)]
    keep <- !is.na(tr)
    tp <- tp[keep]; tr <- tr[keep]
    o <- order(tr); cp <- cumsum(tp[o]) / sum(tp)
    q <- integer(length(tp)); q[o] <- pmin(5, ceiling(cp * 5 - 1e-9))
    tile$q <- q[match(hid, names(tp))]
  }
}
# 08-এর মতো: আগে tile-এর গড়, তারপর quintile-এর population-weighted গড়
q_ratio <- function(x) {
  if (is.null(tile)) return(NA)
  f <- ok & !is.na(tile$q)
  d <- data.frame(id = tile$ward_id[f], q = tile$q[f], x = x[f], w = pop[f])
  tm <- do.call(rbind, lapply(split(d, d$id), function(z) {
    g <- is.finite(z$x)
    data.frame(q = z$q[1], w = sum(z$w),
               x = if (any(g)) sum(z$x[g] * z$w[g]) / sum(z$w[g]) else NA)
  }))
  tm <- tm[!is.na(tm$x), ]
  m <- sapply(1:5, function(k) { z <- tm[tm$q == k, ]; sum(z$x * z$w) / sum(z$w) })
  m[1] / m[5]
}

L_base <- hex$L_all_S2_slow
cut_base <- hex$cut_all_S2 %in% TRUE

out <- list()
for (v in vars) {
  message("Running ", v, " ...")
  f <- fe[[v]] %in% TRUE
  # Closure
  T1c <- ifelse(ok, time_to_nearest(make_graph(net, base_t, f), hex$vid, org$hosp_all), NA)
  cut <- is.finite(T0) & !is.finite(T1c)
  Lc  <- ifelse(is.finite(T0) & is.finite(T1c), T1c - T0, NA)
  # Slow
  T1s <- ifelse(ok, time_to_nearest(make_graph(net, edge_time_s(e, SPEED_FACTOR["mid"], f, SLOW_FACTOR)),
                                    hex$vid, org$hosp_all), NA)
  Ls  <- ifelse(is.finite(T0) & is.finite(T1s), T1s - T0, NA)
  fs  <- ok & is.finite(T1s)
  sp  <- !is.na(Ls) & !is.na(L_base)
  either <- cut | cut_base
  out[[v]] <- data.frame(
    variant = v, tpi_rule = tpi_label[[v]],
    flooded_km = km(f), flooded_pct = 100 * km(f) / total_km,
    km_added_by_tpi = km(f & !elev_only),
    slow_mean_extra_min = sum(pop * Ls, na.rm = TRUE) / sum(pop[!is.na(Ls)]),
    slow_pop_hours_lost = sum(pop * Ls, na.rm = TRUE) / 60,
    slow_gini = weighted_gini(T1s[fs], pop[fs]),
    closed_pop_cut_off = sum(pop[cut]),
    closed_cut_off_pct = 100 * sum(pop[cut]) / P,
    closed_pop_hours_lost = sum(pop * Lc, na.rm = TRUE) / 60,
    spearman_slow_loss_vs_base = cor(Ls[sp], L_base[sp], method = "spearman"),
    cut_off_overlap_with_base = sum(pop[cut & cut_base]) / sum(pop[either]),
    q1_q5_slow_extra = q_ratio(Ls),
    q1_q5_cut_off = q_ratio(as.numeric(cut))
  )
}
res <- do.call(rbind, out)
res[, -(1:2)] <- round(res[, -(1:2)], 3)
rownames(res) <- NULL
print(res)
write_csv(res, p_tab("12_tpi_sensitivity.csv"))

# মূল S2 row-টা 07-এর ফলাফলের সাথে মেলা উচিত (1.74 min, 300,697 PH, 16.29%)
b <- res[res$variant == "S2", ]
message(sprintf("Check (base S2): slow extra %.2f min, slow PH %.0f, cut off %.2f%%",
                b$slow_mean_extra_min, b$slow_pop_hours_lost, b$closed_cut_off_pct))
message("ব্যাখ্যা: variant-গুলোর মধ্যে cut off % আর PH খুব কাছাকাছি, Spearman > 0.9 আর\n",
        "Q1/Q5 একই দিকে থাকলে TPI threshold ফলাফলের ওপর বড় প্রভাব ফেলে না।")
