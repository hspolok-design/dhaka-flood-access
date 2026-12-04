# =====================================================================
# 08_equity.R  —  কারা বেশি access হারায় (O3)
# ---------------------------------------------------------------------
# অংশ ক (কিছু লাগবে না): Gini আর Lorenz curve, hexagon level-এ।
#
# অংশ খ (ward data লাগবে):
#   1. Ward boundary: HDX-এর Bangladesh administrative boundaries থেকে
#      DNCC আর DSCC-এর ward polygon বের করে data/raw/wards.gpkg নামে
#      রাখুন। একটা column থাকতে হবে: ward_id (যেমন "DNCC_01")।
#      QGIS-এ খুলে দেখুন ward সংখ্যা ঠিক আছে কি না।
#   2. প্রথমবার চালালে script data/raw/ward_attributes.csv নামে একটা
#      খালি template বানাবে। BBS Census 2022 (আর Slum census) থেকে
#      প্রতিটা ward-এর slum_share (0-1) আর literacy_rate (0-100) বসান।
#      আরও variable যোগ করতে চাইলে column যোগ করে 00_config.R-এর
#      WARD_VARS-এ নাম লিখুন।
#   3. আবার চালান।
#
# Output: outputs/tables/08_*.csv, outputs/maps/08_*.png
# =====================================================================
source("scripts/00_config.R")

hex <- st_read(p_proc("hex_results.gpkg"), quiet = TRUE)
# S2_slow = central estimate, S2 (রাস্তা বন্ধ) = upper bound। S1-এ কোনো loss না থাকলে বাদ।
scen <- intersect(c("S0", "S1", "S2_slow", "S2", "S3_slow", "S3"), sub("^T_all_", "", grep("^T_all_", names(hex), value = TRUE)))
has_loss <- function(s) s == "S0" || any(hex[[paste0("L_all_", s)]] > 0.01, na.rm = TRUE) ||
                        any(hex[[paste0("cut_all_", s)]] %in% TRUE)
scen <- scen[sapply(scen, has_loss)]
message("Scenarios used: ", paste(scen, collapse = ", "))
ok <- hex$has_road

# ======================= অংশ ক: Gini ও Lorenz =======================
gini_tab <- do.call(rbind, lapply(scen, function(s) {
  t <- hex[[paste0("T_all_", s)]]
  f <- ok & is.finite(t)
  data.frame(scenario = s,
             gini_travel_time = weighted_gini(t[f], hex$pop[f]),
             pop_excluded_cut_off = sum(hex$pop[ok & !is.finite(t)]))
}))
# Loss কত কেন্দ্রীভূত: সবচেয়ে বেশি হারানো 10% মানুষ মোট loss-এর কত অংশ বহন করে
for (s in setdiff(scen, "S0")) {
  L <- hex[[paste0("L_all_", s)]]; f <- !is.na(L) & hex$pop > 0
  o <- order(-L[f]); w <- hex$pop[f][o]; l <- L[f][o]
  top10 <- cumsum(w) <= 0.10 * sum(w)
  gini_tab$top10pct_share_of_loss[gini_tab$scenario == s] <- sum((w * l)[top10]) / sum(w * l)
}
gini_tab[, -1] <- round(gini_tab[, -1], 3)
print(gini_tab)
write_csv(gini_tab, p_tab("08_gini.csv"))

lz <- do.call(rbind, lapply(scen, function(s) {
  t <- hex[[paste0("T_all_", s)]]; f <- ok & is.finite(t)
  lorenz_df(t[f], hex$pop[f], s)
}))
# [সংশোধন, Nov 2026] Legend-এ পড়ার মতো নাম ("S2" -> "S2 closed")
lz$scenario <- factor(ifelse(lz$scenario %in% names(SCEN_LABELS), SCEN_LABELS[lz$scenario], lz$scenario),
                      levels = unique(ifelse(scen %in% names(SCEN_LABELS), SCEN_LABELS[scen], scen)))
g <- ggplot(lz, aes(pop_share, time_share, colour = scenario)) +
  geom_abline(linetype = 2, colour = "grey60") +
  geom_line(linewidth = 0.8) +
  coord_equal() +
  labs(x = "Cumulative share of population (sorted by travel time)",
       y = "Cumulative share of total travel time",
       title = "Lorenz curves of travel time to the nearest hospital", colour = NULL) +
  theme_minimal(base_size = 10)
save_map(g, "08_lorenz.png", w = 6, h = 6)   # [সংশোধন] PUB_MAPS মেনে চলে

# ======================= অংশ খ: Ward analysis ========================
ward_file <- p_raw("wards.gpkg")
attr_file <- p_raw("ward_attributes.csv")
if (!file.exists(ward_file)) stop("অংশ ক শেষ। অংশ খ-এর জন্য data/raw/wards.gpkg দিন।")

wards <- st_read(ward_file, quiet = TRUE) |> st_transform(CRS_M)
if (!"ward_id" %in% names(wards)) stop("wards.gpkg-এ ward_id নামে column লাগবে।")
wards$ward_id <- as.character(wards$ward_id)

if (!file.exists(attr_file)) {
  tmpl <- data.frame(ward_id = wards$ward_id,
                     ward_name = if ("ward_name" %in% names(wards)) wards$ward_name else NA,
                     slum_share = NA, literacy_rate = NA)
  write_csv(tmpl, attr_file, na = "")
  stop("Template বানানো হয়েছে: ", attr_file, "। BBS data দিয়ে পূরণ করে আবার চালান।")
}

# hexagon -> ward (hexagon-এর কেন্দ্র কোন ward-এ)
cent <- suppressWarnings(st_centroid(hex))
hex$ward_id <- wards$ward_id[as.integer(sapply(st_intersects(cent, wards), function(x) x[1]))]

wmean <- function(x, w) { f <- is.finite(x); if (!any(f)) NA else sum(x[f] * w[f]) / sum(w[f]) }
hx <- st_drop_geometry(hex)[ok & !is.na(hex$ward_id), ]
agg <- do.call(rbind, lapply(split(hx, hx$ward_id), function(d) {
  out <- data.frame(ward_id = d$ward_id[1], pop = sum(d$pop),
                    T_S0 = wmean(d$T_all_S0, d$pop))
  for (s in setdiff(scen, "S0")) {
    out[[paste0("L_", s)]]   <- wmean(d[[paste0("L_all_", s)]], d$pop)
    out[[paste0("cut_", s)]] <- sum(d$pop[d[[paste0("cut_all_", s)]] %in% TRUE]) / sum(d$pop)
  }
  out
}))

ctr <- st_transform(st_sfc(st_point(CENTER_LONLAT), crs = CRS_LL), CRS_M)
wards$area_km2 <- as.numeric(st_area(wards)) / 1e6
wards$dist_center_km <- as.numeric(st_distance(suppressWarnings(st_centroid(wards)), ctr)) / 1000

attrs <- read_csv(attr_file, show_col_types = FALSE, col_types = cols(ward_id = "c"))
attrs <- attrs[, setdiff(names(attrs), "ward_name")]
wd <- wards |>
  left_join(agg, by = "ward_id") |>
  left_join(attrs, by = "ward_id")
wd$pop_density_k <- wd$pop / wd$area_km2 / 1000
write_csv(st_drop_geometry(wd), p_tab("08_ward_table.csv"))

# ---- সম্পদ অনুযায়ী তুলনা (RWI quintile) ---------------------------
# সবচেয়ে সহজে বোঝার মতো equity table: দরিদ্রতম 20% এলাকা বনাম সচ্ছলতম 20%
if ("rwi" %in% names(wd) && sum(!is.na(wd$rwi)) >= 10) {
  wq <- st_drop_geometry(wd)[!is.na(wd$rwi) & !is.na(wd$pop), ]
  o <- order(wq$rwi); cp <- cumsum(wq$pop[o]) / sum(wq$pop)
  wq$rwi_quintile[o] <- pmin(5, ceiling(cp * 5 - 1e-9))   # population-weighted quintile
  q_tab <- do.call(rbind, lapply(split(wq, wq$rwi_quintile), function(d) {
    out <- data.frame(rwi_quintile = d$rwi_quintile[1], units = nrow(d), pop = sum(d$pop),
                      rwi_mean = weighted.mean(d$rwi, d$pop),
                      rwi_min = min(d$rwi), rwi_max = max(d$rwi),      # [Revision]
                      T_S0_min = weighted.mean(d$T_S0, d$pop, na.rm = TRUE))
    for (s in setdiff(scen, "S0")) {
      out[[paste0("extra_min_", s)]] <- weighted.mean(d[[paste0("L_", s)]], d$pop, na.rm = TRUE)
      out[[paste0("cut_pct_", s)]] <- 100 * weighted.mean(d[[paste0("cut_", s)]], d$pop, na.rm = TRUE)
    }
    out
  }))
  q_tab$rwi_quintile <- paste0("Q", q_tab$rwi_quintile, c(" (poorest)", "", "", "", " (richest)")[q_tab$rwi_quintile])
  q_tab[, -1] <- round(q_tab[, -1], 2)
  q_tab$destination <- "any hospital"   # [Revision]
  message("\nAccess by wealth quintile (Q1 = poorest 20% of population):")
  print(q_tab, row.names = FALSE)
  write_csv(q_tab, p_tab("08_wealth_quintiles.csv"))
}

# ---- Spatial regression ------------------------------------------
vars <- intersect(WARD_VARS, names(wd))
vars <- vars[sapply(vars, function(v) sum(!is.na(wd[[v]])) >= 0.5 * nrow(wd))]
if (length(vars) == 0) stop("কোনো explanatory variable-এ যথেষ্ট data নেই। ward_attributes.csv পূরণ করুন।", call. = FALSE)
message("Explanatory variables used: ", paste(vars, collapse = ", "), "  (units: ", nrow(wd), ")")
if (nrow(wd) < 10 * length(vars))
  warning("Unit সংখ্যা variable-এর তুলনায় কম। Regression-এর ফল সাবধানে পড়ুন, variable কমানোর কথা ভাবুন।")

sink(p_tab("08_regression_output.txt"))
coef_all <- list()
w_info <- list()
# Outcome: S2_slow-এ গড় বাড়তি মিনিট (central), আর S2-এ cut off মানুষের অংশ (upper bound)
# Outcome: প্রতিটা "_slow" scenario-র বাড়তি মিনিট, আর রাস্তা-বন্ধ scenario-র cut off অংশ
outcomes <- intersect(c(paste0("L_", grep("_slow$", scen, value = TRUE)),
                        paste0("cut_", intersect(c("S2", "S3"), scen))), names(wd))
outcomes <- outcomes[sapply(outcomes, function(y) sd(wd[[y]], na.rm = TRUE) > 0)]
message("Regression outcomes: ", paste(outcomes, collapse = ", "))
# তিনটা model ধাপে ধাপে (WARD_VARS-এর ক্রমে variable যোগ করে):
#   M1: শুধু প্রথম variable (rwi) -> মোট সম্পর্ক
#   M2: + দ্বিতীয় (pop_density_k) -> সম্পর্কটা কি density দিয়ে ব্যাখ্যা হয়?
#   M3: সব variable
# এতে বোঝা যায় দারিদ্র্যের প্রভাব কোন পথে আসে (mediation-এর মতো যুক্তি)।
specs <- unique(lapply(seq_along(vars), function(k) vars[1:k]))
names(specs) <- paste0("M", seq_along(specs))
for (y in outcomes) {
  d <- wd[complete.cases(st_drop_geometry(wd)[, c(y, vars)]), ]
  # [সংশোধন, Nov 2026] snap: এর চেয়ে কম ফাঁক থাকলেও দুই একককে প্রতিবেশী ধরা হয়
  nb <- poly2nb(d, queen = TRUE, snap = if (exists("NB_SNAP_M")) NB_SNAP_M else 1e-7)
  lw <- nb2listw(nb, style = "W", zero.policy = TRUE)
  # [সংশোধন, Nov 2026] Weights-এর তথ্য paper-এর Methods-এর জন্য CSV-তে
  nn <- card(nb)
  message(sprintf("%s: mean neighbours = %.1f, units without neighbour = %d", y, mean(nn), sum(nn == 0)))
  if (mean(nn) < 3) warning("গড় প্রতিবেশী ৩-এর কম। RWI tile-এর সীমানা মিলছে না; prepare_wards.R আবার চালান বা NB_SNAP_M বাড়ান।")
  w_info[[y]] <- data.frame(outcome = y, units = nrow(d), weights = "queen contiguity, row-standardised",
                            mean_neighbours = round(mean(nn), 2), units_without_neighbour = sum(nn == 0),
                            ids_without_neighbour = paste(d$ward_id[nn == 0], collapse = "; "))
  for (sp in names(specs)) {
    fml <- as.formula(paste(y, "~", paste(specs[[sp]], collapse = " + ")))
    cat("\n\n==================== ", y, " | ", sp, ": ", deparse(fml), " (n = ", nrow(d), " units) ====================\n")

    ols <- lm(fml, data = d)
    print(summary(ols))
    cat("\n-- Moran's I of OLS residuals --\n")
    print(lm.morantest(ols, lw, zero.policy = TRUE))
    cat("\n-- Lagrange multiplier tests (কোন spatial model লাগবে) --\n")
    rs <- if (exists("lm.RStests")) lm.RStests(ols, lw, test = "all", zero.policy = TRUE) else
                                    lm.LMtests(ols, lw, test = "all", zero.policy = TRUE)
    print(summary(rs))

    sar <- lagsarlm(fml, data = d, listw = lw, zero.policy = TRUE)
    sem <- errorsarlm(fml, data = d, listw = lw, zero.policy = TRUE)
    cat("\n-- SAR (spatial lag) --\n"); print(summary(sar))
    cat("\n-- SAR impacts (direct / indirect / total) --\n"); print(impacts(sar, listw = lw))
    cat("\n-- SEM (spatial error) --\n"); print(summary(sem))
    cat("\nAIC: OLS =", AIC(ols), " SAR =", AIC(sar), " SEM =", AIC(sem), "\n")

    tidy <- function(m, name) {
      cf <- summary(m)$Coef %||% summary(m)$coefficients
      data.frame(outcome = y, spec = sp, model = name, term = rownames(cf),
                 estimate = cf[, 1], se = cf[, 2], p = cf[, 4], AIC = AIC(m), n = nrow(d))
    }
    coef_all[[paste(y, sp)]] <- rbind(tidy(ols, "OLS"), tidy(sar, "SAR"), tidy(sem, "SEM"))
  }
}
sink()
coefs <- do.call(rbind, coef_all)
coefs[, c("estimate", "se", "p", "AIC")] <- round(coefs[, c("estimate", "se", "p", "AIC")], 4)
write_csv(coefs, p_tab("08_regression_coefficients.csv"))
write_csv(do.call(rbind, w_info), p_tab("08_spatial_weights.csv"))
message("Regression output: ", p_tab("08_regression_output.txt"))


# ======================= [Revision, Nov 2026] বাড়তি পরীক্ষা ==================
# Reviewer-এর জন্য: diagnostics, impacts-এর CI, অন্য weights, প্রভাবশালী tile,
# bounded (fractional logit) model, S2-S3 paired contrast, quintile sensitivity।
# Output: outputs/tables/08r_*.csv
lw_of  <- function(d) nb2listw(poly2nb(d, queen = TRUE, snap = NB_SNAP_M), style = "W", zero.policy = TRUE)
knn_lw <- function(d, k = 6) {
  xy <- st_coordinates(suppressWarnings(st_centroid(st_geometry(d))))
  nb2listw(knn2nb(knearneigh(xy, k = k)), style = "W")
}
htest_df <- function(rs) {
  data.frame(test = names(rs),
             statistic = sapply(rs, function(h) unname(h$statistic)[1]),
             p = sapply(rs, function(h) unname(h$p.value)[1]))
}
rev_diag <- list(); rev_imp <- list(); rev_alt <- list(); rev_inf <- list()
rev_frac <- list(); rev_pair <- list()
for (y in outcomes) {
  d <- wd[complete.cases(st_drop_geometry(wd)[, c(y, vars)]), ]
  lw <- lw_of(d); lwk <- knn_lw(d)
  for (sp in names(specs)) {
    fml <- as.formula(paste(y, "~", paste(specs[[sp]], collapse = " + ")))
    ols <- lm(fml, data = d)
    mi  <- lm.morantest(ols, lw, zero.policy = TRUE)
    rs  <- if (exists("lm.RStests")) lm.RStests(ols, lw, test = "all", zero.policy = TRUE) else
                                    lm.LMtests(ols, lw, test = "all", zero.policy = TRUE)
    rt  <- htest_df(rs)
    sar <- lagsarlm(fml, data = d, listw = lw, zero.policy = TRUE)
    sem <- errorsarlm(fml, data = d, listw = lw, zero.policy = TRUE)
    ss  <- summary(sar); se <- summary(sem)
    m_sar <- moran.test(residuals(sar), lw, zero.policy = TRUE)
    m_sem <- moran.test(residuals(sem), lw, zero.policy = TRUE)
    row <- data.frame(outcome = y, spec = sp, n = nrow(d),
                      ols_moran_I = unname(mi$estimate[1]), ols_moran_p = mi$p.value,
                      rho = unname(sar$rho), rho_se = unname(sar$rho.se),
                      rho_ci_low = unname(sar$rho - 1.96 * sar$rho.se),
                      rho_ci_high = unname(sar$rho + 1.96 * sar$rho.se),
                      rho_wald_p = unname(ss$Wald1$p.value),
                      lambda = unname(sem$lambda), lambda_se = unname(sem$lambda.se),
                      sar_resid_moran_I = unname(m_sar$estimate[1]), sar_resid_moran_p = m_sar$p.value,
                      sem_resid_moran_I = unname(m_sem$estimate[1]), sem_resid_moran_p = m_sem$p.value,
                      aic_ols = AIC(ols), aic_sar = AIC(sar), aic_sem = AIC(sem),
                      sar_fitted_min = min(fitted(sar)), sar_fitted_max = max(fitted(sar)),
                      y_n_zero = sum(st_drop_geometry(d)[[y]] <= 0), y_n_one = sum(st_drop_geometry(d)[[y]] >= 1))
    for (k in seq_len(nrow(rt))) {
      row[[paste0(rt$test[k], "_stat")]] <- rt$statistic[k]
      row[[paste0(rt$test[k], "_p")]] <- rt$p[k]
    }
    rev_diag[[paste(y, sp)]] <- row

    # impacts with simulation-based 95% interval
    im <- tryCatch(impacts(sar, listw = lw, R = 1000), error = function(e) NULL)
    if (!is.null(im) && !is.null(im$sres)) {
      for (eff in c("direct", "indirect", "total")) {
        sims <- as.matrix(im$sres[[eff]])
        pt <- im$res[[eff]]
        rev_imp[[paste(y, sp, eff)]] <- data.frame(
          outcome = y, spec = sp, effect = eff, term = colnames(sims) %||% specs[[sp]],
          estimate = as.numeric(pt), ci_low = apply(sims, 2, quantile, 0.025),
          ci_high = apply(sims, 2, quantile, 0.975))
      }
    }
    # alternative weights: 6 nearest neighbours
    sk <- summary(lagsarlm(fml, data = d, listw = lwk))$Coef
    rev_alt[[paste(y, sp)]] <- data.frame(outcome = y, spec = sp, weights = "6 nearest neighbours",
                                          term = rownames(sk), estimate = sk[, 1], se = sk[, 2], p = sk[, 4])
    # influential tiles: drop one tile at a time (M1, M2)
    if (sp %in% c("M1", "M2")) {
      b <- sapply(seq_len(nrow(d)), function(i) {
        di <- d[-i, ]
        cf <- tryCatch(summary(lagsarlm(fml, data = di, listw = lw_of(di), zero.policy = TRUE))$Coef,
                       error = function(e) NULL)
        if (is.null(cf)) c(NA, NA) else cf["rwi", c(1, 4)]
      })
      rev_inf[[paste(y, sp)]] <- data.frame(outcome = y, spec = sp,
        rwi_full = summary(sar)$Coef["rwi", 1], rwi_min = min(b[1, ], na.rm = TRUE),
        rwi_max = max(b[1, ], na.rm = TRUE), p_full = summary(sar)$Coef["rwi", 4],
        p_max = max(b[2, ], na.rm = TRUE), p_min = min(b[2, ], na.rm = TRUE),
        tile_most_influential = d$ward_id[which.max(abs(b[1, ] - summary(sar)$Coef["rwi", 1]))])
    }
    # bounded outcome: fractional logit for the cut-off share
    if (grepl("^cut_", y)) {
      fl <- glm(fml, family = quasibinomial(), data = d)
      cf <- summary(fl)$coefficients
      mfl <- moran.test(residuals(fl, type = "pearson"), lw, zero.policy = TRUE)
      rev_frac[[paste(y, sp)]] <- data.frame(outcome = y, spec = sp, term = rownames(cf),
                                             estimate = cf[, 1], se = cf[, 2], p = cf[, 4],
                                             resid_moran_I = unname(mfl$estimate[1]), resid_moran_p = mfl$p.value)
    }
  }
}
# paired S2 - S3 contrast on the same tiles (does the RWI association differ?)
for (pr in list(c("L_S2_slow", "L_S3_slow"), c("cut_S2", "cut_S3"))) {
  if (!all(pr %in% names(wd))) next
  d <- wd[complete.cases(st_drop_geometry(wd)[, c(pr, vars)]), ]
  d$diff <- st_drop_geometry(d)[[pr[1]]] - st_drop_geometry(d)[[pr[2]]]
  lw <- lw_of(d)
  for (sp in c("M1", "M2")) {
    fml <- as.formula(paste("diff ~", paste(specs[[sp]], collapse = " + ")))
    cf <- summary(lagsarlm(fml, data = d, listw = lw, zero.policy = TRUE))$Coef
    rev_pair[[paste(pr[1], sp)]] <- data.frame(contrast = paste(pr, collapse = " minus "), spec = sp,
                                               term = rownames(cf), estimate = cf[, 1], se = cf[, 2], p = cf[, 4])
  }
}
wr <- function(x, f) if (length(x)) { z <- do.call(rbind, x); rownames(z) <- NULL; write_csv(z, p_tab(f)) }
wr(rev_diag, "08r_diagnostics.csv"); wr(rev_imp, "08r_impacts_ci.csv"); wr(rev_alt, "08r_alt_weights.csv")
wr(rev_inf, "08r_influence.csv"); wr(rev_frac, "08r_fractional_logit.csv"); wr(rev_pair, "08r_paired_contrast.csv")

# quintile sensitivity: (a) partly covered edge tiles বাদ, (b) hexagon-level quintile
q_ratio_tiles <- function(w) {
  w <- st_drop_geometry(w)[!is.na(w$rwi) & !is.na(w$pop), ]
  o <- order(w$rwi); cp <- cumsum(w$pop[o]) / sum(w$pop)
  w$q[o] <- pmin(5, ceiling(cp * 5 - 1e-9))
  out <- c(tiles = nrow(w))
  for (y in intersect(c("L_S2_slow", "cut_S2", "L_S3_slow", "cut_S3"), names(w))) {
    m <- sapply(c(1, 5), function(k) weighted.mean(w[[y]][w$q == k], w$pop[w$q == k], na.rm = TRUE))
    out[paste0(y, "_Q1")] <- m[1]; out[paste0(y, "_Q5")] <- m[2]; out[paste0(y, "_ratio")] <- m[1] / m[2]
  }
  out
}
hxq <- hx; hxq$rwi <- attrs$rwi[match(hxq$ward_id, attrs$ward_id)]
hxq <- hxq[!is.na(hxq$rwi), ]
o <- order(hxq$rwi); cp <- cumsum(hxq$pop[o]) / sum(hxq$pop); hxq$q[o] <- pmin(5, ceiling(cp * 5 - 1e-9))
hex_ratio <- c(tiles = NA)
for (s in intersect(c("S2_slow", "S2", "S3_slow", "S3"), scen)) {
  y <- if (grepl("_slow$", s)) paste0("L_all_", s) else paste0("cut_all_", s)
  v <- if (grepl("_slow$", s)) hxq[[y]] else as.numeric(hxq[[y]] %in% TRUE)
  m <- sapply(c(1, 5), function(k) { f <- hxq$q == k & !is.na(v); sum(v[f] * hxq$pop[f]) / sum(hxq$pop[f]) })
  nm <- if (grepl("_slow$", s)) paste0("L_", s) else paste0("cut_", s)
  hex_ratio[paste0(nm, "_Q1")] <- m[1]; hex_ratio[paste0(nm, "_Q5")] <- m[2]; hex_ratio[paste0(nm, "_ratio")] <- m[1] / m[2]
}
qs <- rbind(cbind(variant = "Base (all tiles)", as.data.frame(t(q_ratio_tiles(wd)))),
            cbind(variant = sprintf("Tiles >= %.1f km2 inside city", EDGE_TILE_KM2),
                  as.data.frame(t(q_ratio_tiles(wd[wd$area_km2 >= EDGE_TILE_KM2, ])))),
            cbind(variant = "Hexagon-level quintiles", as.data.frame(t(hex_ratio[names(q_ratio_tiles(wd))]))))
write_csv(qs, p_tab("08r_quintile_sensitivity.csv"))
print(qs)

# ---- Unit map -----------------------------------------------------
# [Revision, Nov 2026] S2 আর S3-এর map একই break-এ, যাতে রং সরাসরি তুলনা করা যায়
brk_L   <- c(0, 0.25, 0.5, 1, 2, 4, Inf); lab_L   <- c("0-0.25", "0.25-0.5", "0.5-1", "1-2", "2-4", "> 4")
brk_cut <- c(0, 1, 5, 10, 25, 50, 100);   lab_cut <- c("0-1", "1-5", "5-10", "10-25", "25-50", "50-100")
for (y in outcomes) {
  is_cut <- grepl("^cut_", y)
  v <- if (is_cut) 100 * st_drop_geometry(wd)[[y]] else st_drop_geometry(wd)[[y]]
  wd$cls <- cut(v, if (is_cut) brk_cut else brk_L, labels = if (is_cut) lab_cut else lab_L,
                include.lowest = TRUE, right = FALSE)
  g <- ggplot(wd) +
    geom_sf(aes(fill = cls), colour = "white", linewidth = 0.1) +
    scale_fill_brewer(palette = "OrRd", drop = FALSE, na.value = "grey85",
                      name = if (is_cut) "Residents cut off (%)" else "Mean extra travel\ntime (min)") +
    labs(title = paste0(sub("^(L|cut)_", "", y), ": ",
                        if (is_cut) "share of people cut off" else "average extra travel time",
                        ", by analysis unit")) +
    theme_map()
  save_map(g, paste0("08_unit_", y, ".png"))
}
