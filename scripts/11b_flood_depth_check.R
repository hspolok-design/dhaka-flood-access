# =====================================================================
# 11b_flood_depth_check.R  —  S2 নিয়মের ভিত্তি বাস্তব বন্যা দিয়ে যাচাই
# ---------------------------------------------------------------------
# Input : data/raw/gee_road_flood_depth.csv  (gee_flood_depth_check.js থেকে)
# Output: outputs/tables/11_flood_depth_summary.csv
#         outputs/tables/11_threshold_scan.csv
#
# চারটা প্রশ্নের উত্তর দেয়:
#   1. বাস্তবে যে রাস্তাগুলো ডুবেছিল, তাদের উচ্চতা কত? 3.47 m কোথায় পড়ে?
#   2. কোন percentile threshold বাস্তব বন্যার সাথে সবচেয়ে ভালো মেলে?
#   3. পানির উপরিতল (WSE) কত ছিল? FFWC-র নদীর উচ্চতার সাথে মেলে কি?
#   4. রাস্তায় পানি কত গভীর ছিল? 25% speed (slow variant) যুক্তিসঙ্গত কি?
# সব হিসাব রাস্তার দৈর্ঘ্য (len_m) দিয়ে weighted।
# =====================================================================

source("scripts/00_config.R")
suppressPackageStartupMessages(library(readr))

d <- read_csv(p_raw("gee_road_flood_depth.csv"), show_col_types = FALSE)
d <- d[d$elev_gee > -900 & !is.na(d$elev), ]
obs <- d$obs_flood == 1
w   <- d$len_m
wq  <- function(x, wt, p) {                 # weighted quantile
  o <- order(x); x <- x[o]; cw <- cumsum(wt[o]) / sum(wt)
  sapply(p, function(pp) x[which(cw >= pp)[1]])
}
km <- function(f) sum(w[f]) / 1000

message(sprintf("Road segments: %d (%.0f km); observed flooded: %.0f km (%.1f%%)",
                nrow(d), km(TRUE), km(obs), 100 * km(obs) / km(TRUE)))
if (sum(obs) < 30) stop("খুব কম রাস্তা ডুবেছে। GEE-তে অন্য তারিখ বা event চেষ্টা করুন।")

# ---- 1. ডুবে যাওয়া রাস্তার উচ্চতা --------------------------------
th_paper <- unname(wq(d$elev, w, S2_LOW_PERCENTILE))
q_obs <- wq(d$elev[obs], w[obs], c(.10, .25, .50, .75, .90))
share_below <- sum(w[obs & d$elev <= th_paper]) / sum(w[obs])

# ---- 2. Threshold scan: কোন percentile সবচেয়ে ভালো মেলে ------------
scan <- do.call(rbind, lapply(seq(0.05, 0.60, by = 0.01), function(p) {
  t <- unname(wq(d$elev, w, p))
  pred_elev <- d$elev <= t
  pred_s2   <- pred_elev | d$tpi <= -S2_TPI_DEPTH_M
  f <- function(pred) {
    tp <- sum(w[pred & obs]); c(precision = tp / sum(w[pred]), recall = tp / sum(w[obs]),
                                f1 = 2 * tp / (sum(w[pred]) + sum(w[obs])))
  }
  a <- f(pred_elev); b <- f(pred_s2)
  data.frame(percentile = p, threshold_m = round(t, 2),
             elev_only_precision = a[1], elev_only_recall = a[2], elev_only_f1 = a[3],
             s2_rule_precision = b[1], s2_rule_recall = b[2], s2_rule_f1 = b[3])
}))
best <- scan[which.max(scan$s2_rule_f1), ]
base_rate <- km(obs) / km(TRUE)

# ---- 3. পানির উপরিতল (WSE) --------------------------------------
ok_wse <- obs & d$wse_m > -900
wse_q <- wq(d$wse_m[ok_wse], w[ok_wse], c(.25, .50, .75))

# ---- 4. গভীরতা আর slow variant ----------------------------------
# Pregnolato et al. (2017): v(w) = 0.0009 w^2 - 0.5529 w + 86.9448 (km/h, w mm)
v <- function(mm) pmax(0, 0.0009 * mm^2 - 0.5529 * mm + 86.9448)
depth_for_slow <- uniroot(function(mm) v(mm) / v(0) - SLOW_FACTOR, c(0, 290))$root / 1000
dq <- wq(d$depth_m[obs], w[obs], c(.25, .50, .75, .90))
share_impassable <- sum(w[obs & d$depth_m > 0.30]) / sum(w[obs])
share_shallow    <- sum(w[obs & d$depth_m <= depth_for_slow]) / sum(w[obs])

# ---- 5. পেপারের S2 flag বনাম বাস্তব --------------------------------
s2 <- d$S2 == 1
agree <- c(
  s2_flooded_km = km(s2), observed_flooded_km = km(obs), both_km = km(s2 & obs),
  s2_precision = sum(w[s2 & obs]) / sum(w[s2]),
  s2_recall    = sum(w[s2 & obs]) / sum(w[obs])
)

summ <- data.frame(
  measure = c("Paper S2 elevation threshold (m)",
              "Observed-flooded roads: elevation p10 (m)", "p25", "median", "p75", "p90",
              "Share of observed-flooded road length below the paper threshold",
              "Base rate: share of all road length observed flooded",
              "Best-fit percentile (max F1, S2 rule)", "Best-fit threshold (m)",
              "Best-fit precision", "Best-fit recall",
              "Paper S2 flag: precision", "Paper S2 flag: recall",
              "Water surface on flooded roads: p25 (m)", "median", "p75",
              "Depth on flooded roads: p25 (m)", "median", "p75", "p90",
              "Depth giving 25% speed, Pregnolato (m)",
              "Share of flooded road length deeper than 0.30 m (impassable)",
              "Share of flooded road length at or below the 25%-speed depth"),
  value = round(c(th_paper, q_obs, share_below, base_rate,
                  best$percentile, best$threshold_m, best$s2_rule_precision, best$s2_rule_recall,
                  agree["s2_precision"], agree["s2_recall"],
                  wse_q, dq, depth_for_slow, share_impassable, share_shallow), 3)
)
# [Revision, Nov 2026] reviewer: numerator আর denominator km-এ
summ <- rbind(summ, data.frame(
  measure = c("Road length sampled (km)", "Observed-flooded road length (km)",
              "Observed-flooded length below elevation threshold (km)",
              "Observed-flooded length flagged by full S2 rule (km)"),
  value = round(c(km(TRUE), km(obs), km(obs & d$elev <= th_paper), km(obs & s2)), 2)))
write_csv(summ, p_tab("11_flood_depth_summary.csv"))
write_csv(scan, p_tab("11_threshold_scan.csv"))
print(summ, row.names = FALSE)
message("\nFFWC-র সাথে তুলনা: একই দিনের ডেমরা (বালু), মিরপুর (তুরাগ), টঙ্গী খালের পানির উচ্চতা ",
        "bulletin থেকে নিয়ে median WSE-র পাশে লিখুন। Datum এক কি না (PWD বনাম MSL) মিলিয়ে নিন।")
