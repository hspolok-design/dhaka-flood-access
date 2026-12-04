# =====================================================================
# run_all.R  -  runs the full R pipeline in order
#
# Usage: open the repository folder as the working directory
# (for example, open dhaka-flood-hospital-access.Rproj in RStudio), then
#   source("scripts/run_all.R")
#
# Each script runs in a fresh R session (Rscript); its console output is
# written to outputs/logs/<script>.log. If a step fails, fix the cause and
# set START_FROM to that step number to resume.
#
# Google Earth Engine steps (scripts/*.js) run in the GEE Code Editor and
# are not called from here. See README.md, section "Run order".
# =====================================================================

START_FROM     <- 1      # resume from this step
RUN_2020_CHECK <- FALSE  # TRUE needs data/raw/gee_road_flood_depth.csv
RUN_TPI        <- TRUE   # 12_tpi_sensitivity.R (TPI-based S2 sensitivity)

steps <- c("01_study_area.R", "02_roads.R", "03_hospitals.R", "04_population_hex.R",
           "05_dry_routing.R", "06_flood_scenarios.R", "07_flood_routing.R",
           "prepare_wards.R", "08_equity.R", "09_critical_links.R", "10_sensitivity.R",
           if (RUN_2020_CHECK) "11b_flood_depth_check.R",
           if (RUN_TPI) "12_tpi_sensitivity.R",
           "13_revision_analyses.R", "16_revision2.R", "15_export_for_figures.R")

if (!file.exists("scripts/00_config.R"))
  stop("The working directory must be the repository root.")
need <- c("data/raw/s1_flood_mask.tif", "data/raw/worldpop.tif",
          "data/raw/hospitals_reviewed.csv", "data/raw/hotspots.csv",
          "data/raw/rwi_bangladesh.csv")
miss <- need[!file.exists(need)]
if (length(miss) > 0) stop("Missing input files (see data/DOWNLOAD.md): ",
                           paste(miss, collapse = ", "))

dir.create("outputs/logs", recursive = TRUE, showWarnings = FALSE)
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
t_all <- Sys.time()
for (i in seq_along(steps)) {
  if (i < START_FROM) next
  s <- steps[i]
  log <- file.path("outputs/logs", sub("\\.R$", ".log", s))
  message(sprintf("[%d/%d] %s  (%s) ...", i, length(steps), s, format(Sys.time(), "%H:%M")))
  t0 <- Sys.time()
  code <- system2(rscript, file.path("scripts", s), stdout = log, stderr = log)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  if (code != 0) {
    message(paste(tail(readLines(log, warn = FALSE), 20), collapse = "\n"))
    stop(sprintf("%s failed. Fix the cause, then set START_FROM <- %d and run again.", s, i),
         call. = FALSE)
  }
  w <- grep("skipped|Warning", readLines(log, warn = FALSE), value = TRUE)
  message(sprintf("   done, %.1f min%s", mins,
                  if (length(w)) sprintf(" (%d warning lines in the log)", length(w)) else ""))
}
message(sprintf("All steps finished in %.1f min.",
                as.numeric(difftime(Sys.time(), t_all, units = "mins"))))
