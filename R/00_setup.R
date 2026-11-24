# =============================================================================
# 00_setup.R: packages, paths and project parameters
# Run the scripts from the project root (open the .Rproj file).
# =============================================================================

# ---- Packages -------------------------------------------------------------------
packages <- c("dplyr", "readr", "tidyr")
missing_pkgs <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})

# ---- Paths ----------------------------------------------------------------------
path_raw       <- file.path("data", "raw")
path_processed <- file.path("data", "processed")
path_outputs   <- "outputs"

f_events <- file.path(path_raw, "athlete_events.csv")
f_noc    <- file.path(path_raw, "noc_regions.csv")

if (!file.exists(f_events)) {
  stop("Cannot find ", f_events, ". Open the project from the .Rproj file ",
       "and check that athlete_events.csv is in data/raw/.")
}
dir.create(path_processed, showWarnings = FALSE, recursive = TRUE)
dir.create(path_outputs,   showWarnings = FALSE, recursive = TRUE)

# ---- Data extension -----------------------------------------------------------------
# TRUE: also use data/raw/athlete_events_2018_2024.csv (Winter 2018 and 2022,
# Summer 2020 and 2024), created by R/01_build_extended_data.R. FALSE: Kaggle
# data only (1896-2016). The last observed year is taken from the data itself.
include_extension <- TRUE

# ---- Survival parameters ----------------------------------------------------------

# Years of follow-up needed to infer that an athlete has left Olympic
# competition: if their last appearance was in (last observed year) minus this value
# or earlier (8 years = two more Games without returning), it counts as an exit
# (status = 1). Otherwise the athlete is right-censored (status = 0).
followup_years <- 8

# An athlete who "exits" after their last appearance is dated one Olympic
# cycle later, i.e. 4 years after that appearance.
gap_years <- 4
