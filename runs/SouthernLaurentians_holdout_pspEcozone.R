## Diagnostic: score the ecozone-based PSP selection on the same held-out local plots as the other
## SouthernLaurentians_holdout_* run (10% of the PSPs within 50 km of ecoregion 99, fixed seed).
## Only the model fitting matters, so the simulation is a single year.
studyAreaName <- "Southern_Laurentians"
times <- list(start = 2020, end = 2020)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "ecozone"
holdout <- 0.1

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
