## Diagnostic: score the Fraser Basin models on held-out local plots (10% of the PSPs within 50 km of
## ecoregion 203, fixed seed, so both PSP selections hold out the same plots). Only model fitting matters:
## one year, and response = TRUE so Biomass_core is not run. `psp` from the PSP environment variable.
studyAreaName <- "Fraser_Basin"
times <- list(start = 2020, end = 2020)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- Sys.getenv("PSP", "ecozone")
holdout <- 0.1
response <- TRUE
responseCores <- 4L

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
