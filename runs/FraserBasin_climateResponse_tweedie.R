## Fraser Basin climate response with a Tweedie mortality model (gmcsDataPrep mortalityObjective = "reg:tweedie",
## variance power 1.5), to compare with the squared-error run (same settings otherwise). Output:
## outputs/Fraser_Basin_CNRM-ESM2-1_SSP370_pspEcozone_tweedie_climateResponse/rep01/
studyAreaName <- "Fraser_Basin"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "ecozone"
response <- TRUE
responseCores <- 4L
mortalityObjective <- "reg:tweedie"

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
