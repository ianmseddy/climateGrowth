## As runs/SouthernLaurentians_climateResponse.R, but with the climate window (growth and mortality respond to the
## mean climate of the climateWindow years ending in each year). Separate runName keeps the earlier
## single-year output for comparison of the Jensen gaps.
studyAreaName <- "Southern_Laurentians"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "ecozone"
response <- TRUE
responseCores <- 4L  # 8 forked workers lost 22 of 66 climates (attempt 2)
runName <- "Southern_Laurentians_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse_window"

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
