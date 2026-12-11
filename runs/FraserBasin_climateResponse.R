## Climate response of the fixed initial forest of the Fraser Basin (BC, ecoregion 203), with the climate window
## from gmcsDataPrep. `psp` may be set before sourcing (runs/studyAreas_climateResponse.sh runs both).
studyAreaName <- "Fraser_Basin"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
if (!exists("psp")) psp <- Sys.getenv("PSP", "ecozone")
response <- TRUE
responseCores <- 4L

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
