## Southern Laurentians climate response; `psp` from the PSP environment variable (default "ecozone"), e.g.
## PSP=all for the global model (runs/studyAreas_global.sh). Same settings as SouthernLaurentians_climateResponse_window.R.
studyAreaName <- "Southern_Laurentians"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
if (!exists("psp")) psp <- Sys.getenv("PSP", "ecozone")
response <- TRUE
responseCores <- 4L

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
