## Climate response of the fixed initial forest of the Southern Laurentians (no succession): predictions under
## each projected year 2020-2060, each 1991-2020 year and the normal, and the Jensen gap. Run once with each
## PSP selection to compare the two models' climate response.
studyAreaName <- "Southern_Laurentians"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "ecozone"                         # then "climate"
response <- TRUE

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
