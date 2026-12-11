## Southern Laurentians (ecoregion 99), PSPs from the Boreal Shield ecozone. Compare with
## SouthernLaurentians_pspClimate (same run, PSPs chosen by climate): both use grouped,
## out-of-sample cross-validation, so their R² are comparable.
studyAreaName <- "Southern_Laurentians"
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "ecozone"

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
