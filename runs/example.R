## A run: set what differs from global.R's defaults, then source it. Copy this file to define another
## run (e.g. another study area, GCM/SSP or replicate); don't copy global.R.
##   Rscript runs/example.R          (in tmux, for long runs)
## Outputs go to outputs/<runName>/rep<NN>/; summarise replicates with runs/summarise.R.

studyAreaName <- "Central_Laurentians"   # see R/studyAreaSpec.R
times <- list(start = 2020, end = 2060)
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
rep <- 1L
psp <- "climate"                         # or "ecozone"
# historical <- TRUE; times <- list(start = 1991, end = 2020)   # for a run on 1991-2020 climate
# runName <- "..."                       # optional; otherwise built from the settings above

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
source("global.R")
