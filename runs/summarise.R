## Summarise the replicates of one scenario: gmcsSummary in multi mode reads outputs/<runName>/rep<NN>/ and
## writes tables, maps (mean and SD across replicates) and figures to outputs/<runName>/.
## Set the same scenario variables as the run scripts (they build `runName`), and the replicates.
studyAreaName <- "Southern_Laurentians"
climateGCM <- "CNRM-ESM2-1"
climateSSP <- 370
psp <- "ecozone"
reps <- 1:10
# runName <- "..."                       # optional; otherwise built as in global.R

options(repos = c(CRAN = "https://cran.rstudio.com/"))  # Rscript has no CRAN mirror set
historical <- if (exists("historical")) historical else FALSE
climateScenario <- if (isTRUE(historical)) "historical" else paste0(climateGCM, "_SSP", climateSSP)
if (!exists("runName"))
  runName <- paste(studyAreaName, climateScenario, paste0("psp", tools::toTitleCase(psp)), sep = "_")
simOutputPath <- file.path("outputs", runName)
stopifnot(dir.exists(simOutputPath))

outSim <- SpaDES.core::simInitAndSpades(
  times = list(start = 0, end = 0),
  modules = "gmcsSummary",
  paths = list(modulePath = "modules", outputPath = simOutputPath, cachePath = "cache"),
  params = list(gmcsSummary = list(mode = "multi", reps = as.integer(reps), simOutputPath = simOutputPath,
                                   climateScenario = climateScenario, .studyAreaName = studyAreaName,
                                   .runName = runName))
)
