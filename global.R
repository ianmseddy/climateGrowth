## The one workflow for every run. Don't copy it to make a variant: settings that differ between runs
## are read from the variables below, which a run script (runs/*.R) sets before sourcing this file.
## Settings that prove better become the defaults here.
##
## Run-specific variables (defaults in brackets):
##   studyAreaName  a name in studyAreaSpec() ["Central_Laurentians"]
##   times          list(start, end) [2020 to 2060]
##   climateGCM     GCM for canClimateData ["CNRM-ESM2-1"]
##   climateSSP     SSP for canClimateData [370]
##   rep            replicate number [1]
##   historical     TRUE to drive the run with 1991-2020 historical climate instead of projections [FALSE]
##   psp            "climate" (PSPs chosen by climatic similarity to the study area), "ecozone" (PSPs
##                  in the study area's ecozone, from studyAreaSpec()) or "all" (every PSP: one global model)
##                  ["ecozone"; equal holdout skill in Southern Laurentians and Fraser Basin, and climate
##                  matching extrapolates more]
##   holdout        fraction of the PSPs within 50 km of the study area kept out of fitting, to score the
##                  models on local plots; for comparing setups only, keep 0 for final runs [0]
##   response       TRUE: no simulation; gmcsClimateResponse predicts growth and mortality for the initial,
##                  fixed cohorts under every projected year, every 1991-2020 year and the normal [FALSE]
##   runName        name of the run (scenario) [built from the above, without the replicate]
##
## Outputs: outputs/<runName>/rep<NN>/, one folder per replicate, as fireSense_summary and NRV_summary
## expect; summarise the replicates with runs/summarise.R (gmcsSummary, mode = "multi").

repos <- c("https://predictiveecology.r-universe.dev", getOption("repos"))
source("https://raw.githubusercontent.com/PredictiveEcology/pemisc/refs/heads/development/R/getOrUpdatePkg.R")

getOrUpdatePkg(c("Require", "SpaDES.project"), c("1.0.1.9003", "0.1.1.9037")) # only install/update if required
getOrUpdatePkg(c("reproducible", "SpaDES.core"), c("21.2.99999", "2.1.8.9999"))
# generic absolute path for anybody; but individual can change
projectDir <- getwd()

## run settings: a run script's values, else these defaults
setDefault <- function(name, value) if (!exists(name, envir = globalenv(), inherits = FALSE)) assign(name, value, envir = globalenv())
setDefault("studyAreaName", "Central_Laurentians")
setDefault("times", list(start = 2020, end = 2060))
setDefault("climateGCM", "CNRM-ESM2-1")
setDefault("climateSSP", 370)
setDefault("rep", 1L)
setDefault("historical", FALSE)
setDefault("psp", "ecozone")
setDefault("holdout", 0)
setDefault("response", FALSE)
setDefault("responseCores", NA_integer_)
## xgboost objective of the mortality model (gmcsDataPrep `mortalityObjective`); runs with another objective are
## named with it (e.g. "_tweedie"), so they don't overwrite the default runs
setDefault("mortalityObjective", "reg:squarederror")
stopifnot(psp %in% c("climate", "ecozone", "all"))
## climate scenario label, formatted as fireSense_summary's `climateScenario` (e.g. 'CNRM-ESM2-1_SSP370')
climateScenario <- if (isTRUE(historical)) "historical" else paste0(climateGCM, "_SSP", climateSSP)
setDefault("runName", paste(c(studyAreaName, climateScenario, paste0("psp", tools::toTitleCase(psp)),
                              if (holdout > 0) paste0("holdout", round(100 * holdout)),
                              if (mortalityObjective != "reg:squarederror") sub("^reg:", "", mortalityObjective),
                              if (isTRUE(response)) "climateResponse"),
                            collapse = "_"))
repDir <- sprintf("rep%02d", rep)
message("Run: ", runName, " / ", repDir)

source("R/ecoName.R")
source("R/studyAreaSpec.R")
saSpec <- studyAreaSpec(studyAreaName)
ecoNumber <- saSpec$number
ecoNamesCsv <- reproducible::prepInputs(url = "https://drive.google.com/file/d/12XhMO89LCTS8eu2RPhzpGGHUlXaCwa9x/view?usp=drive_link",
                                        targetFile = "ecodistrict_names.csv", destinationPath = "inputs", fun = NA)
# official name, looked up from the number so it can't drift from the area actually simulated (still checked
# when a label is used, for areas joining several units)
ecoName <- ecoUnitName(saSpec$field, ecoNumber, ecoNamesCsv)
if (!is.null(saSpec$label)) ecoName <- saSpec$label
ecoNumberLabel <- if (length(ecoNumber) > 1) paste0(min(ecoNumber), "-", max(ecoNumber)) else ecoNumber
# hybrid and unspecified spruce are treated as Engelmann (SCANFI maps the hybrid; the PSPs record it inconsistently)
sppToEngelmann <- c("Pice_eng_gla", "Pice_sp")

## climate driving the run: projected years, or (historical) the observed years, stored as "projected"
## because that is where climateYear and LandR.CS read annual climate from
climVars <- c("a_MAT" = "MAT", "a_CMI" = "CMI", #strong support for inclusion - e.g Luo and Chen
              "aMAP" = "MAP", #weak correlation with other variables, so include (only 0.66 with summer precip.)
              # "a_MSP" = "MSP", #"a_FFP" = "FFP" #summer precip, frost-free period,
              # "a_AHM" = "AHM",
              #apparently seasonal normals aren't available :( might be fixed soon
              "a_DD5" = "DD5", "aDD_0" = "DD_0", #
              "a_SHM" = "SHM")
#dropped summer precip, frost-free period, summer precip (may-sep), and summer moisture index
#I believe we want to include summer heat moisture
## growth and mortality respond to the mean climate of the `climateWindow` years ending in each climate year
## (gmcsDataPrep sets it from its fitting data: the median interval, under the 10-year maxIntervalPeriod).
## climateRunIn is the number of years requested BEFORE the start year: 9 gives 2011-2020 for a 2020 start,
## i.e. 10 years including the start year, enough for a window of up to 10 (projections begin in 2011)
climateRunIn <- 9
annualClimate <- if (isTRUE(historical)) {
  LandR.CS::makeClimateVariables(climVars, "historical", years = (times$start - climateRunIn):times$end,
                                 storeAs = "projected")
} else {
  LandR.CS::makeClimateVariables(climVars, "projected", years = (times$start - climateRunIn):2100)
}
## the climate response also needs the 1991-2020 years, which make up the normal (for the Jensen gap)
if (isTRUE(response) && !isTRUE(historical)) {
  annualClimate <- c(annualClimate, LandR.CS::makeClimateVariables(climVars, "historical", years = 1991:2020))
}

modules <- c("PredictiveEcology/gmcsDataPrep@development",
             "PredictiveEcology/Biomass_borealDataPrep@development",
             # ecoregionLayer: BEC zones (BC), Natural Subregions (AB), ecodistricts elsewhere
             "PredictiveEcology/localEcozones@main",
             "PredictiveEcology/canClimateData@development")
modules <- c(modules, if (isTRUE(response)) {
  # predictions for the fixed initial cohorts; no succession
  "PredictiveEcology/gmcsClimateResponse@main"
} else {
  c("PredictiveEcology/Biomass_core@gmcs",
    "PredictiveEcology/climateYear@development",
    "PredictiveEcology/gmcsSummary@main")
})

#TODO: pass normal 
inSim <- SpaDES.project::setupProject(
  paths = list(inputPath = "inputs", 
               # one folder per run; outputs/ is gitignored
               outputPath = file.path("outputs", runName, repDir), 
               modulePath = "modules", 
               projectPath = getwd(), 
               cachePath = "cache"),
  packages = c(
    "PredictiveEcology/reproducible", 
    "PredictiveEcology/SpaDES.core@development (>= 3.2.1.9077)", # dirnamesFromSet(), repFiles() for gmcsSummary multi mode
    "terra" # "leaflet", "tidyterra",
  ), # for StudyArea visualization below
  require = c("usethis", "ianmseddy/LandR.CS@development (>= 2.1.0.9004)"),
  useGit = "ianmseddy",
  times = times,
  options = list(
    "~/googledriveAuthentication.R", # has the above lines; each user can create their own file
    # absolute path: a relative token cache failed to refresh mid-run under Rscript
    gargle_oauth_cache = normalizePath(".secret"),
    repos = unique(c("predictiveecology.r-universe.dev", 'https://dmlc.r-universe.dev', getOption("repos"))),
    spades.moduleCodeChecks = FALSE,
    Require.cloneFrom = Sys.getenv("R_LIBS_USER"),
    terra.memfrac = 0.1,
    reproducible.destinationPathShared = "~/data",
    LandR.mergeHybridSpruce = "engelmann"
  ),
  modules = modules,
  studyArea = studyAreaFromSpec(saSpec, paths$inputPath),
  rasterToMatch = {
    rtm <- terra::rast(studyArea, res = c(240, 240), vals = 1) |>
      reproducible::postProcess(maskTo = studyArea)
  },
  # without studyAreaPSP, gmcsDataPrep chooses PSPs by climatic similarity to the study area
  studyAreaPSP = if (psp %in% c("ecozone", "all")) studyAreaPSPFromSpec(saSpec, paths$inputPath, all = psp == "all") else NULL,
  sppEquiv = {
    species <- LandR::speciesInStudyArea(studyArea = studyArea, dPath = paths$inputPath, sppEquivCol = "LandR")
    sppEquiv <- LandR::sppEquivalencies_CA[LandR %in% species$speciesList,]
    sppEquiv[LANDIS_traits != "",] #Popu bal and popu tre are just "aspen"
    sppEquiv[LandR %in% sppToEngelmann, LandR := "Pice_eng"]
    # eastern white cedar has no LANDIS trait code; use the generic Thuja traits (defined for the Boreal Shield)
    sppEquiv[LandR == "Thuj_occ", LANDIS_traits := "THUJ.SPP.ALL"]
  },
  # PSP species names are standardised with this table (gmcsDataPrep); merge the same spruce as in sppEquiv
  sppEquivLong = {
    sppEquivLong <- data.table::copy(LandR::sppEquivalencies_CA)
    # "spruce" (hybrid and unspecified) has no PSP biomass equation, so those trees would get zero biomass
    sppEquivLong[LandR %in% sppToEngelmann, `:=`(LandR = "Pice_eng", PSP = "engelmann spruce")]
  },
  climateVariablesForGMCS = climVars,
  # the normals that anomalies are measured against
  climateVariables = c(annualClimate,
                       LandR.CS::makeClimateVariables(climateVariablesForGMCS, "historical", years = "1991_2020",
                                                      yearType = "historical_period")
  ), 
  cceArgs = list(quote(historicalClimateRasters),#need for normals 
                 quote(gcsModel),
                 quote(mcsModel), 
                 quote(climateVariablesForGMCS),
                 quote(currentClimateRasters),
                 # climate window: LandR.CS averages projectedClimateRasters over the climateWindow years
                 # ending in climateYear; other modules still read single-year currentClimateRasters
                 quote(climateWindow),
                 quote(projectedClimateRasters),
                 quote(climateYear)),
  params = list(
    .globals = list(
      dataYear = 2020,
      # canClimateData uses these to select the projection
      climateGCM = climateGCM,
      climateSSP = climateSSP,
      # label only (gmcsSummary)
      climateScenario = climateScenario,
      .runName = paste(runName, repDir, sep = "_"),
      .plots = "png",
      sppEquivCol = "LandR", # will get a warning if this is not here
      .useCache = c(".inputObjects", "Init"),
      # also a cache key for study-area inputs, so it names the area only, not the run
      .studyAreaName = paste0(ecoName, ecoNumberLabel, "_2020")
    ), 
    gmcsDataPrep = list(
      minTrees = 10,
      minMeasures = 2,
      QCaction = c(2), 
      minDBH = 9.1, #7 for BC, 9 for many places. min DBH is all over the place, sometimes 0, sometimes 9
      # depending on jurisdiction, place, and year. 9 is defensible as a cut-off but we lose info about young plots. 
      PSPperiod = c(1950, 2020),
      climateMatchThreshold = 1, # SD of the study area's climate; used without studyAreaPSP
      climateMatchMinPlots = 1000,
      holdoutFraction = holdout,
      holdoutBuffer = 50000,
      mortalityObjective = mortalityObjective
    ), 
    Biomass_core = list(
      growthAndMortalityDrivers = "LandR.CS", 
      gmcsGrowthLimits = c(33,300)
    ),
    # after the projections end, climateYear samples a climate year; sample only years whose climate window
    # (<= 10 years) lies within the projections, i.e. not the run-in years
    # NA: the module default (half the cores, at most 8)
    gmcsClimateResponse = list(
      cores = responseCores
    ),
    climateYear = list(
      samplingRange = times$start:2100
    )
  )
)


outSim <- SpaDES.core::simInitAndSpades2(inSim)
