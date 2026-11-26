repos <- c("https://predictiveecology.r-universe.dev", getOption("repos"))
source("https://raw.githubusercontent.com/PredictiveEcology/pemisc/refs/heads/development/R/getOrUpdatePkg.R")

getOrUpdatePkg(c("Require", "SpaDES.project"), c("1.0.1.9003", "0.1.1.9037")) # only install/update if required
getOrUpdatePkg(c("reproducible", "SpaDES.core"), c("21.2.99999", "2.1.8.9999"))
# generic absolute path for anybody; but individual can change
projectDir <- getwd()

ecozoneName <- "Montane Cordillera" #for studyAreaPSP
ecodistrictName <- "Bowron_Valley" #for studyArea
ecodistrictNumber <- 986
ecoprovinceNumber <- "14.1"
ecoprovinceName <- "Northern_Montane_Cordillera" # not used for labels; see ecoUnitName() below
ecoregionNumber <- 207 # Eastern Continental Ranges (~39,000 km2); small enough for quick test runs
ecoregionName <- "Eastern_Continental_Ranges"
climateNormal <- 1981:2010 
# climateNormal should correspond to the age of the data used for simulation
ecoprovinceUrl <- "https://sis.agr.gc.ca/cansis/nsdb/ecostrat/province/ecoprovince_shp.zip"
ecodistrictUrl <- "https://sis.agr.gc.ca/cansis/nsdb/ecostrat/ecodistrct/ecodistrct_shp.zip"
ecoregionUrl <- "https://sis.agr.gc.ca/cansis/nsdb/ecostrat/region/ecoregion_shp.zip"


#TODO: make function that switches between ecoprovince and ecodistrict - this is annoying
# ecoName is set below, from ecoNumber
ecoNumber <- ecoregionNumber
ecoField <- "ECOREGION"
ecoUrl <- ecoregionUrl
# official name, looked up from the number so it can't drift from the area actually simulated
ecoNamesCsv <- reproducible::prepInputs(url = "https://drive.google.com/file/d/12XhMO89LCTS8eu2RPhzpGGHUlXaCwa9x/view?usp=drive_link",
                                        targetFile = "ecodistrict_names.csv", destinationPath = "inputs", fun = NA)
source("R/ecoName.R")
ecoName <- ecoUnitName(ecoField, ecoNumber, ecoNamesCsv)
#these are kept in by LandR::sppInStudyArea but are inconsequential in the Columbia study area
sppToDrop <- c("Abie_ama", "Tsug_mer", "Alnu_rub", "Lari_lar", "Pice_sit")
# hybrid and unspecified spruce are treated as Engelmann (SCANFI maps the hybrid; the PSPs record it inconsistently)
sppToEngelmann <- c("Pice_eng_gla", "Pice_sp")

#TODO: pass normal 
inSim <- SpaDES.project::setupProject(
  paths = list(inputPath = "inputs", 
               outputPath = "outputs_historical", 
               modulePath = "modules", 
               projectPath = getwd(), 
               cachePath = "cache"),
  packages = c(
    "PredictiveEcology/reproducible", 
    "PredictiveEcology/SpaDES.core@development", 
    "terra" # "leaflet", "tidyterra",
  ), # for StudyArea visualization below
  require = c("usethis", "ianmseddy/LandR.CS@development (>= 2.0.0.9005)"),
  useGit = "ianmseddy",
  times = list(start = 1991, end = 2020),
  options = list(
    "~/googledriveAuthentication.R", # has the above lines; each user can create their own file
    repos = unique(c("predictiveecology.r-universe.dev", 'https://dmlc.r-universe.dev', getOption("repos"))),
    spades.moduleCodeChecks = FALSE,
    Require.cloneFrom = Sys.getenv("R_LIBS_USER"),
    terra.memfrac = 0.1,
    reproducible.inputPaths = "~/data",
    LandR.mergeHybridSpruce = "engelmann"
  ),
  functions = "R/makeClimateVariablesForModule.R",
  modules = c("ianmseddy/gmcsDataPrep@development", 
              "PredictiveEcology/Biomass_borealDataPrep@development", 
              # ecoregionLayer: BEC zones (BC), Natural Subregions (AB), ecodistricts elsewhere
              "PredictiveEcology/localEcozones@main",
              "PredictiveEcology/Biomass_core@gmcs", 
              "PredictiveEcology/canClimateData@development",
              "PredictiveEcology/climateYear@development",
              "PredictiveEcology/gmcsSummary@gmcs-pixel-maps"),
  studyArea = {
    sa <- reproducible::prepInputs(url = ecoUrl, 
                                   destinationPath = paths$inputPath, 
                                   fun = "terra::vect")
    targetCRS <- terra::crs("EPSG:3348")
    # EPSG:3348 (NAD83(CSRS) / Statistics Canada Lambert) are commonly used for large areas of Canada. 
    sa <- sa[sa[[ecoField]][,1] %in% ecoNumber,]  |>
      terra::project(targetCRS) 
    sa <- terra::buffer(sa, 5000)
    return(sa)
  },  
  rasterToMatch = {
    rtm <- terra::rast(sa, res = c(240, 240), vals = 1) |>
      reproducible::postProcess(maskTo = sa)
  },
  studyAreaPSP = {
    ecozones <- reproducible::prepInputs(url = "https://sis.agr.gc.ca/cansis/nsdb/ecostrat/zone/ecozone_shp.zip",
                                         destinationPath = paths$inputPath)
    ecozones <- ecozones[ecozones$ZONE_NAME == ecozoneName,]
  },
  sppEquiv = {
    species <- LandR::speciesInStudyArea(studyArea = studyArea, dPath = paths$inputPath, sppEquivCol = "LandR")
    # spp <- grep("_Spp", species$speciesList, invert = TRUE, value = TRUE)
    # column <- LandR::equivalentNameColumn(spp, LandR::sppEquivalencies_CA)
    sppEquiv <- LandR::sppEquivalencies_CA[LandR %in% species$speciesList,]
    sppEquiv[LANDIS_traits != "",] #Popu bal and popu tre are just "aspen"
    sppEquiv <- sppEquiv[!LandR %in% sppToDrop]
    sppEquiv[LandR %in% sppToEngelmann, LandR := "Pice_eng"]
  },
  # PSP species names are standardised with this table (gmcsDataPrep); merge the same spruce as in sppEquiv
  sppEquivLong = {
    sppEquivLong <- data.table::copy(LandR::sppEquivalencies_CA)
    # "spruce" (hybrid and unspecified) has no PSP biomass equation, so those trees would get zero biomass
    sppEquivLong[LandR %in% sppToEngelmann, `:=`(LandR = "Pice_eng", PSP = "engelmann spruce")]
  },
  climateVariablesForGMCS = c("a_MAT" = "MAT", "a_CMI" = "CMI", #strong support for inclusion - e.g Luo and Chen
                              "aMAP" = "MAP", #weak correlation with other variables, so include (only 0.66 with summer precip.)
                              # "a_MSP" = "MSP", #"a_FFP" = "FFP" #summer precip, frost-free period,
                              # "a_AHM" = "AHM", 
                              #apparently seasonal normals aren't available :( might be fixed soon
                              "a_DD5" = "DD5", "aDD_0" = "DD_0", #
                              "a_SHM" = "SHM"),
  #dropped summer precip, frost-free period, summer precip (may-sep), and summer moisture index
  #I believe we want to include summer heat moisture
  # historical annual layers are named "projected_*" so they land in projectedClimateRasters,
  # which downstream modules expect
  climateVariables = c(makeClimateVariablesForModule(unname(climateVariablesForGMCS), type = "historical",
                                                     years = 1991:2020, yearType = "historical_years") |>
                         setNames(paste0("projected_", unname(climateVariablesForGMCS))),
                       makeClimateVariablesForModule(unname(climateVariablesForGMCS), type = "historical", 
                                                     years = "1991_2020", yearType = "historical_period")
  ), 
  cceArgs = list(quote(historicalClimateRasters),#need for normals 
                 quote(gcsModel),
                 quote(mcsModel), 
                 quote(climateVariablesForGMCS),
                 quote(currentClimateRasters)),
  params = list(
    .globals = list(
      dataYear = 2020,
      # canClimateData uses these to select the projection; gmcsSummary only records them as labels
      climateGCM = "CNRM-ESM2-1",
      climateSSP = 370,
      .plots = "png",
      sppEquivCol = "LandR", # will get a warning if this is not here
      .useCache = c(".inputObjects", "Init"),
      .studyAreaName = paste0(ecoName, ecoNumber, "_hist1991_2020")
    ), 
    gmcsDataPrep = list(
      minTrees = 10,
      minMeasures = 2,
      QCaction = c(2), 
      minDBH = 9.1, #7 for BC, 9 for many places. min DBH is all over the place, sometimes 0, sometimes 9
      # depending on jurisdiction, place, and year. 9 is defensible as a cut-off but we lose info about young plots. 
      PSPperiod = c(1950, 2020)
    ), 
    Biomass_core = list(
      growthAndMortalityDrivers = "LandR.CS", 
      gmcsGrowthLimits = c(33,300)
    )
  )
)


outSim <- SpaDES.core::simInitAndSpades2(inSim)
