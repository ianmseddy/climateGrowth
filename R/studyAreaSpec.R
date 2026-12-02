#' Definition of a named study area
#'
#' One place to add or change study areas. Each entry gives the ecological framework level used to cut the
#' shapefile, the unit number, and the ecozone whose PSPs are used.
#'
#' @param name study area name; one of `"Central_Laurentians"`, `"Eastern_Continental_Ranges"`,
#'   `"Bowron_Valley"`, `"Northern_Montane_Cordillera"`.
#' @return a list with `field` (shapefile field, see `ecoUnitName()`), `number` and `ecozone`
#'   (`ZONE_NAME` of the ecozone for `studyAreaPSP`).
studyAreaSpec <- function(name) {
  switch(name,
         Central_Laurentians = list(field = "ECOREGION", number = 101, ecozone = "Boreal Shield"), # Quebec boreal
         Southern_Laurentians = list(field = "ECOREGION", number = 99, ecozone = "Boreal Shield"), # Quebec; most QC PSPs
         Eastern_Continental_Ranges = list(field = "ECOREGION", number = 207, ecozone = "Montane Cordillera"), # ~39,000 km2; quick test runs
         Bowron_Valley = list(field = "ECODISTRIC", number = 986, ecozone = "Montane Cordillera"),
         Northern_Montane_Cordillera = list(field = "ECOPROVINC", number = "14.1", ecozone = "Montane Cordillera"),
         stop("unknown study area: ", name))
}

#' Download URL of the ecological framework shapefile for a level
#'
#' @param field shapefile field, as in `studyAreaSpec()$field`.
ecoShapeUrl <- function(field) {
  base <- "https://sis.agr.gc.ca/cansis/nsdb/ecostrat/"
  switch(field,
         ECODISTRIC = paste0(base, "ecodistrct/ecodistrct_shp.zip"),
         ECOREGION = paste0(base, "region/ecoregion_shp.zip"),
         ECOPROVINC = paste0(base, "province/ecoprovince_shp.zip"),
         ZONE_NAME = paste0(base, "zone/ecozone_shp.zip"),
         stop("unknown level: ", field))
}

#' Study area polygon for a spec
#'
#' @param spec output of `studyAreaSpec()`.
#' @param dPath directory for downloads.
#' @param crs projection; EPSG:3348 (NAD83(CSRS) / Statistics Canada Lambert) is commonly used for large areas of Canada.
#' @param buffer buffer in metres.
#' @return a projected, buffered `SpatVector`.
studyAreaFromSpec <- function(spec, dPath, crs = "EPSG:3348", buffer = 5000) {
  sa <- reproducible::prepInputs(url = ecoShapeUrl(spec$field), destinationPath = dPath, fun = "terra::vect")
  sa <- sa[sa[[spec$field]][, 1] %in% spec$number, ] |>
    terra::project(crs)
  terra::buffer(sa, buffer)
}

#' Ecozone polygons for the PSP study area
#'
#' @param spec output of `studyAreaSpec()`.
#' @param dPath directory for downloads.
studyAreaPSPFromSpec <- function(spec, dPath) {
  ecozones <- reproducible::prepInputs(url = ecoShapeUrl("ZONE_NAME"), destinationPath = dPath)
  ecozones[ecozones$ZONE_NAME %in% spec$ecozone, ]
}
