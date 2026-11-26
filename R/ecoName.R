#' Official name of a Canadian ecological framework unit
#'
#' Looks up the English name of an ecodistrict, ecoregion, ecoprovince or ecozone, so study area names
#' are not typed by hand.
#'
#' @param level one of `"ECODISTRIC"`, `"ECOREGION"`, `"ECOPROVINC"` or `"ZONE_NAME"`/`"ECOZONE"`: the
#'   field used to subset the shapefile (`ecoField` in the global scripts).
#' @param number the unit number(s), e.g. `207` or `"14.1"`.
#' @param namesCsv path to the CSV of names (columns `ECODISTRIC`, `NAME_EN`, `ECOREGION`, `ECOREGION_NAME_EN`,
#'   `ECOPROVINCE`, `ECOPROVINCE_NAME_EN`, `ECOZONE`, `ECOZONE_NAME_EN`).
#' @return the name with spaces replaced by underscores, e.g. `"Northern_Montane_Cordillera"`; several units are
#'   joined with `"-"`.
ecoUnitName <- function(level, number, namesCsv) {
  nm <- data.table::fread(namesCsv)
  cols <- switch(level,
                 ECODISTRIC = c("ECODISTRIC", "NAME_EN"),
                 ECOREGION = c("ECOREGION", "ECOREGION_NAME_EN"),
                 ECOPROVINC = , ECOPROVINCE = c("ECOPROVINCE", "ECOPROVINCE_NAME_EN"),
                 ECOZONE = , ZONE_NAME = c("ECOZONE", "ECOZONE_NAME_EN"),
                 stop("unknown level: ", level))
  lookup <- unique(nm[, .SD, .SDcols = cols])
  # compare as text, so 14.1 and "14.1" match
  out <- lookup[[2]][match(as.character(number), as.character(lookup[[1]]))]
  if (anyNA(out)) stop("no ", level, " named ", paste(number[is.na(out)], collapse = ", "), " in ", namesCsv)
  paste(gsub("[^A-Za-z0-9]+", "_", trimws(out)), collapse = "-")
}
