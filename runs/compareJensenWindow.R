## Jensen gaps by species: single-year climate (original climateResponse run) vs the 7-year climate window.
library(data.table)

runs <- c(singleYear = "Southern_Laurentians_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse",
          window7 = "Southern_Laurentians_CNRM-ESM2-1_SSP370_pspEcozone_climateResponse_window")
jensen <- rbindlist(lapply(names(runs), function(r)
  fread(file.path("outputs", runs[[r]], "rep01", "gmcsJensen.csv"))[, climate := r]))

dcast(jensen, speciesCode ~ climate, value.var = c("jensenGrowthPct", "jensenMortality"))
