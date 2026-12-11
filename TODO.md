# TODO

## gmcsDataPrep

- [ ] **PSPperiod bounds should be inclusive.** `prepModelData()` filters `MeasureYear > min(PSPperiod) & MeasureYear < max(PSPperiod)`, so `PSPperiod = c(1950, 2020)` keeps 1951-2019 only. Make it `>=`/`<=` (same for the `PSPclimData` line, which also isn't assigned). Consider raising the upper bound (e.g. 2025): recent remeasurements improve the models, especially the new BC data. Needs reruns of the ecozone runs (Fraser Basin, Wabasca), ideally before more results are drafted.
- [ ] **Mortality objective: test Tweedie in all three areas.** It never took effect before: `objective` was passed
  to `runXGBOOST()` but used neither in caret tuning nor in the fold fits (commented out, and misspelt
  `reg::tweedie`). Now wired through as gmcsDataPrep params `mortalityObjective` (default `reg:squarederror`, i.e.
  unchanged) and `tweedieVariancePower` (1.5), passed identically to caret and xgboost. Earlier "no improvement"
  was judged on BC only and probably on train RMSE. Compare in Fraser Basin, Wabasca and Southern Laurentians with
  holdout R²/RMSE (and a deviance or calibration check, since R² on raw mortality favours squared error), then
  decide. Predictions are on the response scale with either objective, so LandR.CS needs no change.
- [ ] **Climate file name.** A changed `PSPclimData` URL does not force a new download if `PSP_climate_climatena.csv` already exists; give each export a new targetFile name.
- [ ] **Minimum species share of stand biomass (decided: share threshold).** No such filter exists; only
  `minSampleForSpecies` (1000 obs overall) and `minTrees` (10 trees per plot, all species). In the Fraser Basin
  fitting data, 33% of species x plot x interval rows are <= 5% of stand biomass (14% < 1%); their log growth is
  ~1.5x as variable and 82% have zero mortality. Add a parameter (e.g. `minSpeciesShare`, share of stand biomass
  at the start of the interval) and compare holdout skill at 0, 5 and 10%. Note LandR applies the models to every
  cohort, minor ones included, so check predictions for minor cohorts don't degrade.

## Fitting data extent

- [ ] **Use more PSPs than one ecozone.** Leaning towards more data: e.g. Boreal Plain + Boreal Shield for
  Wabasca (shared species: Pice_mar, Pice_gla, Popu_tre, Pinu_ban, Betu_pap, Lari_lar, Abie_bal). Options:
  `studyAreaPSP` as a union of ecozones in `studyAreaSpec()`; or all boreal PSPs with ecozone (or climate) as
  covariates. Trade-off: more data and wider climate coverage (less extrapolation under 2060 climate) vs. mixing
  regional populations and site conditions. Test with the same held-out local plots (holdout runs), as for the
  PSP selection comparison; check projections as well as skill, since skill alone did not separate ecozone and
  climate-matched selections.

- [ ] **One global model (all PSPs, no ecozone filter).** Plan with Monday's reduced-variable comparison (shared
  holdout setup). For: much wider climate coverage (less extrapolation under 2060 climate), one model and one
  climate window for all areas, no ecozone boundaries to justify. Against/watch: climate means can encode region
  ("regional in disguise"); one dummy per species across regions (populations, site); jurisdiction protocol
  differences (min DBH, plot size, remeasurement) may line up with climate - consider a jurisdiction covariate;
  BC/QC dominate the data. Implement `psp = "all"` in global.R with an explicit "no spatial filter" option in
  gmcsDataPrep (currently no `studyAreaPSP` means climate matching). Score on the same held-out local plots per
  area, and compare projections.

## Uncertainty

- [ ] **Prediction uncertainty for growth and mortality.** Currently only point predictions (mean of 5 fold
  models). Options, cheapest first:
  - Fold spread: the 5 fold models already give 5 predictions; their range is a (narrow) model-uncertainty proxy,
    for free. Not a prediction interval.
  - Quantile regression: xgboost `objective = "reg:quantileerror"` with `quantile_alpha = c(0.025, 0.5, 0.975)`
    fits all three quantiles in one model (xgboost >= 2.0). Gives prediction intervals for observations
    (includes plot-level noise), so wide; caret tuning would need a pinball-loss metric. For mortality, combine
    with Tweedie question (quantile loss replaces it).
  - Bootstrap by plot: refit on resampled plots (e.g. 50-100x) for confidence intervals on the mean response and
    on projections. Most expensive (each fit ~15-30 min per model per area), but the right thing for "how certain
    is the projected climate effect", and propagates naturally through gmcsClimateResponse (one projection per
    bootstrap model).
  Decide what the paper needs: uncertainty in the mean climate effect (bootstrap) vs. in individual stands
  (quantiles). Large overhead either way; maybe bootstrap only the climate-response runs, not full simulations.

## gmcsClimateResponse

- [x] **Shared y scale on climateResponse_growth.png.** (Dec 11: fixed scale for both figures; uncommitted) `plotClimateResponse()` (R/plots.R, line ~28) facets
  species with `scales = "free_y"`, so panels can't be compared by eye. Use a fixed scale for growth (% of
  reference); maybe for mortality too, or keep free there if one species dominates. Consider the same limits across
  study areas for the paper figures.
- [x] **Mortality figure as % of reference.** (Dec 11: done in gmcsClimateResponse, `minPrevalence` param; uncommitted) Mortality is plotted as a difference (g/m²/yr), so species with high
  baseline mortality dominate and panels can't share a scale. Add `mortalityVsNormalPct` and
  `mortalityVsHistoricalPct` (100 × mortality / reference, per pixelGroup then biomass-weighted, as for growth) to
  `predictClimates()` and plot those, with a shared y scale. Watch for pixelGroups with reference mortality near 0
  (ratios blow up): use the ratio of species means instead, or floor the reference. Species means are 100+ g/m²/yr
  in the runs so far, so that level is safe. Decided: ratio of species means (prototype in the Dec 11 session,
  computed from gmcsClimateBySpecies.csv). Exclude species present on < 5% of forested pixels (presence = >= 1%
  cover in the 2020 species layers): drops Tsug_het (BC), Pinu_res (QC) in the current runs.

## global.R

- [x] Removed `climateNormal <- 1981:2010` (unused; the modules use 1991-2020).

## PSP treatment

- [ ] **Minimum DBH from the data.** One global `minDBH` (9.1 cm in global.R; module default 9.7) drops plots tagged
  above it and trees below it everywhere. Tagging limits differ by jurisdiction and era (BC ~4, AB 7.3, SK 9.7/7.1,
  QC 9, NB 5, NFI 9), so a single value either wastes small trees in BC or keeps inconsistent plots elsewhere; the
  maximum per plot is not right either. Ideas, none chosen yet:
  - per-ecozone (or per study area) threshold: the smallest DBH that keeps most of the fitting plots;
  - per-plot threshold = the plot's own maximum tagging limit across its measurements (consistent within a plot,
    which is what growth/mortality between censuses needs), with the threshold as a covariate or a filter;
  - check the sensitivity: fit at 2-3 thresholds and compare holdout skill and projections.
  The key requirement: within a plot, the same threshold at every census (otherwise ingrowth is an artefact).
- [ ] **Insect damage exclusion (MPB, spruce budworm).** Current state (PSPclean 1.0.0.9011, via gmcsDataPrep's
  `getPSP()` call, which passes no `codesToExclude`, so the per-source defaults apply):
  - BC: `codesToExclude = "IBM"` (mountain pine beetle) only. Spruce budworm (western: IDW) is not excluded.
  - AB: cause 3 (mountain pine beetle) only. Cause 1 (spruce budworm) is not excluded.
  - NFI: `"IB"` (bark beetles).
  - SK, QC: nothing excluded (QC has no damage codes in PSPclean). Eastern spruce budworm in QC is not handled at all.
  - **Implement damage handling for QC in PSPclean (priority).** QC tables (MFFP placettes-échantillons permanentes):
    - `STATION.txt`, per plot measurement: `PERTURB` (disturbance during the measurement) and `ORIGINE` (stand
      origin). `dataPurification_QCPSP()` already drops plots with other codes, but keeps PERTURB
      `EL, DP, CHP, BRP, VEP, CHT, CH, DLD` and ORIGINE `BR, CHT, DT, ES`. EL is most likely "épidémie légère" (light
      insect outbreak, typically spruce budworm) and ES "épidémie sévère" (stand originating after a severe one).
      Among the 6,229 QC plots PSPclean returns: EL in 1,125 plots, DP 326, CHP 641, ES origin 270.
      Removal is by whole plot (any measurement with a bad code), not by interval.
    - `DENDRO_ARBRES.txt`, per tree measurement: `CAUS_DEFOL` (cause of defoliation, codes A, I, C, D, H, P),
      `DEFOL_MIN`/`DEFOL_MAX` (% defoliation), `ETAT` (tree status, with dead classes). Not used by PSPclean.
      In the returned plots: I 15,384 tree records in 1,043 plots; A 16,855 in 2,492; C 2,877 in 914; D, H, P fewer.
    - Next: confirm the code meanings in the MFFP PEP data dictionary (normes d'inventaire), especially EL, DP,
      CAUS_DEFOL I/A, and ETAT dead classes; then decide on dropping EL intervals, and on a tree/interval rule from
      CAUS_DEFOL = insect with high DEFOL_MAX.
  - **BC plot-level flag?** There is no explicit MPB field at plot level in the FAIB tables we load (faib_header,
    faib_plot_header, faib_sample_byvisit; trees have DAM_AGNA-E). There is `faib_header$SITE_CONDITION_CODE`, and
    PSPclean keeps plots of every condition. Of the 5,287 BC plots PSPclean returns: OK 2,695, REL 1,206,
    DIS 547, PAR 454, DES 233, LOS 152. DES/DIS/LOS (and REL?) sound like destroyed, disturbed, lost and relocated,
    but the definitions need checking in the FAIB data dictionary, and they say nothing about the cause or the date
    (a plot destroyed in 2015 still has good intervals before then). Check whether FAIB has a separate MPB monitoring
    flag (e.g. a project/sample type for MPB-tracking plots) not in these four tables.
  - Plot-level rule (all sources): drop plot-intervals where trees flagged with the excluded agents exceed some
    share of biomass or stems, instead of (or as well as) dropping only the flagged trees.
  - Exclusion is by tree (`excludeAllObs = TRUE` drops every measurement of a damaged tree), not by plot. A plot
    hit by an outbreak stays in, minus its marked trees, so its mortality is underestimated rather than removed.
    Decide: drop whole plot-intervals above some damaged fraction, or keep the tree-level rule.
  - Budworm defoliation mostly reduces growth before killing trees, and is often not recorded as a damage agent on
    surviving trees; outbreak maps (e.g. QC/AB aerial survey) may be needed to flag affected intervals.
- [ ] **Climate variables: reduced set (scheduled Mon Dec 14).** Drop MAT, MAP, DD_0 and their anomalies; use
  DD5, CMI, SHM and their anomalies (6 predictors instead of 12). Consider adding NFFD (frost-free days; plus its
  anomaly) as a frost/winter variable. Rationale: in the Fraser Basin fitting data the current 12 are ~3-4
  independent signals (MAT-DD5 r = 0.97, MAT-DD_0 -0.96, CMI-MAP 0.94, a_CMI-aMAP 0.90, a_MAT-aDD_0 -0.87), so
  xgboost splits importance arbitrarily and the SHAP ranking can't be read per variable. On data hunger:
  xgboost needs observations, not more correlated predictors; redundant variables add little information. Compare
  with the current set on holdout skill (same held-out plots) and projections, in all three areas. If skill holds,
  the reduced set is easier to justify and interpret. Possibly per study area in the end (reluctantly), if the
  important variables genuinely differ by region.
  - Literature check: variable choice in PSP climate-growth/mortality studies (Peng et al. 2011; Chen & Luo 2015;
    Hember et al. 2017; Girardin et al. 2016; Searle & Chen 2017; Mirabel et al. 2023 - verify citations).
  - Seasonal variables (CMD_sm, Tmax_sm, MSP): `global.R` notes seasonal normals were not available; check whether
    the gap is in ClimateNA or canClimateData's normal rasters.
- [ ] **(Lower priority) Extremes for mortality.** Mortality likely responds to extreme years more than interval
  means. Fit the mortality model on the most extreme value in each census interval, in the direction assumed to
  raise mortality (e.g. minimum CMI, maximum SHM / Tmax / CMD), instead of the interval mean. A big departure:
  - Growth and mortality covariates are then built differently (`pspIntervals()` in gmcsDataPrep, and
    LandR.CS's covariate functions for prediction), so the two models no longer share one climate table.
  - Prediction must match: the window extreme instead of the window mean (no blending for mortality), i.e. the
    worst year in the trailing `climateWindow`. `windowClimate()` would need a `fun` argument (mean/min/max per
    variable).
  - Anomalies of extremes need a matching reference (e.g. the extreme of a typical window in 1991-2020), not the
    normal's mean.

## Runs

- [ ] Shutdown segfault (exit 139) after outputs are written, every run; cause unknown.
- [ ] Southern Laurentians: rerun on the new PSP data (ecozone) for the final results.

## Validation: SCANFI 2000 -> 2025 hindcast

- [ ] Start from SCANFI 2000 (`dataYear = 2000`), drive with observed annual climate 2000-2025
  (`historical = TRUE`), compare the simulated forest with SCANFI 2025. Tests the whole system (models, how
  Biomass_core applies them, LANDIS succession), which PSP holdouts can't.
  - Set up through `global.R` (no separate global): `dataYear` as a run variable, `historical = TRUE`,
    `times = 2000-2025`. Only the evaluation (comparison with SCANFI 2025) in a separate script.
  - Disturbance: once fire is added, use historical fire and harvest modules (observed NFDB/NBAC fires,
    CanLaD/NTEMS harvest) in place of simulated fire, so disturbed pixels are simulated as disturbed rather than
    masked. Until then, mask pixels burned or harvested 2000-2025 (and consider MPB/budworm).
  - Baseline: the same run without climate sensitivity (`growthAndMortalityDrivers = "LandR"`); the climate
    effect must improve on it to be detectable over 25 years.
  - Check: Biomass_borealDataPrep supports `dataYear = 2000` with SCANFI; SCANFI 2025 availability; consistency
    between SCANFI years (version differences look like change); SCANFI error vs. the 25-year change.
  - Stricter independence: fit on PSP measurements up to 2000 only (`PSPperiod`).
  - Compare: total biomass change, species shares, by age class; pixel and landscape summaries.
