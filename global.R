## Packages are installed by expt.R before any worker starts; workers only read the library.
## Running this file alone needs only SpaDES.project and Require.
## Run from the project folder (workers and the IDE do); site.R holds what differs per machine.
site <- source("site.R", local = TRUE)$value

# tmux panes report interactive() == TRUE; batch workers run inside tmux
userInteractive <- interactive() && !nzchar(Sys.getenv("TMUX"))

## "a=1,b=2" -> list(a = 1, b = 2): the numeric key=value settings of a queue column (.spreadCrpsWeights, .ignitionXgb)
numKV <- function(x) {kv <- strsplit(strsplit(x, ",")[[1]], "="); as.list(setNames(as.numeric(vapply(kv, `[`, "", 2L)), vapply(kv, `[`, "", 1L)))}

## Attribution runs (.attrib, expt.R FS_SET=attrib), arms A and B (observed fires): the parent modules without the two that predict
## ignitions and spread (fireSense_ignitionPredict, fireSense_spreadPredict; fireSense_dataPrepPredict then prepares nothing for them)
observedFireModules <- c("PredictiveEcology/canClimateData@modsForFireSense", "PredictiveEcology/climateYear@modsForFireSense",
                         "PredictiveEcology/localEcozones@development", "PredictiveEcology/Biomass_borealDataPrep@modsForFireSense",
                         "PredictiveEcology/Biomass_regeneration@development", "PredictiveEcology/Biomass_core@modsForFireSense",
                         paste0("PredictiveEcology/fireSense_", c("ELFs", "dataPrepFit", "ignitionFit", "spreadFit", "dataPrepPredict", "burn"),
                                "@development"),
                         "PredictiveEcology/fireSense_summary@modsForFireSense")

inSim <- SpaDES.project::setupProject(
  defaultDots = list(.basePath = site$basePath, # inputs, outputs, cache, scratch and shared data live here
                     .rep = 1,
                     .ELFind = "4.3",
                     .SSP = 370,
                     .GCM = "CNRM-ESM2-1", # or "NRV"
                     # NRV run archive. Each campaign uploads to its own Drive folder, with its own ledger there, so the old
                     # campaign stays usable until the new one is complete (then its ledger replaces nrvRuns.rds, which setupProject(alreadyRun = ) reads)
                     .uploadGSdir = "https://drive.google.com/drive/folders/188ERmd1k6s6YMv3wHtnHQHD7pgLseBjf?usp=drive_link",
                     .archiveLedger = NA_character_, # e.g. "nrvRuns_2026-11-04.rds": each upload adds a row to it in .uploadGSdir; NA: no row
                     # fitting window: vegetation is strictly before the fire year, so the first SCANFI V2 year
                     # (1985) feeds 1986; the end is the last year of historical climate.
                     # expt.R checks this line against climateData::latestHistoricalYear().
                     .fireYears = c(1986L, 2025L),
                     .spreadDoFit = FALSE,            # the spread fit (fireSense_dataPrepFit, fireSense_spreadFit). FALSE (default, no accidental fits): never fit,
                                                      # read the ledger (missing or empty: the latest production fits, fireSenseUtils::readFitLedger);
                                                      # NA: fit only if no ledger fit; TRUE: always refit. expt.R's fit steps set it (FS_RF_DOFIT*)
                     .ignitionDoFit = FALSE,          # the ignition and escape fits (fireSense_ignitionFit), as .spreadDoFit
                     .spreadFitMode = "fit",          # or "fit,validate"
                     .heldOutFold = NA_integer_,      # 1 or 2 fits only that fold
                     .spreadProfileAt = NA_character_, # NA: off; e.g. "-20,-10,0,10,20": the job fits nothing and profiles the ledger's spread fit at these values (fireSense_spreadFit mode "profile")
                     .spreadProfileCoefs = NA_character_, # with .spreadProfileAt: NA every covariate coefficient; "fuel" the fuel biomass ones; or names, comma-separated
                     .spreadProfileReps = NA_character_, # with .spreadProfileAt: evaluations per profile point; NA: the module default profileReps
                     .spreadFitFileSuffix = "", # "": the newest production fit, resolved below (no Google login needed: fireSenseUtils#275, reproducible::CacheGeoLs()); name a suffix to use another fit
                     .acceptUrlChange = FALSE,        # TRUE (FS_ACCEPT_URL_CHANGE, one launch only): keep a local file whose sidecar names another url if it passes CHECKSUMS.txt (reproducible#744)
                     .ledgerTesting = FALSE,          # FALSE: fireSenseUtils' default fit-ledger Drive folders (production); TRUE (FS_LEDGER_TESTING, experiments): each ledger's "testing" folder, so spread and ignition fits, and latestSpreadFits, read and write there
                     .spreadCovariates = NA_character_, # NA: the module default ("all"); "none": intercept-only spread formula; "fuel"/"climate": one group only (fireSense_dataPrepFit spreadCovariates; the null arm)
                     .spreadClimateSplit = NA,        # NA: the module default (FALSE); TRUE: the spread climate as a between-year and a within-year term (fireSense_dataPrepFit spreadClimateSplit)
                     .saveFitTables = NA,             # NA: none; "ignition,escape": dataPrepFit writes those fit tables (fireSense_dataPrepFit#119)
                     .spreadLink = NA_character_,     # NA: the module default ("powerLaw"); or "ceiling", "climateOutside", "powerLawSmooth", "richards"
                     .spreadLowerAsymptote = NA_character_, # NA: the module default lowerAsymptote (fireSenseUtils::spreadProbFloor, 0.13); links "powerLawSmooth" and "richards" only, at least fireSenseUtils::spreadLowerAsymptoteMin
                     .spreadRichardsNu = NA_character_, # NA: the module default richardsNu (0.5); link "richards" only; "0" = Gompertz
                     .spreadWeighted = NA_character_, # NA: the module default (FALSE, every fire weighs 1); or "log", "sqrt" (fireSenseUtils sizeWeight())
                     .spreadGateRefusal = NA_character_, # NA: the module default ("minLik"); "simulate": gate-refused years are simulated and scored
                     .spreadReps = NA_character_, # NA: the module default objfunFireReps; e.g. "100"
                     .spreadCrpsWeights = NA_character_, # NA: fireSenseUtils::crpsWeightsDefault(); e.g. "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=16.5"
                     .spreadTests = NA_character_,    # NA: the module default DEoptimTests; or e.g. "SNLL_FS,pitAD" (comma-separated)
                     .spreadInitialPop = NA_character_, # NA: the module default (DEoptim draws, or calibration passing sets); or an .rds matrix, NP x names(lower)
                     .spreadInitialPopMethod = NA_character_, # NA: the module default ("calibration"); or "emulator" (fireSense_spreadFit#98)
                     .spreadSdBounds = NA_character_, # NA: the module default (0,10); or e.g. "0,1" (bounds of the year-effect SD); "NA": no year effect
                     .spreadFireSdBounds = NA_character_, # NA: the module default (0,10; whole-landscape fits only); or e.g. "0,1" (bounds of the per-fire SD); "NA": no per-fire effect
                     .prepAreaMult = NA_character_,   # NA: the module default (10 * multiplier(size)); or e.g. "40": the fit buffers' multiplier
                     .spreadPowerLawShape = NA_character_, # NA: the module default powerLawShape (1); or e.g. "2" (curvature of the power-law spread link)
                     .spreadPcAtP50 = NA,             # NA: the module default powerLawPcAtP50 (FALSE); TRUE: p_c fixed at the calibrated p50 (spreadFit#141)
                     .spreadClimate = NA_character_,  # NA: the module default spreadClimate ("predictor"); "ceiling": climate moves the power-law ceiling toward p50 (spreadFit#140)
                     .spreadCoefSigns = NA_character_, # NA: the module default coefSigns ("free"); "constrained": drought and fuel terms >= 0, youngAge <= 0 (the sign rules before spreadFit#143)
                     .spreadSizeLikDf = NA_character_, # NA: the module default sizeLikDf (5); or e.g. "30" (df of the per-fire t size likelihood)
                     .deoptimWindow = 300L,           # DEoptim early stop: generations over which the population median must stop improving (clusters.deoptimConvergenceWindow)
                     .deoptimMinGenerations = 350L,   # DEoptim early stop: never before this many generations (clusters.deoptimMinGenerations)
                     .wholeLandscape = NA,            # NA/FALSE: buffered spread fit; TRUE: every fire spreads on the whole ELF (fireSense_spreadFit wholeLandscapeSpread + fireSense_dataPrepFit wholeLandscapeSpreadCovariates)
                     .hindcastYear = NA_integer_,     # a SCANFI year makes this job a hindcast
                     .hcAllSets = FALSE,              # TRUE: one hindcast job runs every fitted spread parameter set, 20 reps (5 sets x 4; fireSense_spreadPredict paramSetByReplicate)
                     .hcIgnitions = NA_character_,    # NA: the module default ("predicted"); "observedEscapes": a hindcast spreads each year's observed escapes (spread alone)
                     .hcReplaySave = FALSE,           # TRUE: a hindcast saves its replay files (dataPrepPredict, burn replaySave), the reference of a replay hindcast (expt.R FS_SET=fasthc)
                     .replayFrom = NA_character_,     # a replay hindcast (FS_SET=fasthc): the reference job's folder; its covariates and ignitions are replayed, only spread is run
                     .fastTag = NA_character_,        # a replay hindcast and its score: the folder is hindcast<ledger>_fast<tag>
                     .paramSets = NA_character_,      # a replay hindcast: .rds/.csv of spread parameter sets (fireSense_spreadPredict paramSets); NA: the ledger's
                     .repsPerSet = 1L,                # with .paramSets: reps per set
                     .covariateFrom = NA_character_,  # a score of a replay hindcast: the reference hindcast folder its climate covariate is read from (fireSimulator_validation covariatePath)
                     .scoreBySet = NA,                # fireSimulator_validation bySet: NA scores by set when the runs hold more than one set
                     .attrib = NA_character_,         # NA: not an attribution run; "A"-"D": the vegetation from SCANFI 1985 to the last fire year, A observed fires + observed harvest, B observed fires only, C simulated fires + observed harvest, D simulated fires only
                     .hcYearEffects = NA_character_,  # NA: the module default ("draw"); "fitted": a hindcast uses each fit year's fitted ignition/escape multipliers (fireSense_burn yearEffects; fits from fireSense_ignitionFit >= 1.2.0.9013)
                     ## Phase 4 (expt.R's FS_SET=score): the job runs fireSimulator_validation alone. It scores the hindcasts of every
                     ## ELF that has finished all .hcYears, pooled, and writes wave1.rds, wave1_results.csv and validation.html
                     .score = FALSE,
                     .hcYears = paste(1986:2024, collapse = ","), # the years scored (expt.R FS_HC_YEARS)
                     .scoreSkip = NA_character_,      # ELFs left out of the scoring, comma-separated
                     .cohortRemoveSuppressed = NA_character_,   # NA: off; "relativeB,minAgeFrac" e.g. "0.01,0.75" (Biomass_core#131)
                     .cohortSquash = NA_character_,             # NA: off; "interval,width[,width...]" e.g. "100,20" (breaks LandR-CBM)
                     .cohortEstablishmentLimit = NA_character_, # NA: off; "interval,minCohorts" e.g. "20,5"
                     .ageDisturbanceSources = NA_character_, # NA: Biomass_borealDataPrep default ("NFDB"); "all": NFDB + NBAC + CanLaD (incl. harvest) set stand age and youngAge (BbDP#159)
                     .ignitionSpatialField = NA_character_, # NA: the module default ("none"); "twoStage": spatial field on the ignition fit (ignitionFit#65)
                     .ignitionYearClimate = NA_character_, # NA: the module default ignitionYearClimate ("CMDsm", ignitionFit#61); "none": no year-level climate term; or a climate column
                     .escapeYearClimate = NA_character_, # NA: the module default (no escape year-climate term); or a climate column, e.g. "CMDsm" (ignitionFit)
                     .yearClimateShape = NA_character_, # NA: the module default ("loglinear"); "logistic": S-curve for both ignition year-climate terms
                     .yearClimateWeights = NA_character_, # NA: the module default ("equal"); "climate": extreme years decide the year-climate slope
                     .annualAreaYearWeights = NA_character_, # NA: the module default ("equal"); "climate": extreme-climate years count more in the annual-area term (spreadFit)
                     .annualClimateCovariate = NA_character_, # NA: the module default ("CMDsm"); the climate covariate behind annualAreaYearWeights and crpsWeights climateSlope
                     .spreadClimateCurve = NA,        # NA: the module default (FALSE); TRUE: extra softplus curve term per spread climate variable (dataPrepFit)
                     .ignitionXgb = NA_character_,    # NA: the module defaults (fireSense_ignitionFit xgb*, as hard-coded before 1.2.0.9014); e.g. "xgbMaxDepth=5,xgbLearningRate=0.05,xgbNrounds=1500,xgbEarlyStopping=50" (ignition and escape fits)
                     .fireCauses = NA_character_,     # NA: the module defaults; e.g. "natural,unknown": fireSenseUtils::fireCauseCodes() groups for the fits (dataPrepFit) and the hindcast's observed fires (fireSense_summary)
                     .phase1Only = FALSE,             # TRUE: build every input and cache, then stop before the fit (a 1-CPU Slurm job)
                     .phase2Only = FALSE,             # TRUE: fit if this ELF has no fit, then stop; neither phase: fit if needed, then predict
                     .workerMemoryGB = NA_real_,      # NA: the fireSenseUtils default per worker; the ELF's mean worker GB, so a run name with no fit record is budgeted as its Slurm request was
                     .cacheChaining = TRUE,           # FALSE: spades.cacheChaining off
                     .fitQueue = NA_character_,       # phase 1: a fit queue .rds; skip an ELF the fits have claimed or the idle fit workers will claim next
                     .afterQueue = NA_character_,     # phase 2: a phase-1 queue .rds; wait while phase 1 is building this ELF (RUNNING)
                     .diagFile = NA_character_,       # diagnostic: an R file to source, e.g. trace() calls
                     .rprofPrefix = NA_character_,    # diagnostic: profile the run to <prefix>_<ELF>_<pid>.out
                     .cores = site$cores,
                     .times = list(start = 2020, end = 3020),
                     # parent: canClimateData, climateYear, fireSense, localEcozones,
                     # Biomass_borealDataPrep, Biomass_regeneration, Biomass_core
                     .modules = c("PredictiveEcology/LandR_ClimateSensitiveSimulator@development",
                                  # not in the parent: they need restricted PSP data
                                  "PredictiveEcology/Biomass_speciesFactorial@development",
                                  "PredictiveEcology/Biomass_speciesParameters@development",
                                  "PredictiveEcology/NRV_summary@modsForFireSense",
                                  "PredictiveEcology/burnSummaries@modsForFireSense")),
  # A hindcast holds year Y's vegetation static and draws Y's climate (see fireSenseUtils::hindcastSetup)
  .hc = !is.na(.hindcastYear),
  .hcSetup = if (.hc) fireSenseUtils::hindcastSetup(.hindcastYear, allSets = .hcAllSets, ignitions = .hcIgnitions),
  .fast = !is.na(.replayFrom),
  ## "" (no ledger named): the newest production fit, by name, so the ledger files and output folders say which fit was used
  .spreadFitFileSuffix = if (nzchar(.spreadFitFileSuffix)) .spreadFitFileSuffix else
    fireSenseUtils::newestLedgerSuffix("spread", .fireYears, destinationPath = file.path(.basePath, "inputs")),
  .hcSuffix = paste0(.spreadFitFileSuffix, if (identical(.hcIgnitions, "observedEscapes")) "_obsEsc", if (identical(.hcYearEffects, "draw")) "_yeDraw", if (!is.na(.fastTag)) paste0("_fast", .fastTag)), # hindcast and score folders: an observedEscapes hindcast is kept apart; an explicit FS_HC_YEAR_EFFECTS=draw too (2026-11-27: _obsEsc holds the fitted-year-effects run)
  .attrib = if (!is.na(.attrib) && !.attrib %in% c("A", "B", "C", "D")) stop(".attrib must be A, B, C or D") else .attrib,
  .attribObserved = .attrib %in% c("A", "B"), # the year's observed fires burn (fireSense_burn ignitionSource "observedPolygons"); C, D simulate them
  .attribHarvest = .attrib %in% c("A", "C"),  # the harvest CanLaD records (historicHarvest, replayed through Biomass_genericDisturbance)
  .spreadDoFit = if (.hc || .attribObserved) FALSE else .spreadDoFit, # a hindcast only predicts from a ledger fit (its own ledger's, else the latest production fits). So do A and B: they need no fit, only the ledger row's species and land-cover groups
  .ignitionDoFit = if (.hc || .attribObserved) FALSE else .ignitionDoFit,
  .NRV = identical(.GCM, "NRV"),
  .score = isTRUE(as.logical(.score)), # NA in a queue whose other rows score (FS_SET=chain): not a score row
  .scoreYears = as.integer(strsplit(.hcYears, ",")[[1]]),
  .phase = if (.phase1Only && .phase2Only) stop(".phase1Only and .phase2Only are both TRUE")
           else if (.phase1Only) "inputs" else if (.phase2Only) "fit" else "all", # fireSenseUtils::fireSensePhases
  .ELFind = .ELFind,
  .rep = .rep, # without it, a .rep from the queue does not reach params$.globals
  # only dots written here are returned in inSim: a defaultDots value the queue did not set is not a variable after setupProject
  .fitQueue = .fitQueue, .afterQueue = .afterQueue, .diagFile = .diagFile, .rprofPrefix = .rprofPrefix,
  .uploadGSdir = .uploadGSdir, .archiveLedger = .archiveLedger, .GCM = .GCM, .SSP = .SSP,
  paths = list(outputPath = if (.score) file.path(.basePath, "outputs", paste0("score", .hcSuffix))
                            else if (.hc) SpaDES.project::pathBuild(pre = file.path(.basePath, "outputs", paste0("hindcast", .hcSuffix)), .ELFind, .hindcastYear, .rep)
                            else if (!is.na(.attrib)) SpaDES.project::pathBuild(pre = file.path(.basePath, "outputs", "attrib"), .ELFind, .attrib, .rep) # one folder per arm: A-D of an ELF and rep must not overwrite each other
                            ## a fit's outputs (DEoptim progress, figures) are per ledger: fits of one ELF under different
                            ## suffixes (e.g. weightings) ran at once and wrote the same DEoptimProgress file, 2026-10-24
                            else if (isTRUE(.spreadDoFit) || isTRUE(.ignitionDoFit)) SpaDES.project::pathBuild(pre = file.path(.basePath, "outputs", paste0("fit", .spreadFitFileSuffix)), .ELFind, .GCM, .SSP, .rep)
                            else SpaDES.project::pathBuild(pre = file.path(.basePath, "outputs"), .ELFind, .GCM, .SSP, .rep),
               cachePath = file.path(.basePath, "cache"),
               scratchPath = file.path(.basePath, "scratch"),
               inputPath = SpaDES.project::pathBuild(pre = file.path(.basePath, "inputs"), .ELFind)), # inputs vary by ELF only: not by rep, GCM or SSP (projected climate tiles carry GCM_ssp in their own folder); the folder is in prepared inputs' cache keys
  # the outputs folder may arrive as its symlink target, so name the run by what is below ".../outputs/"
  runName = gsub("/", "_", sub("^.*/outputs/", "", paths$outputPath)),
  ## an attribution run starts at the SCANFI year before the first fire year (1985, whose vegetation feeds 1986) and ends at the last fire year
  times = if (.hc) .hcSetup$times else if (!is.na(.attrib)) list(start = min(.fireYears) - 1L, end = max(.fireYears)) else .times,
  modules = if (.score) "fireSimulator_validation" # modules/; none of the fire-model modules
            else if (.hc && .fast) paste0("fireSense_", c("dataPrepPredict", "spreadPredict", "burn", "summary")) # replay: no climate, vegetation, fit or ELF modules
            else if (.hc) .hcSetup$modules # a hindcast cannot use the parent: it would bring the vegetation modules
            else c(if (.attribObserved) c(observedFireModules, .modules[!grepl("LandR_ClimateSensitiveSimulator", .modules)]) else .modules,
                   if (.attribHarvest) c("PredictiveEcology/historicHarvest@development", "camillegiuliano/Biomass_genericDisturbance@main")),
  # only what this file itself calls or configures; modules list their own in reqdPkgs
  packages = c("PredictiveEcology/SpaDES.core@development (>= 3.2.1.9077)",      # 9077: repFiles() for NRV_summary (FOR-CAST base); 9071: save init skips already-saved outputs rows (#534); 9056: nested init keeps dot-named outputs (#516); event hits keep duplicate events (#505); spades.cacheKeyReachable (#500), cacheKey = FALSE (#503); module version out of event cache keys (#501); module globalVariables() (#496) without the self-referencing simList (#498), cache hit restores own outputs only (#495), chain jump restores changed objects (#497)
               "PredictiveEcology/reproducible@development (>= 3.3.0.9007)",     # 9095: CacheGeoLs() (#698); a short download is never kept, downloads staged in destinationPath (#668); clearCache(cacheId) lists only those ids (#666); offline-safe prepInputs (#657-#659) and CacheGeo with no Google credentials (#664); Copy(), the reproducible.* options and their defaults
               "PredictiveEcology/SpaDES.project@development (>= 1.2.0.9041)",   # 9041: the modules' floor; 9034: experiment groups, a whole fit/hindcast/score campaign in one call (#219); 9033: every library of packagePath kept (#218); 9031: experiment*(devPackages = ) starts workers on a dev library, no packagePath here (#216); 9028: optionsCache()/optionsBatch(), queue helpers for runJob() (#210); workers start from a launcher file (#202); params merge, .rep from the caller, per-worker terra/GDAL defaults
               "PredictiveEcology/clusters@development (>= 0.0.95)",          # 0.0.95: requestedWorkers(), the worker count a cores setting gives (#72; spreadFit sizes its start population with it); 0.0.93: host-speed and fit-memory ledgers written at rebalance and fit end, not every generation (#70); 0.0.92: every library of the run reaches workers and remote hosts, run libraries first (#69); 0.0.91: a rebuilt cluster keeps every worker (#68); clusters.maxWorkersPerHost (#58), across all fits on a host (#59)
               "PredictiveEcology/fireSenseUtils@development (>= 0.2.3.9206)",   # 9206: ledger folders listed with no Google login (CacheGeoLs, #275); 9203: newestLedgerSuffix() (#274); 9202: readFitLedger() (#273); 9182: separate spread/ignition ledger folders, elfCacheFolder(); 9181: climate in the power-law ceiling, spreadLinkInputs() (#250); 9180: ledger readers without suffix arguments (#249); 9179: readSpreadFitLedger(escapeDefinition) (dataPrepFit 1.3.0.9038+); 9177: spread interactions centred (#242); 9176: climateRasterToDataTable() with no climate layers (#241); 9175: tsdTable(), clearYoungAge() (#239); 9174: latest fits by writtenAt (#240); 9173: readYearEffects() (#237); 9172: scoreFireSizesByYear(), spreadFitInSampleSizesTxt (#238); 9171: spreadHasCovariates(), a ~ 1 spread fit is scored (#236); 9169: fitDataNeeded() (#234); 9168: escapeProbPerIgnition, yearEffects (#232); 9167: objective terms (#233); 9165: lower asymptote at least 0.001 (#230); 9162-9164: spread links "powerLawSmooth" and "richards", checkLinkParams() (#229), SpaDES.tools >= 2.2.0.9004; 9161: coreFractionTxt, coreFraction left unscaled (#228); 9156: wholeLandscape spread with SpaDES.tools spreadCpp(link =) (needs SpaDES.tools >= 2.2.0.9002), no per-replicate gc, no gates under gateRefusal "simulate", re-score caches keyed on shipped data (#219); 9155: plotELFs() metric colours not covered by `which`, colour bar beside the map (#218); 9154: the whole library path reaches the DEoptim cluster (#217); 9153: optional top-fire area share CRPS term (#216); 9151: fire figures count the same fires on both sides, escape = one pixel in ha (#214); 9150: fire figures use every replicate, median fire size (#213); 9148: plotELFs() metricCol/metricTitle/metricRange, the NRV map (#212); 9147: phase-1 stops before the fit (#211); 9144: SNLL_FS and the threshold calibration removed (#209); 9142: predict-only "latest" ledgers (#206); 9140: runJob(), hindcastSetup(), 9 GB per spread-fit worker (#199); makeFireSenseLCC() CWIM destinationPath (#178); ELFsNotFitted(): Prairie grassland 10.2 left out like the Arctic (#177); yearEffectMultiplier()/yearEffectSD() (#171), fuelCovsToCoarse() (#172) with fuel in the stackAndExtract cache key (#173); ledger suffix, xgbObjective(), hindcastObserved()$points, powerLaw link + calibratePowerLaw() (#167, #168), ELFmetricsFilename() (#170)
               "qs2"),                                                           # reproducible.cacheSaveFormat
  require = c("reproducible", "terra"),
  options = c(
    list("~/googledriveAuthentication.R"), # each user's gargle settings
    SpaDES.project::optionsCache(),
    SpaDES.project::optionsBatch(),
    list(
      SpaDES.project.strict = TRUE, # stop on any error setupProject would otherwise tolerate and skip (Eliot 2026-11-03)
      LandR.assertions = FALSE,
      reproducible.destinationPathShared = file.path(.basePath, "data"),
      reproducible.acceptUrlChange = isTRUE(.acceptUrlChange),
      fireSenseUtils.spreadFitLedgerFolder = if (isTRUE(.ledgerTesting)) fireSenseUtils::spreadFitLedgerFolder(testing = TRUE),
      fireSenseUtils.ignitionFitLedgerFolder = if (isTRUE(.ledgerTesting)) fireSenseUtils::ignitionFitLedgerFolder(testing = TRUE),
      reproducible.urlRemap = "https://raw.githubusercontent.com/PredictiveEcology/PredictiveEcology.org/main/scripts/arbutus_manifest_SCANFI_v2_clean.csv",
      ## NRCan's download host (download-telecharger.services.geo.ca: CanLaD, Pre-CanLaD) answers 403 to a .tif
      ## request unless it carries a full browser user agent (Eliot 2026-12-09)
      reproducible.useragent = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0 Safari/537.36",
      clusters.deoptimConvergenceWindow = as.integer(.deoptimWindow), # DEoptim early stop: judge over 300 generations ...
      clusters.deoptimMinGenerations = as.integer(.deoptimMinGenerations), # ... and never before 350 (Eliot 2026-11-03; was 400/600 since 2026-10-16); wl<arm> trials 400/400 (2026-11-08)
      clusters.maxWorkersPerHost = site$maxWorkersPerHost,
      clusters.workerMemoryGB = if (!is.na(.workerMemoryGB)) .workerMemoryGB, # a fit's own record replaces it
      mc.cores = site$mcCores,
      spades.cacheChaining = .cacheChaining,
      spades.cacheKeyReachable = TRUE, # trial from 2026-10-20 (prodJ): event keys hold only the params/functions the event reaches
      warnPartialMatchArgs = TRUE, # fireSense has objects partial matching would confuse (rstLCC, rstLCCs)
      warnPartialMatchAttr = TRUE,
      warnPartialMatchDollar = TRUE)),
  ## terra's default todisk = FALSE kept every raster result in RAM (25 rasters, 6.1 GB, in 12.1_2's phase 1, 2026-10-28)
  sideEffects = list(
    terra::gdalCache(size = 2048),
    terra::projNetwork(FALSE),
    terra::terraOptions(memmax = 16, todisk = TRUE, memfrac = 0.5)),
  params = Require::modifyList2(
    list(
      .globals = list(
        ## the ledger files, named in full from .spreadFitFileSuffix ("" was resolved above to the newest production fit).
        ## fitFileSuffix is gone from the modules (fireSenseUtils#248 and the module PRs).
        spreadFitFilename = fireSenseUtils::spreadFitFilenameFor(.fireYears, .spreadFitFileSuffix),
        ignitionFitFilename = fireSenseUtils::ignitionFitFilenameFor(.fireYears, .spreadFitFileSuffix),
        .studyAreaName = .ELFind,
        heldOutFold = .heldOutFold,
        .runName = runName,
        .plotInterval = 100,
        .plots = "png",
        .useCache = c(".inputObjects", "init", "initPlot", "estimateThreshold", "spreadFitPrepare", "checkData")),
      canClimateData = c(list(climateGCM = .GCM, climateSSP = .SSP),
        ## a hindcast's year-jobs share one climate folder per ELF (else each year folder gets a ~3.3 GB copy); asPath(, 2):
        ## the event cache key holds only hindcast<tag>/<ELF>/climate, the same on every machine (canClimateData#33)
        if (.hc) list(outputDir = reproducible::asPath(file.path(.basePath, "outputs", paste0("hindcast", .hcSuffix), .ELFind, "climate"), 2))),
      fireSense_spreadFit = c(list(
        doFit = .spreadDoFit,
        cores = .cores,
        mode = if (!is.na(.spreadProfileAt)) "profile" else strsplit(.spreadFitMode, ",")[[1]]),
        if (!is.na(.spreadProfileAt)) list(profileAt = as.numeric(strsplit(.spreadProfileAt, ",")[[1]])),
        if (!is.na(.spreadProfileCoefs)) list(profileCoefs = strsplit(.spreadProfileCoefs, ",")[[1]]),
        if (!is.na(.spreadProfileReps)) list(profileReps = as.integer(.spreadProfileReps)),
        if (!is.na(.spreadLink)) list(spreadLink = .spreadLink),
        if (!is.na(.spreadLowerAsymptote)) list(lowerAsymptote = as.numeric(.spreadLowerAsymptote)),
        if (!is.na(.spreadRichardsNu)) list(richardsNu = as.numeric(.spreadRichardsNu)),
        if (!is.na(.spreadWeighted)) list(weighted = .spreadWeighted),
        if (!is.na(.spreadGateRefusal)) list(gateRefusal = .spreadGateRefusal),
        if (!is.na(.spreadReps)) list(objfunFireReps = as.integer(.spreadReps)),
        if (!is.na(.spreadCrpsWeights)) list(crpsWeights = numKV(.spreadCrpsWeights)),
        if (!is.na(.spreadTests)) list(DEoptimTests = strsplit(.spreadTests, ",")[[1]]),
        if (!is.na(.spreadInitialPop)) list(initialpop = readRDS(.spreadInitialPop)),
        if (!is.na(.spreadInitialPopMethod)) list(initialPopMethod = .spreadInitialPopMethod),
        if (!is.na(.spreadSdBounds)) list(yearSpreadSDBounds = as.numeric(strsplit(.spreadSdBounds, ",")[[1]])),
        if (!is.na(.spreadFireSdBounds)) list(fireSpreadSDBounds = as.numeric(strsplit(.spreadFireSdBounds, ",")[[1]])),
        if (!is.na(.spreadSizeLikDf)) list(sizeLikDf = as.numeric(.spreadSizeLikDf)),
        if (!is.na(.spreadPowerLawShape)) list(powerLawShape = as.numeric(.spreadPowerLawShape)),
        if (!is.na(.spreadClimate)) list(spreadClimate = .spreadClimate),
        if (!is.na(.spreadCoefSigns)) list(coefSigns = .spreadCoefSigns),
        if (!is.na(.annualAreaYearWeights)) list(annualAreaYearWeights = .annualAreaYearWeights),
        if (!is.na(.annualClimateCovariate)) list(annualClimateCovariate = .annualClimateCovariate),
        if (!is.na(.spreadPcAtP50)) list(powerLawPcAtP50 = as.logical(.spreadPcAtP50)),
        list(wholeLandscapeSpread = isTRUE(as.logical(.wholeLandscape)))), # always set: spreadFit's default became TRUE (spreadFit#143) while dataPrepFit's stays FALSE; both must agree
      fireSense_dataPrepFit = c(list(
        doFit = .spreadDoFit, # a refit chooses its spread climate variable afresh (fireSense_dataPrepFit#81)
        ## seedVegInit (fireSense_dataPrepFit#105) is left at the module default, 1: it seeds the nested vegetation behind the
        ## fit data, and a hindcast's .rep is its parameter-set number, so seeding by .rep gave sets 2-5 another draw than the fit's.
        dataYears = seq(1985L, 2020L, 5L), # every SCANFI year
        .useCache = c(".inputObjects", "dataPrepBuild", "prepEscapeFitData", "prepSpreadFitData",
                      "prepIgnitionFitData")),
        if (!is.na(.fireCauses)) list(fireCauses = strsplit(.fireCauses, ",")[[1]]),
        if (!is.na(.prepAreaMult)) list(areaMultiplier = as.call(list(as.name("function"), as.pairlist(alist(size = )),
                                                                      bquote(.(as.numeric(.prepAreaMult)) * fireSenseUtils::multiplier(size)), NULL))),
        list(wholeLandscapeSpreadCovariates = isTRUE(as.logical(.wholeLandscape))),
        if (!is.na(.spreadCovariates)) list(spreadCovariates = .spreadCovariates),
        if (!is.na(.spreadClimateSplit)) list(spreadClimateSplit = as.logical(.spreadClimateSplit)),
        if (!is.na(.saveFitTables)) list(saveFitTables = strsplit(.saveFitTables, ",")[[1]]),
        if (!is.na(.spreadClimateCurve)) list(spreadClimateCurve = as.logical(.spreadClimateCurve))),
      Biomass_core = c(list(),
        if (!is.na(.cohortRemoveSuppressed)) list(cohortRemoveSuppressed = as.numeric(strsplit(.cohortRemoveSuppressed, ",")[[1]])),
        if (!is.na(.cohortSquash)) list(cohortSquash = as.numeric(strsplit(.cohortSquash, ",")[[1]])),
        if (!is.na(.cohortEstablishmentLimit)) list(cohortEstablishmentLimit = as.numeric(strsplit(.cohortEstablishmentLimit, ",")[[1]]))),
      Biomass_speciesFactorial = list(.plots = NULL),
      Biomass_speciesParameters = list(standAgesForFitting = c(0, 100), balanceGrowth = TRUE),
      fireSense_ignitionFit = c(list(.useCache = TRUE, doFit = if (is.na(.spreadProfileAt)) .ignitionDoFit else NA), # a profile job fits nothing: its ignition fit is the ledger's
        if (!is.na(.ignitionXgb)) numKV(.ignitionXgb),
        if (!is.na(.ignitionSpatialField)) list(spatialField = .ignitionSpatialField),
        if (!is.na(.ignitionYearClimate)) list(ignitionYearClimate = if (identical(.ignitionYearClimate, "none")) NA_character_ else .ignitionYearClimate),
        if (!is.na(.escapeYearClimate)) list(escapeYearClimate = .escapeYearClimate),
        if (!is.na(.yearClimateShape)) list(yearClimateShape = .yearClimateShape),
        if (!is.na(.yearClimateWeights)) list(yearClimateWeights = .yearClimateWeights)),
      burnSummaries = list(reps = .rep, summaryPeriod = as.integer(c(times$start, times$end))),
      ## FireSense's own values, set here since FOR-CAST's module defaults differ (whole run; the annual series kept)
      NRV_summary = list(reps = .rep, summaryPeriod = as.integer(c(times$start, times$end)), recordAnnualSeries = TRUE)),
    # NRV samples observed climate, so no projected years (canClimateData still needs a valid GCM)
    if (.NRV) c(list(
      canClimateData = list(climateGCM = "CNRM-ESM2-1", projectedClimateYears = integer(0))),
      ## an attribution run lives its own years: each year's own historical climate, no sampling
      if (is.na(.attrib)) list(climateYear = list(samplingRange = fireSenseUtils::defaultFireYears(), yearSeed = as.integer(.rep)))), # NRV climate years = the fire years (vegetation of t goes with climate and fires of t + 1); every ELF of a rep: one climate-year sequence
    if (.hc) .hcSetup$params,
    if (.score) list(fireSimulator_validation = list(
      hindcastPath = file.path(.basePath, "outputs", paste0("hindcast", .hcSuffix)),
      hindcastYears = .scoreYears,
      bySet = .scoreBySet,
      covariatePath = .covariateFrom,
      skipELFs = if (!is.na(.scoreSkip)) strsplit(.scoreSkip, ",")[[1]] else character(0),
      inputsPath = file.path(.basePath, "inputs"), ledgerSuffix = .spreadFitFileSuffix,
      nCores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1")), # ELFs read in parallel on the job's CPUs
      pageTitle = "Hindcast validation, GPSC fits",
      pageSubtitle = paste0("Spread fits ", sub("^_", "", .spreadFitFileSuffix), " &middot; hindcasts ",
                            paste(range(.scoreYears), collapse = "&ndash;"), ", ", length(.scoreYears), " years, 20 runs per ELF"))),
    if (.hc && !is.na(.fireCauses)) list(fireSense_summary = list(fireCauses = strsplit(.fireCauses, ",")[[1]])),
    if (.hc && !is.na(.hcYearEffects)) list(fireSense_burn = list(yearEffects = .hcYearEffects)),
    ## the disturbance ages: .globals, so it reaches fireSense_dataPrepFit in hindcasts too, where Biomass_borealDataPrep is
    ## not loaded (its parameters are then dropped); dataPrepFit#121 stops if the two modules disagree
    if (!is.na(.ageDisturbanceSources)) list(.globals = list(ageDisturbanceSources = .ageDisturbanceSources)),
    if (.hc && .hcReplaySave) list(.globals = list(replaySave = TRUE)), # fireSense_dataPrepPredict and fireSense_burn
    if (.hc && .fast) list(.globals = list(replayFrom = .replayFrom), fireSense_burn = list(ignitionSource = "replay"),
                           fireSense_summary = list(repMaps = FALSE)),
    ## not `fireSense_spreadPredict = if (...) list(...)` in the list above: a NULL there drops hindcastSetup's spreadPredict params
    if (.hc && .fast && !is.na(.paramSets)) list(fireSense_spreadPredict = list(paramSets = .paramSets, repsPerSet = .repsPerSet)),
    ## attribution runs: one data year for every module that has one (Biomass_borealDataPrep, fireSense_dataPrepPredict; the nested
    ## vegetation builds of fireSense_dataPrepFit set their own), so the simulation's own vegetation is SCANFI 1985
    ## Fires and harvest start the year after: SCANFI 1985 already shows 1985's fires and cuts (each module's own first-event parameter)
    if (!is.na(.attrib)) list(.globals = list(dataYear = min(.fireYears) - 1L),
                              fireSense_dataPrepPredict = list(.runInitialTime = min(.fireYears)),
                              fireSense_ignitionPredict = list(.runInitialTime = min(.fireYears)),
                              fireSense_spreadPredict = list(.runInitialTime = min(.fireYears)),
                              fireSense_burn = list(.runInitialTime = min(.fireYears))),
    ## A and B burn the observed fires (firePolys, which fireSense_dataPrepFit makes): no covariates are prepared for ignition or spread
    if (.attribObserved) list(fireSense_burn = list(ignitionSource = "observedPolygons"),
                              fireSense_dataPrepPredict = list(whichModulesToPrepare = character(0))),
    ## historicHarvest sets where each year's harvest was; these two disturbances remove every cohort there, then replant from SCANFI
    if (.attribHarvest) list(historicHarvest = list(.runInitialTime = min(.fireYears)), Biomass_genericDisturbance = list(disturbances = list(
      list(fn = "disturbanceMgmt::processPartialDist", name = "harvestRemove", after = "historicHarvest", afterEvent = "harvest",
           triggerObj = "rstCurrentHarvest", args = list(replanting = FALSE)),
      list(fn = "timberSupply::plantHistoricHarvest", name = "harvestPlant", after = "historicHarvest", afterEvent = "harvest", offset = 0.2,
           triggerObj = "rstCurrentHarvest")))))
)
message(inSim$runName)
## The NRV page (a queue row with .nrvReport = <tag>, from expt.R's FS_SET=nrvreport): the summary modules in mode = "multi"
## over the ELF's 5 finished NRV runs (NRV_summary with its stand-level "st" event, burnSummaries, fireSense_summary), then
## the tables and figures the page shows are copied to outputs/nrvreport_<tag>/<ELF>/. Work files: scratch/nrvreport_<tag>/<ELF>/.
## After setupProject(), so the job has the same options and sideEffects (terra todisk, PROJ network off) as every run.
if (!is.na(get0(".nrvReport", ifnotfound = NA))) {
  Sys.setenv(OPENBLAS_NUM_THREADS = 1, OMP_NUM_THREADS = 1); data.table::setDTthreads(1)
  .base <- get0(".basePath", ifnotfound = site$basePath); .reps <- 1:5
  .nCores <- as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "1"))
  options(mc.cores = .nCores, reproducible.cacheSaveFormat = "qs2")
  .runDir <- function(r) file.path(.base, "outputs", .ELFind, "NRV", 370, r) # an NRV run's outputPath (.GCM "NRV", .SSP 370)
  .simFile <- function(r) file.path(.runDir(r), sprintf("%s_NRV_370_%d_%d.rds", .ELFind, r, 3020L))
  .work <- file.path(.base, "scratch", paste0("nrvreport_", .nrvReport), .ELFind)
  .out <- file.path(.base, "outputs", paste0("nrvreport_", .nrvReport), .ELFind)
  .t0 <- Sys.time()
  ## inputs the runs made, from rep 1's saved simList
  .lazy <- file.path(.runDir(1), sprintf("%s_NRV_370_1_3020_lazy", .ELFind))
  .man <- readRDS(file.path(.lazy, "_manifest.rds"))
  ## filebackedPath = NULL: a saved run's rasters are its own files, not Cache entries (with the cachePath option that
  ## setupProject() sets, .unwrap() would look for them in the cache)
  .obj <- function(n) reproducible::.unwrap(readRDS(file.path(.lazy, .man$file[.man$name == n & .man$where == ""][1])),
                                            filebackedPath = NULL)
  ## .nrvReportMap (FS_NRVR_MAP=TRUE): only the map of Canada's ELFs with those reported so far (a DONE.txt in
  ## outputs/nrvreport_<tag>/<ELF>/) coloured by the % of their NRV tests inside the range, by fireSense_summary (mode
  ## "ELFmap"), to outputs/nrvreport_<tag>/ELFmap.png
  if (isTRUE(get0(".nrvReportMap"))) {
    .reported <- grep("^[0-9]", basename(dirname(Sys.glob(file.path(dirname(.out), "*", "DONE.txt")))), value = TRUE) # ELF folders only, not region_<layer>
    .ELFs <- .obj("ELFs") # the national ELFs, merges applied; their rasters come back packed
    .ELFs$rasWhole <- lapply(.ELFs$rasWhole, terra::unwrap)
    .ELFs$rasCentered <- lapply(.ELFs$rasCentered, terra::unwrap)
    .ELFs$poly <- reproducible::.unwrap(.ELFs$poly)
    SpaDES.core::simInitAndSpades(
      times = list(start = 0, end = 1), modules = "fireSense_summary",
      params = list(fireSense_summary = list(mode = "ELFmap", reportedELFs = .reported, simOutputPath = dirname(.out),
                                             nrvComparisonPath = dirname(.out), .plots = "png")),
      objects = list(ELFs = .ELFs),
      paths = list(modulePath = get0(".nrvReportModules", ifnotfound = "modules"), outputPath = dirname(.out),
                   cachePath = file.path(.work, "cache"), scratchPath = file.path(.work, "scratch")))
    stop("nrvreport map done: ", length(.reported), " ELFs filled", call. = FALSE)
  }
  ## .nrvRegionLayer (FS_NRVR_LAYER, with FS_NRVR_ELFS): one NRV per unit of that reporting layer, and one for the whole layer,
  ## combined across the ELFs' finished reports (outputs/nrvreport_<tag>/<ELF>/) by fireSense_summary mode = "nrvRegion", to
  ## outputs/nrvreport_<tag>/region_<layer>/. Same NRV window as the ELF reports below.
  if (!is.na(get0(".nrvRegionLayer", ifnotfound = NA))) {
    .rELFs <- strsplit(.nrvRegionELFs, ",")[[1]]
    .sim1 <- readRDS(.simFile(1))
    .times <- list(start = as.numeric(SpaDES.core::start(.sim1)), end = as.numeric(SpaDES.core::end(.sim1))); rm(.sim1)
    .regOut <- file.path(dirname(.out), paste0("region_", .nrvRegionLayer))
    SpaDES.core::simInitAndSpades(
      times = .times, modules = "fireSense_summary",
      params = list(fireSense_summary = list(mode = "nrvRegion", nrvRegionLayer = .nrvRegionLayer,
                                             nrvRegionFolders = file.path(dirname(.out), .rELFs), nrvWindow = 0.3,
                                             simOutputPath = .regOut, .useCache = FALSE)),
      paths = list(modulePath = get0(".nrvReportModules", ifnotfound = "modules"), outputPath = file.path(.regOut, "mainSim"),
                   cachePath = file.path(.work, "cache"), scratchPath = file.path(.work, "scratch")))
    writeLines(c(paste("region", .nrvRegionLayer), paste("ELFs", .nrvRegionELFs), paste("finished", format(Sys.time()))),
               file.path(.regOut, "DONE.txt"))
    stop("nrvreport region done: ", .nrvRegionLayer, call. = FALSE)
  }
  ## the summary modules find replicates as rep<N> folders (SpaDES.core::dirnamesFromSet()): each run's files are
  ## linked into <work>/rep<N>, and its registered outputs (outputsDF) are pointed at the links
  .odf <- data.table::rbindlist(lapply(.reps, function(r) {
    d <- file.path(.work, paste0("rep", r)); dir.create(d, recursive = TRUE, showWarnings = FALSE)
    for (f in list.files(.runDir(r), full.names = TRUE))
      if (!file.exists(l <- file.path(d, basename(f)))) file.symlink(f, l)
    o <- data.table::as.data.table(SpaDES.core::outputs(readRDS(.simFile(r))))
    o <- o[startsWith(o$file, paste0(.runDir(r), "/")), ]
    o$file <- file.path(d, substring(o$file, nchar(.runDir(r)) + 2L))
    o[dirname(o$file) == d, ]
  }))
  ## the ELF is the one reporting polygon (as multi.R)
  .sar <- .obj("studyAreaReporting")
  .rp <- sf::st_as_sf(.sar); .rp$Name <- .ELFind; .rp <- .rp[, "Name"]; attr(.rp, "field") <- "Name"
  ## the ELFs' buffers overlap by design: each pixel's share of this ELF, weighted as the burn-probability mosaic
  ## (fireSenseUtils::ELFshareWeights(), fireSenseUtils#270), so a reporting unit split across ELFs is counted once
  ## when NRV_summary combines the ELFs' pieces (reportingWeights, NRV_summary#42). The ELF's own tables stay unweighted.
  .ELFsW <- .obj("ELFs"); .ELFsW$rasWhole <- lapply(.ELFsW$rasWhole, terra::unwrap)
  .rw <- fireSenseUtils::ELFshareWeights(.ELFsW, .ELFind,
                                         terra::rast(Sys.glob(file.path(.runDir(1), "pixelGroupMap_year*.tif"))[1]))
  rm(.ELFsW)
  ## Ontario boreal ecoregions without the Hudson Bay Lowlands (for Lisa Venier, 2026-11-27): one reporting unit per
  ## ecoregion, through the module's existing reportingPolygons input (label column "Name"); the module crops each layer
  ## to the ELF, so ELFs outside Ontario get an empty piece. Tracked in git so mega and the GPSC read the same file.
  .onBoreal <- sf::st_read(file.path("reportingAreas", "ON_Boreal_ecoreg_noHBL.gpkg"), quiet = TRUE)
  .onBoreal$Name <- .onBoreal$ECOREGION_NAME
  .onBoreal <- stats::aggregate(.onBoreal[, "Name"], by = list(Name = .onBoreal$Name), FUN = function(x) x[1])[, "Name"]
  .onBoreal <- sf::st_transform(.onBoreal, sf::st_crs(.rp)); attr(.onBoreal, "field") <- "Name"
  .sim1 <- readRDS(.simFile(1))
  .times <- list(start = as.numeric(SpaDES.core::start(.sim1)), end = as.numeric(SpaDES.core::end(.sim1))) # years
  rm(.sim1)
  .common <- list(mode = "multi", reps = .reps, .studyAreaName = .ELFind, .plots = "png", .useCache = FALSE)
  .simOut <- SpaDES.core::simInitAndSpades(
    times = .times,
    modules = c("NRV_summary", "burnSummaries", "fireSense_summary"),
    params = list(
      ## st with standGroupsCol: the FireSense stand measures (R/fireSense_stand.R); cc and stability are opt-in events in
      ## FOR-CAST's module; its stability window is the last stabilityWindow of the NRV years (1: all of them)
      NRV_summary = c(.common, list(postprocessEvents = c("lm", "pm", "st", "cc", "stability"), standGroupsCol = "Type",
                                    stabilityWindow = 1, plotWorkers = min(.nCores, 4L),
                                    summaryPeriod = as.integer(unlist(.times)), summaryInterval = 100L, nrvWindow = 0.3,
                                    ## State of the Forest indicators and intact forest in 2025 and 2000 (loss since 2000
                                    ## in csv/sof/Intact/intact_extent.csv); the IFL layers are downloaded once, shared by all ELFs.
                                    ## Protected (CPCAD terrestrial protected and conserved areas, one unit): stand metrics only
                                    ## (standOnlyLayers default), for Montreal Process 1.1.b and State of the Forest SoF-3
                                    sofIndicators = TRUE, nationalReportingLayers = c("Intact", "Intact2000", "Protected"),
                                    nationalReportingLayersPath = file.path(.base, "inputs", "nationalReportingLayers"),
                                    ## lm event on forest / non-forest maps: forest edge density (NRV_summary#37)
                                    landscapeMap = "forest", landscapeMetricFuns = "lsm_c_ed",
                                    ## northern ELFs (ecozones 2, 3, 4, 5, 15): age-class cutoffs at 80% of the module
                                    ## default (Young/Immature/Mature/Old from 0/32/64/96 instead of 0/40/80/120; Eliot 2026-11-03)
                                    ageClassCutOffs = if (sub("\\..*", "", .ELFind) %in% c("2", "3", "4", "5", "15"))
                                      as.integer(round(0.8 * LandWebUtils:::.ageClassCutOffs)) else LandWebUtils:::.ageClassCutOffs)),
      burnSummaries = c(.common, list(historicYears = c(1985L, 2024L))), # observed record: NBAC, 1985-2024
      fireSense_summary = c(.common, list(simOutputPath = .work, climateScenario = "historical",
                                           historicYears = c(1985L, 2024L)))), # observed fires: the same record as burnSummaries
    objects = list(outputsDF = .odf, reportingPolygons = list(ELF = .rp, ONBoreal = .onBoreal), studyAreaReporting = .sar,
                   reportingWeights = .rw,
                   sppEquiv = .obj("sppEquiv"), sppColorVect = .obj("sppColorVect"), rasterToMatch = .obj("rasterToMatch")),
    paths = list(modulePath = get0(".nrvReportModules", ifnotfound = "modules"), outputPath = file.path(.work, "mainSim"),
                 inputPath = file.path(.base, "inputs", .ELFind), # the fire records already there (no download)
                 cachePath = file.path(.work, "cache"), scratchPath = file.path(.work, "scratch")))
  ## the page's tables and figures, and burnSummaries' mean annual burn maps (simulated, historic)
  .keep <- list.files(.work, recursive = TRUE, pattern = paste0(
    "(lm|st)_nrvComparison\\.csv$|st(_CC)?\\.csv$|units\\.csv$|stability\\.csv$|burnSummaries_fire(Regime|Blocks)\\.csv$|",
    "nrvInside\\.csv$|intact_extent\\.csv$|",
    "current_condition_.*\\.png$|_ribbon\\.png$|stand_(age|leading|biomass|speciesBiomass|disturbance)\\.png$|",
    "cumulative_burn_maps\\.png$|fire_per_block\\.png$|cumulBurnMap_.*\\.png$|",
    "burnSummary_.*\\.png$|simulated_(number_size_fires|burnArea_.*|Escapes_.*|Ignitions_.*)\\.png$|stability_.*\\.png$|",
    "^(lead|biomass)_.*\\.png$|meanAnnualCumulBurnMap(Historic)?\\.tif$")) # the two tifs: the national burn-probability mosaic (fireSense_summary); list.files() matches the pattern against file names only; lead_<cover type>.png and biomass_<species>.png are the st cover and species figures (NRV_summary#36)
  .keep <- .keep[!grepl("^rep[0-9]+/|/per-metric/", .keep)]
  ## the cc event's figure of each unit, figures/all/<layer>/<unit>.png (named by the unit, so not matched above)
  .ccAll <- file.path("postprocess", "figures", "all")
  .keep <- unique(c(.keep, file.path(.ccAll, list.files(file.path(.work, .ccAll), recursive = TRUE, pattern = "\\.png$"))))
  ## only what this run wrote: <work> is reused across runs, so a file a module no longer writes would otherwise
  ## reach the page from an earlier run
  .keep <- .keep[file.mtime(file.path(.work, .keep)) >= .t0]
  unlink(.out, recursive = TRUE); dir.create(.out, recursive = TRUE)
  for (.f in .keep) {
    dir.create(dirname(file.path(.out, .f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(.work, .f), file.path(.out, .f))
  }
  writeLines(c(paste("ELF", .ELFind), paste("reps", paste(.reps, collapse = ",")),
               paste("ageClassCutOffs", paste(.simOut@params$NRV_summary$ageClassCutOffs, collapse = ",")), # the page states them
               paste("minutes", round(as.numeric(difftime(Sys.time(), .t0, units = "mins")), 1)),
               paste("finished", format(Sys.time()))), file.path(.out, "DONE.txt"))
  stop("nrvreport done", call. = FALSE) # ends the job; the queue marks a stop as an ERROR row, the outputs are what count
}

## Runs the job up to the end of its phase ("inputs": stop before the fit; "fit": fit if this ELF has no fit, then stop;
## "all": fit if needed, then predict and save the simList to Drive for multi.R). .fitQueue/.afterQueue: an inputs job
## skips an ELF the fit queue has claimed or will claim next; a fit job waits while the inputs queue is building its ELF.
## A score row (.score) runs its one module; nothing else here applies to it.

## An attribution rep draws from one seed per arm pair: C and D of a rep start from the same random numbers
if (!is.na(inSim$.attrib)) set.seed(as.integer(inSim$.rep))
## NRV archive tars to Arbutus where site.R says this user can upload there (SpaDES.project >= 1.2.0.9049)
.archiveS3 <- !is.null(site$archive) && !is.na(inSim$.archiveLedger)
if (.archiveS3) {
  options(SpaDES.project.rcloneRemote = site$archive$rcloneRemote)
  if (!is.null(site$archive$rcloneDir))
    Sys.setenv(PATH = paste(path.expand(site$archive$rcloneDir), Sys.getenv("PATH"), sep = .Platform$path.sep))
}
simOut <- if (isTRUE(inSim$.score)) SpaDES.core::simInitAndSpades2(inSim) else
  fireSenseUtils::runJob(inSim, elf = inSim$.ELFind, phase = inSim$.phase,
                                 fitQueue = inSim$.fitQueue, afterQueue = inSim$.afterQueue,
                                 diagFile = inSim$.diagFile, rprofPrefix = inSim$.rprofPrefix,
                                 uploadDir = if (.archiveS3) paste0(site$archive$url, "/", sub("\\.rds$", "", inSim$.archiveLedger))
                                             else inSim$.uploadGSdir, hindcast = inSim$.hc,
                                 ledger = if (!is.na(inSim$.archiveLedger))
                                   reproducible::CacheGeoLedger(inSim$.archiveLedger, remote = inSim$.uploadGSdir,
                                                                destinationPath = inSim$paths$outputPath, key = "runName"),
                                 scenario = c(list(ELF = inSim$.ELFind, GCM = inSim$.GCM, SSP = inSim$.SSP, rep = as.integer(inSim$.rep)),
                                              if (!is.na(inSim$.attrib)) list(attrib = inSim$.attrib)))
