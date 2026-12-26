## Launches a FireSense campaign: installs packages once, builds the job queue, starts the tmux workers.
## Each worker sources global.R per job. Run inside tmux:
##   FS_SET=nrv FS_NRV_WAVE=<fit|predict|ignition> [FS_NRV_ELFS=4.1,14.4|all] [FS_NRV_LEDGER=_burnEmu_20261027] Rscript expt.R
##     predict also needs FS_ARCHIVE_DIR=<this campaign's own Drive folder URL> FS_ARCHIVE_LEDGER=nrvRuns_<campaign>.rds
##   FS_SET=fit [FS_NRV_ELFS=...|all] [FS_AFTER_QUEUE=<phase-1 queue>] Rscript expt.R   (fit every ELF: phases 1 + 2)
##   FS_SET=phase1 [FS_NRV_ELFS=...|all] [FS_FIT_QUEUE=<fit queue>] Rscript expt.R   (inputs and caches only, ahead of the fits:
##     same order as the fits; skips any ELF the fit queue has claimed)
##   FS_SET=hindcast FS_HC_ELFS=4.1,14.4 [FS_HC_LEDGER=_boundfix_rep81] [FS_HC_IGNITIONS=observedEscapes] [FS_HC_ALLSETS=TRUE] [FS_HC_YEAR_EFFECTS=fitted] Rscript expt.R
##     [FS_HC_REPLAY_SAVE=TRUE]: the hindcast also saves its replay files (reference for FS_SET=fasthc; needs FS_HC_ALLSETS=TRUE)
##   FS_SET=fasthc FS_HC_ELFS=6.6.2 FS_FASTHC_FROM=<reference hindcast folder suffix> FS_FASTHC_TAG=<tag> [FS_FASTHC_SETS=<.rds|.csv>]
##     [FS_FASTHC_REPS=<reps per set>] [FS_HC_LEDGER=...] Rscript expt.R   (replay hindcast: dataPrepPredict, spreadPredict, burn, summary,
##     with the reference's covariates and ignitions; outputs/hindcast<ledger>_fast<tag>/. Score it: FS_SET=score FS_FASTHC_TAG=<tag> [FS_FASTHC_SETS=...])
##   FS_SET=refit FS_RF_ELFS=6.6.1,9.1.2 Rscript expt.R   (same rep and ledger as production, so caches are shared)
##   FS_SET=refit FS_PHASE1_ONLY=TRUE FS_RF_ELFS=... Rscript expt.R   (caches only: here, ahead of the same refit on the GPSC)
##   FS_SET=nrvreport FS_NRVR_ELFS=6.4,9.3 [FS_NRVR_TAG=phase5] [FS_NRVR_MODULES=modules] Rscript expt.R   (the NRV page's
##     tables and figures, one job per ELF whose 5 NRV runs are DONE)
##   FS_SET=nrvreport FS_NRVR_MAP=TRUE [FS_NRVR_TAG=phase5] Rscript expt.R   (the page's map of the ELFs reported so far)
##   FS_TRIAL=<name> (see "Spread-fit trials" below) with FS_SET=refit, hindcast or score: one trial's fit, its hindcast and the
##     scoring of that hindcast, all with the trial's settings and ledger. On the GPSC, one fit per ELF (its own memory):
##     FS_SET=refit FS_TRIAL=d05 FS_RF_ELFS=6.6.2 FS_SBATCH_MEM=176G Rscript expt.R
##     FS_SET=hindcast FS_TRIAL=d05 FS_HC_ELFS=6.6.2,14.3,11.3,11.4 Rscript expt.R   (each ELF after its own fit, if still running)
##     FS_SET=score FS_TRIAL=d05 Rscript expt.R   (after every hindcast job of the trial)
##   FS_SET=chain FS_TRIAL=d05,wd05 FS_RF_ELFS=6.6.2,14.3 [FS_FIT_MEM=6.6.2=320G] [FS_FIT_WORKER_GB=6.6.2=6.1] [FS_CHAIN_SUFFIX=_e]
##     Rscript expt.R   (Slurm: every trial x ELF's fit, hindcast and score in one call, one queue; see "FS_SET=chain" below)
##     FS_CHAIN_STEPS=fit,hc,score (default; also fasthc,fastscore with FS_CHAIN_FASTHC_FROM=<reference trial>: a replay
##     hindcast of each trial on that trial's hindcast, and its score). FS_CHAIN_FIT_ONLY=TRUE: the fit step only. With FS_SPREAD_PROFILE_AT=-20,-10,0,10,20 [FS_SPREAD_PROFILE_COEFS=fuel]
##     [FS_SPREAD_PROFILE_REPS=30] a fit job fits nothing: it profiles the trial's ledger spread fit at those values
##   FS_SET=attrib FS_TRIAL=attribPilot FS_NRV_ELFS=6.6.2,11.3,11.4,14.3 FS_ARCHIVE_DIR=<own Drive folder URL> FS_ARCHIVE_LEDGER=attrib_<campaign>.rds
##     [FS_ATTRIB_REPS=<reps of C and D>] [FS_NRV_TAG=<queue tag>] [FS_NRV_WORKERS=16] Rscript expt.R   (attribution: per ELF, the vegetation from SCANFI
##     1985 to 2024 in four runs, A observed fires + observed harvest and B observed fires only (1 rep each), C simulated fires + observed
##     harvest and D simulated fires only (FS_ATTRIB_REPS reps each), all in one queue)
##   FS_DRY_RUN=TRUE with any Slurm FS_SET: write the queue and the job scripts (logs/<queue>/), submit nothing

## inputs, outputs, cache, scratch and shared data: overrides global.R's .basePath here (preRunSetupProject)
## and, as a queue column, in the workers. site.R (in the project folder) holds what differs per machine.
.basePath <- source("site.R")$value$basePath
## no CRAN mirror set (GPSC): install.packages() stops when not interactive. Same repos as the local R; the GPSC is
## Ubuntu 24.04 (noble) too, so the P3M binaries fit its system GDAL
if ("@CRAN@" %in% getOption("repos"))
  options(repos = c(P3M = "https://packagemanager.posit.co/cran/__linux__/noble/latest", CRAN = "https://cloud.r-project.org"))

suppressWarnings(rm(.ELFind)) # a leftover from an earlier run in this session would override global.R's default

####################
# Modules at the head of their branches (.gitmodules `branch =`), once per launch, before any worker exists; workers
# source modules/ as it is. Until experiment*() takes a modules argument, this is how modules reach HEAD (Eliot
# 2026-12-10): git pull is for the project's own files only. A job already running sources the updated modules too.
####################
if (system2("git", c("submodule", "update", "--init", "--remote")) != 0)
  stop("git submodule update --init --remote failed; modules/ may be partly updated")
## RULE (Eliot 2026-12-11): every package and module FireSense uses on modsForFireSense has all of its base
## (development) merged in. The check lists each one; R/updateModsForFireSense.sh merges the base forward.
if (system2("bash", c("R/updateModsForFireSense.sh", "--check")) != 0)
  stop("a modsForFireSense branch is missing commits of its base (listed above), or is not in ",
       "R/updateModsForFireSense.sh's CONFIG: merge the base in (R/updateModsForFireSense.sh <repo>), then launch")

####################
# Install packages once, before any worker exists; workers only read the library.
# Every launch installs: into a new dev library, never into one a running job uses.
# @modsForFireSense branches = development + our open PRs (R/updateModsForFireSense.sh).
####################
## The project library (.Rprofile) is the frozen "stable" library: nothing installs into it again. The launcher
## (experimentTmux/experimentSBATCH devPackages, below) builds a dev library beside it, <stable>_dev/<id>, with hard links
## to the current one plus whatever changed, and starts every worker on c(<dev>, <stable>); global.R has no packagePath.
## With no FS_SET, this run only builds the dev library.
.stableLib <- .libPaths()[1]
.devCurrent <- file.path(paste0(.stableLib, "_dev"), "current") # what SpaDES.project::currentDevLibrary() reads; read here
if (file.exists(.devCurrent)) .libPaths(c(readLines(.devCurrent, n = 1L), .libPaths())) # because stable's SpaDES.project predates it
## (HEAD): Require compares with the branch's latest commit; a bare @branch installs nothing when the package is present
.devPackages <- c("PredictiveEcology/Require@development (HEAD)",
                  "PredictiveEcology/SpaDES.project@development (HEAD)",
                  "PredictiveEcology/reproducible@development (HEAD)",
                  "PredictiveEcology/SpaDES.core@development (HEAD)",
                  "PredictiveEcology/SpaDES.tools@development (HEAD)",
                  "PredictiveEcology/LandR@modsForFireSense (HEAD)",
                  "PredictiveEcology/clusters@development (HEAD)",
                  "PredictiveEcology/forestInputs@development (HEAD)", # NRCan's new download host + browser user agent (#8, #9; 2026-12-09)
                  "FOR-CAST/fireregimetools@main (HEAD)", # burnSummaries/fireSense_summary floor >= 0.1.0.9012 (filter_fire_records); stable has 0.1.0.9008
                  "FOR-CAST/nrvtools@development (HEAD)", # NRV_summary floor >= 0.3.4.9003; stable has 0.3.4.9002
                  "PredictiveEcology/pemisc@development (HEAD)", # module floor >= 0.0.4.9016
                  "PredictiveEcology/LandWebUtils@development (HEAD)", # NRV_summary reqdPkgs floor (>= 1.1.1: nationalReportingLayers, top_species); module floors are not installed by workers, so it must be listed here
                  "PredictiveEcology/filelock@main (HEAD)",
                  "PredictiveEcology/climateData@development (HEAD)", # 3.0.0: ClimateNA v7.70, 1 arcmin, to 2025 (Eliot 2026-12-10); modsForFireSense had nothing more
                  "camillegiuliano/disturbanceMgmt@main (HEAD)", # removes the harvested cohorts (attribution runs, historicHarvest); its Remotes name LandR@development: check the dev library keeps LandR@modsForFireSense
                  "PredictiveEcology/quickPlot@development (HEAD)",
                  "googlesheets4", # the sheet-backed queue (a Suggests of SpaDES.project)
                  "PredictiveEcology/fireSenseUtils@development (HEAD)")
if (utils::packageVersion("SpaDES.project") < "1.2.0.9034") { # 9034: queue groups (FS_SET=chain). First launch only: SpaDES.project from a throwaway library
  .boot <- tempfile("spbootstrap"); dir.create(.boot)
  pak::pkg_install("PredictiveEcology/SpaDES.project@development", lib = .boot, dependencies = FALSE, ask = FALSE)
  loadNamespace("SpaDES.project", lib.loc = .boot)
  ## build the dev library now, first on the path: SpaDES.project is loaded again from the path before the launch, and an
  ## older one there ignores devPackages (2026-11-05: GPSC jobs started on the stable library alone)
  .libPaths(c(SpaDES.project::newDevLibrary(.devPackages, stable = .stableLib)[1], .libPaths()))
}
if (!nzchar(Sys.getenv("FS_SET"))) {SpaDES.project::newDevLibrary(.devPackages, stable = .stableLib); quit(save = "no")} # no FS_SET: build the dev library only
## this session's own setupProject() (preRunSetupProject below) uses the current dev library and leaves the .Rprofile, as a worker does
options(spades.packagePath = SpaDES.project::currentDevLibrary(stable = .stableLib), SpaDES.project.updateRprofile = FALSE)

options(spades.useRequire = FALSE) # nothing installs from here on: the dev library above has it, so setupProject() must not run Require
outs <- SpaDES.project::preRunSetupProject(file = "global.R", upTo = "params")

####################
# Fitting years: the end is the last year of historical climate. Workers take the window from
# global.R's defaultDots, so stop if that has drifted.
####################
.fireYearStart <- 1986L # vegetation strictly before the fire year: SCANFI 1985 feeds 1986
.fireYearEnd <- as.integer(climateData::latestHistoricalYear())
.globalYears <- as.integer(regmatches(.l <- grep("^\\s*\\.fireYears = c\\(", readLines("global.R"), value = TRUE)[1],
                                      gregexpr("[0-9]{4}", .l))[[1]])
if (!identical(.globalYears, c(.fireYearStart, .fireYearEnd)))
  stop("global.R's .fireYears do not match ", .fireYearStart, ":", .fireYearEnd, "; edit global.R")

####################
# Campaign settings. A queue name is resumed, never extended: relaunching changed settings needs a new tag.
####################
.split <- function(x) strsplit(x, ",")[[1]]

## Spread-fit trials. FS_TRIAL=<name> gives that trial's FS_* values (a value in the environment wins; see .step()), so its fit,
## hindcast and score use one ledger and one set of settings. Fit queues are refit_<name>_<ELF>, hindcast queues
## hindcast_<name>_<ELF>, the score queue score_<name>.
.trialBase <- c(FS_FIRE_CAUSES = "natural,unknown", FS_SPREAD_GATE_REFUSAL = "simulate", FS_SPREAD_REPS = "100",
                FS_SPREAD_INITPOP_METHOD = "emulator", FS_SPREAD_TESTS = "crps",
                FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=16.5,annualArea=520",
                FS_HC_ALLSETS = "TRUE", FS_HC_WORKERS = "13", FS_HC_AFTER_FITS = "TRUE")
.trials <- list(
  ## 2026-11-04, GPSC, 6.6.2 14.3 11.3 11.4: δ (power-law shape) 0.3-0.5; top-10 weight x3 (t3); the tail-share term (ts);
  ## the year-effect SD capped at 1 (sd1)
  d03    = c(ledger = "_crpsCauseAnnD03_20261104",      FS_SPREAD_POWERLAW_SHAPE = "0.3"),
  d04    = c(ledger = "_crpsCauseAnnD04_20261104",      FS_SPREAD_POWERLAW_SHAPE = "0.4"),
  d05    = c(ledger = "_crpsCauseAnnD05_20261104",      FS_SPREAD_POWERLAW_SHAPE = "0.5"),
  d05sd1 = c(ledger = "_crpsCauseAnnD05Sd1_20261104",   FS_SPREAD_POWERLAW_SHAPE = "0.5", FS_SPREAD_SD_BOUNDS = "0,1"),
  t3d03  = c(ledger = "_crpsCauseAnnD03Top3_20261104",  FS_SPREAD_POWERLAW_SHAPE = "0.3",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=49.5,annualArea=520"),
  t3d04  = c(ledger = "_crpsCauseAnnD04Top3_20261104",  FS_SPREAD_POWERLAW_SHAPE = "0.4",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=49.5,annualArea=520"),
  t3d05  = c(ledger = "_crpsCauseAnnD05Top3_20261104",  FS_SPREAD_POWERLAW_SHAPE = "0.5",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=49.5,annualArea=520"),
  tsd03  = c(ledger = "_crpsCauseAnnD03Share_20261104", FS_SPREAD_POWERLAW_SHAPE = "0.3",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=16.5,annualArea=520,topShare=111"),
  tsd04  = c(ledger = "_crpsCauseAnnD04Share_20261104", FS_SPREAD_POWERLAW_SHAPE = "0.4",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=16.5,annualArea=520,topShare=111"),
  tsd05  = c(ledger = "_crpsCauseAnnD05Share_20261104", FS_SPREAD_POWERLAW_SHAPE = "0.5",
             FS_SPREAD_CRPS_WEIGHTS = "fire=1,adTest=0.34,areaDist=2.6,totalArea=164,top10=16.5,annualArea=520,topShare=111")
)
## 2026-11-07: the same 10 arms with every fire spreading on the whole ELF (no buffer cut; fireSenseUtils#219) and 50 replicates:
## w<arm>, ledger <arm ledger>Whole_20261107
.trials <- c(.trials, setNames(lapply(.trials, function(t) c(ledger = sub("_20261104$", "Whole_20261107", t[["ledger"]]),
                                                              t[names(t) != "ledger"], FS_WHOLE_LANDSCAPE = "TRUE", FS_SPREAD_REPS = "50")),
                               paste0("w", names(.trials))))
## 2026-11-08: the whole-landscape arms run longer (half the replicates; Eliot): wl<arm>, ledger <arm ledger>WholeLong_20261108,
## early stop judged over 400 generations, never before 400 (300/350 otherwise)
.trials <- c(.trials, setNames(lapply(.trials[!startsWith(names(.trials), "w")], function(t)
  c(ledger = sub("_20261104$", "WholeLong_20261108", t[["ledger"]]), t[names(t) != "ledger"], FS_WHOLE_LANDSCAPE = "TRUE",
    FS_SPREAD_REPS = "50", FS_DEOPTIM_WINDOW = "400", FS_DEOPTIM_MIN_GENERATIONS = "400")),
  paste0("wl", names(.trials)[!startsWith(names(.trials), "w")])))
## 2026-11-10: controls. The w*/wl* fits ran on stale buffered tables (a cached dataPrepFit step restored the Nov-4
## tables; its cache entries were deleted on the GPSC 2026-11-10). wd04/wd05 again on truly whole tables, today's code:
## <arm>fix, ledger <arm ledger>WholeFix_20261110, 400/400 stop
.trials <- c(.trials, setNames(lapply(.trials[c("wd04", "wd05")], function(t)
  c(ledger = sub("Whole_20261107$", "WholeFix_20261110", t[["ledger"]]), t[names(t) != "ledger"],
    FS_DEOPTIM_WINDOW = "400", FS_DEOPTIM_MIN_GENERATIONS = "400")),
  c("wd04fix", "wd05fix")))
## 2026-11-11 campaign: fires that start in the ELF core only, at their whole extent, in fit, hindcast and score; one
## escape definition shared by every module; ignition and escape models trained on the core; the spread climate variable
## chosen per ELF from the larger candidate pool (dataPrepFit spreadClimateCandidates). Whole landscape, 50 reps, 400/400.
## c<arm>: no per-fire effect (ledger <arm>Core_20261111); c<arm>r: with it (ledger <arm>CoreRE_20261111);
## arms d04, d05, t3d04, t3d05, tsd04, tsd05
.coreArms <- c("d04", "d05", "t3d04", "t3d05", "tsd04", "tsd05")
.coreTrial <- function(t, tag, fireSD) c(ledger = sub("_20261104$", paste0(tag, "_20261111"), t[["ledger"]]), t[names(t) != "ledger"],
                                         FS_WHOLE_LANDSCAPE = "TRUE", FS_SPREAD_REPS = "50", FS_DEOPTIM_WINDOW = "400",
                                         FS_DEOPTIM_MIN_GENERATIONS = "400", fireSD)
.trials <- c(.trials,
             setNames(lapply(.trials[.coreArms], .coreTrial, tag = "Core", fireSD = c(FS_SPREAD_FIRE_SD_BOUNDS = "NA")),
                      paste0("c", .coreArms)),
             setNames(lapply(.trials[.coreArms], .coreTrial, tag = "CoreRE", fireSD = character()),
                      paste0("c", .coreArms, "r")))
## 2026-11-12: the same 12 core trials with the ignition fit weighted by each coarse pixel's core share (dataPrepFit#101,
## ignitionFit#55); the spread fits are reused (each trial's spread ledger copied to the new suffix before launch), so only
## ignition and escape refit: c<arm>i / c<arm>ri, ledger <arm>CoreIg_20261112 / <arm>CoreREIg_20261112
.coreTrials <- paste0("c", c(.coreArms, paste0(.coreArms, "r")))
.trials <- c(.trials, setNames(lapply(.trials[.coreTrials], function(t)
  c(ledger = sub("_20261111$", "Ig_20261112", t[["ledger"]]), t[names(t) != "ledger"])), paste0(.coreTrials, "i")))
## 2026-11-14: the spread link (fireSenseUtils#229/#230, SpaDES.tools#157). The power law had no lower asymptote (p clamped
## to 0 below x ~ 0), so escaped fires stalled under 50 ha. Arms are the core top-10 x3 trials (ct3d04/ct3d05 settings, core
## starts, whole landscape, 50 reps, 400/400), refit from scratch (spread, ignition and escape) under the new ledger:
##   lp04 / lp05: "powerLawSmooth", delta 0.4 / 0.5, lower asymptote 0.13;  lgz: "richards" nu 0 (Gompertz), 0.13;
##   lri: "richards" nu 0.5, 0.13;  each also with the per-fire effect (suffix r);  lp04r0 / lgzr0: lower asymptote 0.001, per-fire only
## Experiment fit ledgers go to the Drive testing folder, not production (Eliot 2026-11-13)
.linkTrial <- function(base, tag, set, fireSD) c(ledger = paste0("_crpsCauseAnn", tag, "_20261114"),
                                               .trials[[base]][setdiff(names(.trials[[base]]), c("ledger", "FS_SPREAD_FIRE_SD_BOUNDS"))],
                                               set, fireSD, FS_LEDGER_TESTING = "TRUE")
.linkArms <- list(lp04 = list("ct3d04", "LinkP04", c(FS_SPREAD_LINK = "powerLawSmooth")),
                  lp05 = list("ct3d05", "LinkP05", c(FS_SPREAD_LINK = "powerLawSmooth")),
                  lgz  = list("ct3d04", "LinkGz",  c(FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "0")),
                  lri  = list("ct3d04", "LinkRi",  c(FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "0.5")))
for (.a in names(.linkArms)) { .l <- .linkArms[[.a]]
  .trials[[.a]] <- .linkTrial(.l[[1]], .l[[2]], .l[[3]], c(FS_SPREAD_FIRE_SD_BOUNDS = "NA"))
  .trials[[paste0(.a, "r")]] <- .linkTrial(.l[[1]], paste0(.l[[2]], "RE"), .l[[3]], character())
  if (.a %in% c("lp04", "lgz"))
    .trials[[paste0(.a, "r0")]] <- .linkTrial(.l[[1]], paste0(.l[[2]], "RE0"), c(.l[[3]], FS_SPREAD_LOWER_ASYMPTOTE = "0.001"), character())
}
## 2026-11-16: the null arm (Eliot): lp05 with an intercept-only spread (no covariates), the baseline every spread covariate
## choice must beat. lnull refits spread, ignition and escape (ledger LinkNull_20261116); lnulle is the same with fitted year
## effects in the hindcast (below).
.trials[["lnull"]] <- .linkTrial("ct3d05", "LinkNull", c(FS_SPREAD_LINK = "powerLawSmooth", FS_SPREAD_COVARIATES = "none"),
                                 c(FS_SPREAD_FIRE_SD_BOUNDS = "NA"))
.trials[["lnull"]][["ledger"]] <- "_crpsCauseAnnLinkNull_20261116"
## 2026-11-15: each link arm <a>e: <a> with each fit year's fitted ignition and escape multipliers in the hindcast instead of a
## draw (ignitionFit#56, burn#48). Ledger <tag>YE_20261115: the arm's spread ledger copied on Drive; lrie refit ignition and
## escape, and its ignition ledger was then copied to the other arms (the ignition settings are the same), so they fit nothing.
## The hindcast saves its replay files (reference for FS_SET=fasthc).
for (.a in grep("^l(p0[45]|gz|ri|null)(r|r0)?$", names(.trials), value = TRUE))
  .trials[[paste0(.a, "e")]] <- c(ledger = sub("_20261114$", "YE_20261115", .trials[[.a]][["ledger"]]),
                                 .trials[[.a]][names(.trials[[.a]]) != "ledger"], FS_HC_YEAR_EFFECTS = "fitted",
                                 FS_RF_DOFIT = "NA", # without it the fit step refits spread too (doFit TRUE)
                                 FS_HC_REPLAY_SAVE = "TRUE")
.trials[["lnulle"]][["ledger"]] <- "_crpsCauseAnnLinkNullYE_20261116" # lnull's ledgers copied on Drive after its fit, as for the other <a>e
## 2026-11-17: the null arm again, in one chain: fit (spread, ignition, escape) on the fresh ELF maps (fireSense_ELFs#49/#50)
## and hindcast with the fitted year effects the ignition fit stores, so no ledger copy is needed. Replaces lnull/lnulle,
## whose runs used stale maps (11.3) and hit the save-time bug (SpaDES.core#534).
.trials[["lnullf"]] <- c(ledger = "_crpsCauseAnnLinkNullYE_20261117", .trials[["lnull"]][names(.trials[["lnull"]]) != "ledger"],
                         FS_HC_YEAR_EFFECTS = "fitted")
## 2026-11-20: lnulld, the null hindcast with drawn year effects, like the climate arms and nat (Eliot), for a like-for-like
## null vs covariate comparison and the ANOVA of fit contributors. lnullf's spread and ignition ledgers copied on Drive to
## the new suffix (its own hindcast folder); fits nothing (FS_RF_DOFIT NA); run with FS_CHAIN_STEPS=hc,score.
.trials[["lnulld"]] <- c(ledger = "_crpsCauseAnnLinkNullDraw_20261120", .trials[["lnull"]][names(.trials[["lnull"]]) != "ledger"],
                         FS_RF_DOFIT = "NA")
## 2026-11-20: ANOVA arms (Eliot): what moves fit quality -- covariates (none/fuel/climate/all) x link shape. Every arm is
## lp05 on the current ELF maps, hindcast with drawn year effects, ignition without the year-climate term (as lnulld's
## ignition fit), so arms differ in the spread model only. anAll: all covariates, delta 0.5 (also the lp05 baseline on the
## new maps); anD1: delta 1; anGz: Gompertz (richards nu 0). anFuel/anClim wait for spreadCovariates "fuel"/"climate".
.anovaBase <- c(.trials[["lp05"]][names(.trials[["lp05"]]) != "ledger"], FS_IGNITION_YEAR_CLIMATE = "none")
.trials[["anAll"]] <- c(ledger = "_crpsCauseAnnAnovaAll_20261120", .anovaBase)
.trials[["anD1"]]  <- c(ledger = "_crpsCauseAnnAnovaD1_20261120",
                        .anovaBase[names(.anovaBase) != "FS_SPREAD_POWERLAW_SHAPE"], FS_SPREAD_POWERLAW_SHAPE = "1")
.trials[["anGz"]]  <- c(ledger = "_crpsCauseAnnAnovaGz_20261120", .anovaBase[names(.anovaBase) != "FS_SPREAD_LINK"],
                        FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "0")
## anLg: logistic (richards nu 1, symmetric; Gompertz is nu 0) -- Eliot wants both
.trials[["anLg"]]  <- c(ledger = "_crpsCauseAnnAnovaLg_20261120", .anovaBase[names(.anovaBase) != "FS_SPREAD_LINK"],
                        FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "1")
## 2026-11-16: ignition boosting (ignitionFit#57; Eliot: the ignition model spreads ignitions too evenly). lp05e with only the
## ignition and escape fits redone: lp05xa with the xgb defaults (today's fits, now with the concentration diagnostic), lp05xb
## with deeper trees, slower learning and early stopping. lp05's spread ledger was copied on Drive to each suffix. Ledgers
## _20261117: the _20261116 ones were fitted on the seeded vegetation draw (b67706c, undone in 1cd4fae).
.trials[["lp05xa"]] <- c(ledger = "_crpsCauseAnnLinkP05XgbA_20261117", .trials[["lp05e"]][names(.trials[["lp05e"]]) != "ledger"])
.trials[["lp05xb"]] <- c(ledger = "_crpsCauseAnnLinkP05XgbB_20261117", .trials[["lp05e"]][names(.trials[["lp05e"]]) != "ledger"],
                         FS_IGNITION_XGB = "xgbMaxDepth=5,xgbLearningRate=0.05,xgbNrounds=1500,xgbEarlyStopping=50")
## 2026-11-18: the national rerun (Eliot): lp05's settings, every fitted ELF, production ledger folder, hindcast year effects
## drawn (the module default); the NRV runs (chain steps nrv, nrvreport) with the Biomass_core cohort cap C4 (#135)
.trials[["nat"]] <- c(ledger = "_crpsCauseAnnNat_20261118",
                      .trials[["lp05"]][setdiff(names(.trials[["lp05"]]), c("ledger", "FS_LEDGER_TESTING"))],
                      FS_COHORT_ESTABLISHMENT_LIMIT = "Inf,1,2,3,4,5", FS_LEDGER_TESTING = "FALSE")
## 2026-11-18: climate in the ceiling (Eliot; fireSenseUtils#250, spreadFit#140, spreadPredict#49): lp05 with
## spreadClimate = "ceiling" -- climate moves the power-law ceiling toward p50 instead of adding to x under a fixed ceiling
## (lp05 simulates x2.2 area per SD of CMD vs x4 observed and bends down). Refits spread, ignition and escape; hindcast with
## drawn year effects, as lp05 (fitted ones would absorb the climate signal). Judge by the slope of log annual area on
## climate and the by-climate-class sim/obs table, against lp05.
.trials[["lp05c"]] <- c(ledger = "_crpsCauseAnnLinkP05Ceil_20261119",
                        .trials[["lp05"]][names(.trials[["lp05"]]) != "ledger"], FS_SPREAD_CLIMATE = "ceiling")
## 2026-11-19: the year effect must not soak up climate (Eliot): lp05's yearSpreadSD fits at 8-10 of its bound 10, and a
## negative draw puts every pixel at the floor. lp05sd1 and lp05csd1 are lp05 and lp05c with the year-effect SD capped at 1.
.trials[["lp05sd1"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1_20261119",
                          .trials[["lp05"]][names(.trials[["lp05"]]) != "ledger"], FS_SPREAD_SD_BOUNDS = "0,1")
.trials[["lp05csd1"]] <- c(ledger = "_crpsCauseAnnLinkP05CeilSd1_20261119",
                           .trials[["lp05c"]][names(.trials[["lp05c"]]) != "ledger"], FS_SPREAD_SD_BOUNDS = "0,1")
## lp05p50sd1: lp05sd1 with p_c fixed at the calibrated p50 (spreadFit#141): no early ceiling, every pixel's distance to
## p50 scales with x (the Fable review's simpler form, at delta 0.5: delta 1 gives too many mid-sized fires, Eliot)
.trials[["lp05p50sd1"]] <- c(ledger = "_crpsCauseAnnLinkP05P50Sd1_20261119",
                             .trials[["lp05sd1"]][names(.trials[["lp05sd1"]]) != "ledger"], FS_SPREAD_PC_AT_P50 = "TRUE")
## lp05a: climate activates fuel potential (Eliot; fireSenseUtils#255, spreadFit#142, spreadPredict#51): fuel sets each
## pixel's own ceiling below p50, climate + the year effect set how much of it is reached; delta 0.5, year SD capped at 1
.trials[["lp05a"]] <- c(ledger = "_crpsCauseAnnLinkP05Act_20261120",
                        .trials[["lp05sd1"]][names(.trials[["lp05sd1"]]) != "ledger"], FS_SPREAD_CLIMATE = "activation")
## lp1sd1 (SKIPPED 2026-11-19: delta 1 ruled out): lp05sd1 with delta 1 (one unit of x = one e-fold of distance to p50; the review's simpler form, step 1 of 2:
## step 2 also pins pc at p50, which needs a module option)
.trials[["lp1sd1"]] <- c(ledger = "_crpsCauseAnnLinkP1Sd1_20261119",
                         .trials[["lp05sd1"]][!names(.trials[["lp05sd1"]]) %in% c("ledger", "FS_SPREAD_POWERLAW_SHAPE")],
                         FS_SPREAD_POWERLAW_SHAPE = "1")
## 2026-11-19: ignitionFit#61 turned on a year-level summer-CMD ignition term by default. The spread-structure arms keep
## lp05's ignition model (no term), so they differ from lp05 in spread only.
for (.a in c("lp05c", "lp05sd1", "lp05csd1", "lp05p50sd1", "lp05a"))
  .trials[[.a]] <- c(.trials[[.a]], FS_IGNITION_YEAR_CLIMATE = "none")
## 2026-11-21 (Eliot): the remaining ANOVA arms, spread covariates by group (fireSense_dataPrepFit#116): anFuel = youngAge,
## fuel and non-forest only; anClim = the climate term(s) only. Same base as anAll (free signs, the spreadFit#143 default).
.trials[["anFuel"]] <- c(ledger = "_crpsCauseAnnAnovaFuel_20261121", .anovaBase, FS_SPREAD_COVARIATES = "fuel")
.trials[["anClim"]] <- c(ledger = "_crpsCauseAnnAnovaClim_20261121", .anovaBase, FS_SPREAD_COVARIATES = "climate")
## 2026-11-22 (Eliot): the ANOVA's two best choices together, plus the climate split: climate-only spread, logistic link
## (richards nu 1, as anLg), between-year + within-year climate terms. Same base as anClim/anLg, so it compares with them.
.trials[["anClimLgSplit"]] <- c(ledger = "_crpsCauseAnnAnovaClimLgSplit_20261122", .anovaBase[names(.anovaBase) != "FS_SPREAD_LINK"],
                                FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "1", FS_SPREAD_COVARIATES = "climate",
                                FS_SPREAD_CLIMATE_SPLIT = "TRUE")
## lp05sd1split: lp05sd1 with the spread climate split into a between-year and a within-year term (fireSenseUtils#244,
## dataPrepFit#108; Eliot 2026-11-20): does a separate year-to-year coefficient carry the dry-year signal? Free signs (new
## default), so its comparison with lp05sd1 (constrained signs) also includes the sign change.
.trials[["lp05sd1split"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1Split_20261121",
                               .trials[["lp05sd1"]][names(.trials[["lp05sd1"]]) != "ledger"], FS_SPREAD_CLIMATE_SPLIT = "TRUE")
## 2026-11-22 (Eliot): lp05 and lp05sd1 refit on the current ELF maps with free signs (the spreadFit#143 default), as the
## like-for-like baselines of the climate split and the other free-sign arms. lp05's 11.4 hindcast was on the pre-11-17 map
## and both were fitted with the old sign rules, so neither compared with lp05sd1split.
.trials[["lp05f"]] <- c(ledger = "_crpsCauseAnnLinkP05Free_20261122", .trials[["lp05"]][names(.trials[["lp05"]]) != "ledger"])
.trials[["lp05sd1f"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1Free_20261122",
                           .trials[["lp05sd1"]][names(.trials[["lp05sd1"]]) != "ledger"])
## 2026-11-23: attribution runs (FS_SET=attrib), the national fit (nat) with its NRV cohort cap. FS_ATTRIB_REPS: reps of the
## simulated-fire arms C and D (40; the pilot 3), A and B are one rep each
.trials[["attrib"]] <- c(.trials[["nat"]], FS_ATTRIB_REPS = "40")
.trials[["attribPilot"]] <- c(.trials[["nat"]], FS_ATTRIB_REPS = "3")
## 2026-11-24 (Eliot): the gaps of the feature comparison on the 4 test ELFs (6.6.2, 11.3, 11.4, 14.3). The launch builds a newer
## library than the older arms were fitted on, so every pair is fitted in the same campaign: each *Now trial is the comparator
## (its older arm's settings, a new ledger) and every other trial is its comparator plus ONE change, each with its own ledger.
## anAll vs anAllNow is the only cross-library comparison (the library and the prescribed-burn exclusion).
## Pairs: anAllNow -> anAllSigns (constrained signs), anAllCeil (spreadClimate "ceiling"), anNone (spreadCovariates "none", the
## ANOVA null); lp05sd1fNow -> lp05sd1fAct (spreadClimate "activation"), lp05sd1fP50 (p_c fixed at p50);
## anClimNow -> anClimLg (logistic link), anClimSplit (climate split); anClimLgSplitNow = anClimLgSplit refit on all 4 ELFs.
.trials[["anAllNow"]] <- c(ledger = "_crpsCauseAnnAnovaAllNow_20261124", .anovaBase)
.trials[["anAllSigns"]] <- c(ledger = "_crpsCauseAnnAnovaAllSigns_20261124", .trials[["anAllNow"]][names(.trials[["anAllNow"]]) != "ledger"],
                             FS_SPREAD_COEF_SIGNS = "constrained")
.trials[["anAllCeil"]] <- c(ledger = "_crpsCauseAnnAnovaAllCeil_20261124", .trials[["anAllNow"]][names(.trials[["anAllNow"]]) != "ledger"],
                            FS_SPREAD_CLIMATE = "ceiling")
.trials[["anNone"]] <- c(ledger = "_crpsCauseAnnAnovaNone_20261124", .trials[["anAllNow"]][names(.trials[["anAllNow"]]) != "ledger"],
                         FS_SPREAD_COVARIATES = "none")
.trials[["lp05sd1fNow"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1FreeNow_20261124", .trials[["lp05sd1f"]][names(.trials[["lp05sd1f"]]) != "ledger"])
.trials[["lp05sd1fAct"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1FreeAct_20261124",
                              .trials[["lp05sd1fNow"]][names(.trials[["lp05sd1fNow"]]) != "ledger"], FS_SPREAD_CLIMATE = "activation")
.trials[["lp05sd1fP50"]] <- c(ledger = "_crpsCauseAnnLinkP05Sd1FreeP50_20261124",
                              .trials[["lp05sd1fNow"]][names(.trials[["lp05sd1fNow"]]) != "ledger"], FS_SPREAD_PC_AT_P50 = "TRUE")
.trials[["anClimNow"]] <- c(ledger = "_crpsCauseAnnAnovaClimNow_20261124", .trials[["anClim"]][names(.trials[["anClim"]]) != "ledger"])
.trials[["anClimLg"]] <- c(ledger = "_crpsCauseAnnAnovaClimLg_20261124", .trials[["anClimNow"]][!names(.trials[["anClimNow"]]) %in% c("ledger", "FS_SPREAD_LINK")],
                           FS_SPREAD_LINK = "richards", FS_SPREAD_RICHARDS_NU = "1")
.trials[["anClimSplit"]] <- c(ledger = "_crpsCauseAnnAnovaClimSplit_20261124", .trials[["anClimNow"]][names(.trials[["anClimNow"]]) != "ledger"],
                              FS_SPREAD_CLIMATE_SPLIT = "TRUE")
.trials[["anClimLgSplitNow"]] <- c(ledger = "_crpsCauseAnnAnovaClimLgSplitNow_20261124",
                                   .trials[["anClimLgSplit"]][names(.trials[["anClimLgSplit"]]) != "ledger"])
## 2026-11-25 (Eliot): the ClimateSignal campaign on the 4 test ELFs. Simulated annual area responds to climate at ~60% of
## the observed slope nationally. ClimBaseline = lp05sd1fNow with the ignition year-climate term at its default (CMDsm;
## lp05sd1f had "none"). Each other arm changes ONE thing from it (the ones that say "+" change two), all fitted in one
## launch (one library): NoYearEffect (no spread year effect, so climate carries all year-to-year variation);
## AnnualTerm0.5x / 1.5x (annual-area weight 520 -> 260 / 780); ClimateWeights (extreme-climate years count more in the
## annual-area term); ClimateSlopeTerm (CRPS term for the climate slope of annual area, weight 500); NoYearEffectSlopeTerm
## (NoYearEffect + that term); SpreadCurve (extra softplus curve term per spread climate variable); EscapeTerm (escapes
## get a year-climate term, CMDsm); EscapeTermLogistic (+ S-curve shape for both ignition year-climate terms);
## EscapeTermLogisticClimW (+ extreme years decide the year-climate slope). VarPartNone/Clim/Fuel are the variance
## partition (not validation): the commonality split of climate vs fuel needs the none / climate-only / fuel-only fits
## on the same library as ClimBaseline (= climate + fuel).
.trials[["ClimBaseline"]] <- c(ledger = "_ClimBaseline_20261125",
                               .trials[["lp05sd1fNow"]][!names(.trials[["lp05sd1fNow"]]) %in% c("ledger", "FS_IGNITION_YEAR_CLIMATE")])
.climArm <- function(name, base = "ClimBaseline", ...) { # base's settings with the named ones replaced
  .set <- list(...)
  .trials[[name]] <<- c(ledger = paste0("_", name, "_20261125"),
                        .trials[[base]][!names(.trials[[base]]) %in% c("ledger", names(.set))],
                        unlist(.set))
}
.climBaseW <- .trials[["ClimBaseline"]][["FS_SPREAD_CRPS_WEIGHTS"]]
.climArm("NoYearEffect", FS_SPREAD_SD_BOUNDS = "NA")
.climArm("AnnualTerm0.5x", FS_SPREAD_CRPS_WEIGHTS = sub("annualArea=520", "annualArea=260", .climBaseW))
.climArm("AnnualTerm1.5x", FS_SPREAD_CRPS_WEIGHTS = sub("annualArea=520", "annualArea=780", .climBaseW))
.climArm("ClimateWeights", FS_SPREAD_ANNUAL_YEAR_WEIGHTS = "climate")
.climArm("ClimateSlopeTerm", FS_SPREAD_CRPS_WEIGHTS = paste0(.climBaseW, ",climateSlope=500"))
.climArm("NoYearEffectSlopeTerm", base = "NoYearEffect", FS_SPREAD_CRPS_WEIGHTS = paste0(.climBaseW, ",climateSlope=500"))
.climArm("SpreadCurve", FS_SPREAD_CLIMATE_CURVE = "TRUE")
.climArm("EscapeTerm", FS_ESCAPE_YEAR_CLIMATE = "CMDsm")
.climArm("EscapeTermLogistic", base = "EscapeTerm", FS_YEAR_CLIMATE_SHAPE = "logistic")
.climArm("EscapeTermLogisticClimW", base = "EscapeTermLogistic", FS_YEAR_CLIMATE_WEIGHTS = "climate")
## 2026-11-30 (Eliot): the ignition spatial field (ignitionFit#65, ignitionPredict#51) scored like the other arms.
## ClimBaseline's spread ledger copied on Drive to this suffix, so only ignition and escape refit (FS_RF_DOFIT NA).
.climArm("IgnitionSpatialField", FS_IGNITION_SPATIAL_FIELD = "twoStage", FS_RF_DOFIT_SPREAD = "FALSE", FS_RF_DOFIT_IGNITION = "NA")
.trials[["IgnitionSpatialField"]][["ledger"]] <- "_IgnitionSpatialField_20261130"
## 2026-11-30 (Eliot): the national hindcast with the ignition spatial field. natISF = nat + the field: nat's spread ledger
## copied on Drive (production folder), so only ignition and escape refit. natNow = nat unchanged, hindcast and score only on
## today's code (nat's spread and ignition ledgers copied), the baseline natISF is compared with (nat itself ran on Nov 18 code).
.trials[["natISF"]] <- c(ledger = "_natISF_20261130", .trials[["nat"]][!names(.trials[["nat"]]) %in% c("ledger", "FS_LEDGER_TESTING")],
                         FS_IGNITION_SPATIAL_FIELD = "twoStage", FS_RF_DOFIT_SPREAD = "FALSE", FS_RF_DOFIT_IGNITION = "NA")
## 2026-12-01 (Eliot "yes, relaunch natNow"): natNow is the age-effect baseline for natAge: today's code, old (NFDB) ages,
## nat's spread fits (spread ledger copied to _natNowIgn_20261201 on Drive), ignition and escape refit (FS_RF_DOFIT NA).
.trials[["natNow"]] <- c(ledger = "_natNowIgn_20261201", .trials[["nat"]][!names(.trials[["nat"]]) %in% c("ledger", "FS_LEDGER_TESTING")], FS_RF_DOFIT_SPREAD = "FALSE", FS_RF_DOFIT_IGNITION = "NA")
## 2026-11-30 (Eliot): the new disturbance ages (opt in: ageDisturbanceSources "all"; LandR#299, BbDP#159, dataPrepFit#121,
## dataPrepPredict#52) for ignition and escape only: no spread refit this round. Both arms reuse nat's spread fits (its spread
## ledger copied on Drive) and refit ignition and escape (FS_RF_DOFIT NA); natAgeISF adds the ignition spatial field.
.trials[["natAge"]] <- c(ledger = "_natAgeIgn_20261130", .trials[["nat"]][!names(.trials[["nat"]]) %in% c("ledger", "FS_LEDGER_TESTING")],
                         FS_AGE_DISTURBANCE_SOURCES = "all", FS_RF_DOFIT_SPREAD = "FALSE", FS_RF_DOFIT_IGNITION = "NA")
.trials[["natAgeISF"]] <- c(ledger = "_natAgeISF_20261130", .trials[["natAge"]][names(.trials[["natAge"]]) != "ledger"],
                            FS_IGNITION_SPATIAL_FIELD = "twoStage")
## 2026-12-10 (Eliot): the Full Campaign baseline (campaign doc https://claude.ai/artifact/HAiRA8HH3EfbzcQMrJXAxi): ClimBaseline's
## settings (lp05 spread, free signs, year SD capped at 1, CMDsm ignition year term, current escape) with the "all" stand-age
## rule; ignition, escape and spread all refit, on the class-240 fix, Pre-CanLaD and ClimateNA v7.70 to 2025. Every ELF.
## Production ledger folder (Eliot 2026-12-11): these fits replace nat as the production fits.
.trials[["Baseline"]] <- c(ledger = "_Baseline_20261210",
                           .trials[["ClimBaseline"]][!names(.trials[["ClimBaseline"]]) %in% c("ledger", "FS_LEDGER_TESTING")],
                           FS_AGE_DISTURBANCE_SOURCES = "all", FS_LEDGER_TESTING = "FALSE")
.varPart <- c(None = "none", Clim = "climate", Fuel = "fuel")
for (.n in names(.varPart))
  .trials[[paste0("VarPart", .n)]] <- c(ledger = paste0("_VarPart", .n, "_20261125"),
                                        .trials[["ClimBaseline"]][!names(.trials[["ClimBaseline"]]) %in% c("ledger", "FS_SPREAD_COVARIATES")],
                                        FS_SPREAD_COVARIATES = .varPart[[.n]])
## the ELF map and which ELFs have a fit: the same for every launch of this call
.ELFinds <- fireSenseUtils::runELFs(outs, whatOut = "allNames")
.ELFsFitted <- fireSenseUtils::runELFs(outs, whatOut = "fittedNamesOnly")
.slurm <- nzchar(Sys.which("sbatch"))
## FS_DRY_RUN=TRUE (Slurm): write the queue and the job scripts (logs/<queue>/worker_*.sh), submit nothing
.dryRun <- isTRUE(as.logical(Sys.getenv("FS_DRY_RUN", "FALSE")))

## One step's queue rows: the FS_SET `set` with the trial's settings. A setting is read from `over` (FS_SET=chain's
## per-step values), else the environment, else the trial's value (FS_TRIAL, see "Spread-fit trials" above), else
## its default. Returns the rows and what the launch needs (queue name, workers, the setting lookup).
.step <- function(set, trial = Sys.getenv("FS_TRIAL"), over = character()) {
  .tv <- character()
  .ev <- function(x, unset = "") {
    if (x %in% names(over)) return(over[[x]])
    v <- Sys.getenv(x)
    if (nzchar(v)) v else if (x %in% names(.tv)) .tv[[x]] else unset
  }
  if (nzchar(trial)) {
    if (!trial %in% names(.trials)) stop("FS_TRIAL must be one of ", paste(names(.trials), collapse = ", "))
    .t <- .trials[[trial]]
    ## every trial is an experiment: its ledgers go to the Drive "testing" folders unless it says otherwise (only nat, the
    ## national production fit, and the attrib runs that read it, say FALSE) (Eliot 2026-12-02)
    if (!"FS_LEDGER_TESTING" %in% names(.t)) .t <- c(.t, FS_LEDGER_TESTING = "TRUE")
    .tv <- c(.trialBase[setdiff(names(.trialBase), names(.t))], .t[names(.t) != "ledger"],
             FS_RF_SUFFIX = .t[["ledger"]], FS_HC_LEDGER = .t[["ledger"]], FS_HC_TAG = trial,
             FS_RF_TAG = paste0(trial, "_", gsub("\\.", "_", gsub(",", "-", .ev("FS_RF_ELFS")))))
  }

  .phase1Only <- isTRUE(as.logical(.ev("FS_PHASE1_ONLY", "FALSE")))
  .set <- set
  ## FS_SET=attrib: the NRV predict wave with the attribution arms (.attrib rows, below), from the trial's ledger
  .attribSet <- identical(.set, "attrib")
  if (.attribSet) {
    .set <- "nrv"; over["FS_NRV_WAVE"] <- "predict"
    if (!nzchar(.ev("FS_RF_SUFFIX"))) stop("FS_SET=attrib needs FS_TRIAL=attrib or attribPilot (its ledger)")
    if (!nzchar(.ev("FS_NRV_LEDGER"))) over["FS_NRV_LEDGER"] <- .ev("FS_RF_SUFFIX")
  }
  ## FS_SET=fit and FS_SET=phase1: the nrv fit wave (phases 1 + 2) and its phase 1 alone, under their own labels
  .setLabel <- .set
  if (.set %in% c("fit", "phase1")) {
    .phase1Only <- identical(.set, "phase1"); .set <- "nrv"; over["FS_NRV_WAVE"] <- "fit"
  }
  .fast <- identical(.set, "fasthc") # a replay hindcast: a hindcast of the same jobs with its own folder and queue
  if (.fast) {
    for (.v in c("FS_FASTHC_FROM", "FS_FASTHC_TAG")) if (!nzchar(.ev(.v))) stop("FS_SET=fasthc needs ", .v)
    .set <- "hindcast"; over["FS_HC_ALLSETS"] <- "TRUE" # the reference's 20 reps
  }

  ## hindcast and score years: every fire year of the fits, 1986-2024 (decided 2026-10-25); FS_HC_YEARS=<years,...> for a subset.
  ## Y+1: SCANFI year Y may already show year Y's burns, so year Y+1 uses SCANFI Y (pre-burn vegetation)
  .hcYears <- if (nzchar(.ev("FS_HC_YEARS"))) as.integer(.split(.ev("FS_HC_YEARS"))) else 1986:2024

  if (identical(.set, "nrv")) {
    ## fit:      fit every named ELF (refit), then stop. With FS_PHASE1_ONLY=TRUE: build caches only.
    ## predict:  1000-year NRV runs, reps 1-5, from the ledger fit. Name only ELFs whose fit is DONE.
    ## ignition: refit ignition and escape only; the spread fit is reused from the ledger.
    .wave <- .ev("FS_NRV_WAVE")
    .waves <- c(fit = 13L, predict = 6L, ignition = 10L) # default workers
    if (!.wave %in% names(.waves)) stop("FS_SET=nrv needs FS_NRV_WAVE=fit, predict or ignition")
    if (.phase1Only && .wave != "fit") stop("FS_SET=nrv phase 1 is only for FS_NRV_WAVE=fit")
    .ELFs <- .split(.ev("FS_NRV_ELFS", "14.4,4.1,4.2.2"))
    .tag <- .ev("FS_NRV_TAG", if (.attribSet) paste0(.ev("FS_HC_TAG"), "_", paste(.ELFs, collapse = "-")) else paste0("2026-10-08f_", paste(.ELFs, collapse = "-")))
    .phaseSetup <- list(queue = if (.attribSet) paste0("experiment_queue_attrib_", .tag, ".rds")
                                else if (.setLabel %in% c("fit", "phase1")) paste0("experiment_queue_", .setLabel, "_", .tag, ".rds")
                                else paste0("experiment_queue_nrv_", .tag, "_wave", .wave, if (.phase1Only) "_phase1", ".rds"),
                        onlyELFs = if (!identical(.ELFs, "all")) .ELFs,
                        reps = if (.attribSet) seq_len(as.integer(.ev("FS_ATTRIB_REPS", "40"))) # the most reps any arm runs
                               else if (nzchar(.ev("FS_NRV_REPS"))) as.integer(.split(.ev("FS_NRV_REPS")))
                               else if (.wave == "predict") 1:5 else 1L,
                        n_workers = as.integer(.ev("FS_NRV_WORKERS", if (.phase1Only) 12L else if (.attribSet) 16L else .waves[[.wave]])),
                        ledgerSuffix = .ev("FS_NRV_LEDGER"), # "" = global.R's .spreadFitFileSuffix
                        refit = .wave == "fit",
                        predict = .wave == "predict")
  } else if (identical(.set, "hindcast")) {
    ## one job per ELF x SCANFI year x spread parameter set (.rep); each job runs 10 decimal-year reps.
    ## FS_HC_JOBS=<ELF>/<year>/<set>,... reruns only those jobs. FS_HC_INTERLEAVE=TRUE takes one job of each ELF
    ## in turn, so workers do not queue behind one ELF's cache build.
    if (.phase1Only) stop("FS_SET=hindcast has no phase-1 form")
    if (!nzchar(.ev("FS_HC_ELFS"))) stop("FS_SET=hindcast needs FS_HC_ELFS=<ELFs with a fit, comma-separated>")
    .phaseSetup <- list(queue = paste0("experiment_queue_", if (.fast) "fasthc" else "hindcast", "_", .ev("FS_HC_TAG", format(Sys.Date(), "%Y-%m-%d")), if (.fast) paste0("_", .ev("FS_FASTHC_TAG")), ".rds"),
                        onlyELFs = .split(.ev("FS_HC_ELFS")),
                        ## FS_HC_ALLSETS=TRUE: one job per ELF x year runs all sets (20 reps, 5 x 4), so one .rep
                        hcAllSets = isTRUE(as.logical(.ev("FS_HC_ALLSETS", "FALSE"))),
                        reps = as.integer(.split(.ev("FS_HC_SETS", if (isTRUE(as.logical(.ev("FS_HC_ALLSETS", "FALSE")))) "1" else "1,2,3,4,5"))),
                        hindcastYears = .hcYears,
                        ledgerSuffix = .ev("FS_HC_LEDGER"), # "" = production ledger
                        hcIgnitions = if (nzchar(.ev("FS_HC_IGNITIONS"))) .ev("FS_HC_IGNITIONS"), # unset: drawn ("predicted"); "observedEscapes": spread the observed escapes
                        spreadCovariates = if (nzchar(.ev("FS_SPREAD_COVARIATES"))) .ev("FS_SPREAD_COVARIATES"), # a hindcast of a null fit ("none") builds the same intercept-only formula
                        spreadClimateSplit = if (nzchar(.ev("FS_SPREAD_CLIMATE_SPLIT"))) .ev("FS_SPREAD_CLIMATE_SPLIT"), # unset: the module default (FALSE); "TRUE": between-year + within-year climate terms
                        ## the hindcast rebuilds inputs and checks the stored fits against these settings, so it needs the fit's values
                        spreadClimateCurve = if (nzchar(.ev("FS_SPREAD_CLIMATE_CURVE"))) .ev("FS_SPREAD_CLIMATE_CURVE"), # same value as the fit
                        ignitionYearClimate = if (nzchar(.ev("FS_IGNITION_YEAR_CLIMATE"))) .ev("FS_IGNITION_YEAR_CLIMATE"), # same value as the fit
                        ignitionSpatialField = if (nzchar(.ev("FS_IGNITION_SPATIAL_FIELD"))) .ev("FS_IGNITION_SPATIAL_FIELD"), # unset: the module default ("none"); "twoStage": a smooth spatial field on top of the ignition fit (ignitionFit#65); hindcasts need the same value, or the stored fit is refit
                        ageDisturbanceSources = if (nzchar(.ev("FS_AGE_DISTURBANCE_SOURCES"))) .ev("FS_AGE_DISTURBANCE_SOURCES"), # unset: Biomass_borealDataPrep default ("NFDB"); "all": NFDB, NBAC and CanLaD incl. harvest set stand age and youngAge (BbDP#159, dataPrepFit#121, dataPrepPredict#52); hindcasts need the same value
                        escapeYearClimate = if (nzchar(.ev("FS_ESCAPE_YEAR_CLIMATE"))) .ev("FS_ESCAPE_YEAR_CLIMATE"), # same value as the fit
                        yearClimateShape = if (nzchar(.ev("FS_YEAR_CLIMATE_SHAPE"))) .ev("FS_YEAR_CLIMATE_SHAPE"), # same value as the fit
                        yearClimateWeights = if (nzchar(.ev("FS_YEAR_CLIMATE_WEIGHTS"))) .ev("FS_YEAR_CLIMATE_WEIGHTS"), # same value as the fit
                        fireCauses = if (nzchar(.ev("FS_FIRE_CAUSES"))) .ev("FS_FIRE_CAUSES"), # unset: the module defaults; e.g. "natural,unknown" (same value as the fit's)
                        n_workers = as.integer(.ev("FS_HC_WORKERS", "12")),
                        refit = FALSE,
                        predict = TRUE)
  } else if (identical(.set, "refit")) {
    ## refit the named ELFs, fit only. Same rep (1) and ledger suffix ("") as production by default: a separate rep or
    ## suffix puts different labels in the cache keys and redoes data preparation (2026-10-19)
    ## With FS_PHASE1_ONLY=TRUE: build caches only, from the same rows, so a fit elsewhere (the GPSC) finds them
    if (!nzchar(.ev("FS_RF_ELFS"))) stop("FS_SET=refit needs FS_RF_ELFS")
    .phaseSetup <- list(queue = paste0("experiment_queue_refit_", .ev("FS_RF_TAG", format(Sys.Date(), "%Y-%m-%d")),
                                       if (.phase1Only) "_phase1", ".rds"),
                        onlyELFs = .split(.ev("FS_RF_ELFS")),
                        reps = as.integer(.ev("FS_RF_REP", "1")),
                        ledgerSuffix = .ev("FS_RF_SUFFIX", ""),
                        spreadLink = if (nzchar(.ev("FS_SPREAD_LINK"))) .ev("FS_SPREAD_LINK"), # unset: the module default
                        spreadCovariates = if (nzchar(.ev("FS_SPREAD_COVARIATES"))) .ev("FS_SPREAD_COVARIATES"), # unset: the module default ("all"); "none" = intercept-only spread (the null arm)
                        spreadClimateSplit = if (nzchar(.ev("FS_SPREAD_CLIMATE_SPLIT"))) .ev("FS_SPREAD_CLIMATE_SPLIT"), # unset: the module default (FALSE); "TRUE": between-year + within-year climate terms
                        saveFitTables = if (nzchar(.ev("FS_SAVE_FIT_TABLES"))) .ev("FS_SAVE_FIT_TABLES"), # unset: none; "ignition,escape": dataPrepFit writes those fit tables to outputPath (fireSense_dataPrepFit#119)
                        spreadLowerAsymptote = if (nzchar(.ev("FS_SPREAD_LOWER_ASYMPTOTE"))) .ev("FS_SPREAD_LOWER_ASYMPTOTE"), # unset: the module default lowerAsymptote (0.13); "0.001" = the minimum
                        spreadRichardsNu = if (nzchar(.ev("FS_SPREAD_RICHARDS_NU"))) .ev("FS_SPREAD_RICHARDS_NU"), # unset: the module default richardsNu (0.5); "0" = Gompertz
                        spreadWeighted = if (nzchar(.ev("FS_SPREAD_WEIGHTED"))) .ev("FS_SPREAD_WEIGHTED"), # unset: the module default (FALSE)
                        spreadGateRefusal = if (nzchar(.ev("FS_SPREAD_GATE_REFUSAL"))) .ev("FS_SPREAD_GATE_REFUSAL"), # unset: the module default ("minLik"); "simulate": a gate-refused year is still simulated and scored
                        spreadReps = if (nzchar(.ev("FS_SPREAD_REPS"))) .ev("FS_SPREAD_REPS"), # unset: the module default objfunFireReps
                        spreadCrpsWeights = if (nzchar(.ev("FS_SPREAD_CRPS_WEIGHTS"))) .ev("FS_SPREAD_CRPS_WEIGHTS"), # unset: fireSenseUtils::crpsWeightsDefault(); "fire=1,adTest=0.34,..."
                        fireCauses = if (nzchar(.ev("FS_FIRE_CAUSES"))) .ev("FS_FIRE_CAUSES"), # unset: the module defaults; e.g. "natural,unknown" (ignition, escape and spread fits)
                        ignitionYearClimate = if (nzchar(.ev("FS_IGNITION_YEAR_CLIMATE"))) .ev("FS_IGNITION_YEAR_CLIMATE"), # unset: the module default ("CMDsm"); "none": no year-level climate term (ignitionFit#61)
                        ignitionSpatialField = if (nzchar(.ev("FS_IGNITION_SPATIAL_FIELD"))) .ev("FS_IGNITION_SPATIAL_FIELD"), # unset: the module default ("none"); "twoStage": a smooth spatial field on top of the ignition fit (ignitionFit#65); hindcasts need the same value, or the stored fit is refit
                        ageDisturbanceSources = if (nzchar(.ev("FS_AGE_DISTURBANCE_SOURCES"))) .ev("FS_AGE_DISTURBANCE_SOURCES"), # unset: Biomass_borealDataPrep default ("NFDB"); "all": NFDB, NBAC and CanLaD incl. harvest set stand age and youngAge (BbDP#159, dataPrepFit#121, dataPrepPredict#52); hindcasts need the same value
                        ignitionXgb = if (nzchar(.ev("FS_IGNITION_XGB"))) .ev("FS_IGNITION_XGB"), # unset: the module defaults; e.g. "xgbMaxDepth=5,xgbLearningRate=0.05,xgbNrounds=1500,xgbEarlyStopping=50"
                        spreadTests = if (nzchar(.ev("FS_SPREAD_TESTS"))) .ev("FS_SPREAD_TESTS"), # unset: the module default DEoptimTests
                        spreadInitialPop = if (nzchar(.ev("FS_SPREAD_INITIALPOP"))) .ev("FS_SPREAD_INITIALPOP"), # unset: the module default start
                        spreadInitialPopMethod = if (nzchar(.ev("FS_SPREAD_INITPOP_METHOD"))) .ev("FS_SPREAD_INITPOP_METHOD"), # unset: the module default ("calibration")
                        spreadSdBounds = if (nzchar(.ev("FS_SPREAD_SD_BOUNDS"))) .ev("FS_SPREAD_SD_BOUNDS"), # unset: the module default c(0, 10); "0,1" caps the year-effect SD at 1; "NA" = no year effect
                        spreadFireSdBounds = if (nzchar(.ev("FS_SPREAD_FIRE_SD_BOUNDS"))) .ev("FS_SPREAD_FIRE_SD_BOUNDS"), # unset: the module default c(0, 10) (whole-landscape fits); "NA" = no per-fire effect
                        prepAreaMult = if (nzchar(.ev("FS_PREP_AREA_MULT"))) .ev("FS_PREP_AREA_MULT"), # unset: the module default (10 * multiplier(size)); "40" = buffers 4x as large
                        spreadSizeLikDf = if (nzchar(.ev("FS_SPREAD_SIZELIK_DF"))) .ev("FS_SPREAD_SIZELIK_DF"), # unset: the module default sizeLikDf (5); "30" = per-fire t likelihood with df 30
                        wholeLandscape = if (nzchar(.ev("FS_WHOLE_LANDSCAPE"))) .ev("FS_WHOLE_LANDSCAPE"), # unset: buffered fit; "TRUE": every fire spreads on the whole ELF (whole-ELF covariate tables from dataPrepFit)
                        spreadPowerLawShape = if (nzchar(.ev("FS_SPREAD_POWERLAW_SHAPE"))) .ev("FS_SPREAD_POWERLAW_SHAPE"), # unset: the module default powerLawShape (1); e.g. "2" = sharper rise of the power-law link toward p_c
                        spreadPcAtP50 = if (nzchar(.ev("FS_SPREAD_PC_AT_P50"))) as.logical(.ev("FS_SPREAD_PC_AT_P50")), # unset: the module default (FALSE); TRUE: p_c fixed at p50 (spreadFit#141)
                        spreadClimate = if (nzchar(.ev("FS_SPREAD_CLIMATE"))) .ev("FS_SPREAD_CLIMATE"), # unset: the module default ("predictor"); "ceiling": climate moves the power-law ceiling toward p50
                        spreadCoefSigns = if (nzchar(.ev("FS_SPREAD_COEF_SIGNS"))) .ev("FS_SPREAD_COEF_SIGNS"), # unset: the module default ("free"); "constrained": drought and fuel terms >= 0, youngAge <= 0
                        annualAreaYearWeights = if (nzchar(.ev("FS_SPREAD_ANNUAL_YEAR_WEIGHTS"))) .ev("FS_SPREAD_ANNUAL_YEAR_WEIGHTS"), # unset: the module default ("equal"); "climate": extreme-climate years count more in the annual-area term
                        annualClimateCovariate = if (nzchar(.ev("FS_SPREAD_ANNUAL_CLIMATE"))) .ev("FS_SPREAD_ANNUAL_CLIMATE"), # unset: the module default ("CMDsm"); the climate covariate behind annualAreaYearWeights and crpsWeights climateSlope
                        spreadClimateCurve = if (nzchar(.ev("FS_SPREAD_CLIMATE_CURVE"))) .ev("FS_SPREAD_CLIMATE_CURVE"), # unset: the module default (FALSE); "TRUE": extra softplus curve term per spread climate variable (dataPrepFit)
                        escapeYearClimate = if (nzchar(.ev("FS_ESCAPE_YEAR_CLIMATE"))) .ev("FS_ESCAPE_YEAR_CLIMATE"), # unset: the module default (NA, no escape year-climate term); e.g. "CMDsm"
                        yearClimateShape = if (nzchar(.ev("FS_YEAR_CLIMATE_SHAPE"))) .ev("FS_YEAR_CLIMATE_SHAPE"), # unset: the module default ("loglinear"); "logistic": S-curve of both ignition year climate terms
                        yearClimateWeights = if (nzchar(.ev("FS_YEAR_CLIMATE_WEIGHTS"))) .ev("FS_YEAR_CLIMATE_WEIGHTS"), # unset: the module default ("equal"); "climate": extreme years decide the year climate slope
                        n_workers = as.integer(.ev("FS_RF_WORKERS", length(.split(.ev("FS_RF_ELFS"))))), # each fit is a cluster; FS_RF_WORKERS caps fits at once
                        refit = TRUE,
                        predict = FALSE)
  } else if (identical(.set, "score")) {
    ## Phase 4: one job scores the hindcasts of every ELF (global.R runs fireSimulator_validation). FS_HC_TAG and FS_HC_LEDGER name the
    ## hindcast to score; on Slurm it starts after every job of that hindcast has ended (afterany, even if some failed)
    .phaseSetup <- list(queue = paste0("experiment_queue_score_", .ev("FS_HC_TAG", format(Sys.Date(), "%Y-%m-%d")), ".rds"),
                        onlyELFs = .split(.ev("FS_HC_ELFS", "4.1")), # a single row; the job reads every ELF found
                        reps = 1L,
                        ledgerSuffix = .ev("FS_HC_LEDGER"),
                        hcIgnitions = if (nzchar(.ev("FS_HC_IGNITIONS"))) .ev("FS_HC_IGNITIONS"), # scores the observedEscapes hindcast (its own folders)
                        n_workers = 1L,
                        refit = FALSE,
                        predict = FALSE,
                        score = TRUE)
  } else if (identical(.set, "nrvreport")) {
    ## The NRV page: one job per ELF summarises that ELF's 5 finished NRV runs with the summary modules in mode = "multi"
    ## (global.R's .nrvReport branch) and keeps the page's tables and figures in outputs/nrvreport_<FS_NRVR_TAG>/<ELF>/.
    ## FS_NRVR_MODULES=<folder>: the summary modules from that folder instead of modules/ (a test of changed copies)
    ## FS_NRVR_MAP=TRUE: one light job redraws the map of the ELFs reported so far (outputs/nrvreport_<tag>/ELFmap.png),
    ## from the saved NRV run of the first reported ELF
    ## FS_NRVR_LAYER=<reporting layer> with FS_NRVR_ELFS=<the ELFs it spans>: one light job combines that layer's units across
    ## those ELFs' reports into one NRV per unit and one for the whole layer (fireSense_summary mode = "nrvRegion"), in
    ## outputs/nrvreport_<tag>/region_<layer>/. The ELF reports must have been made with units.csv (NRV_summary >= #41).
    .map <- isTRUE(as.logical(.ev("FS_NRVR_MAP", "FALSE")))
    .region <- .ev("FS_NRVR_LAYER", "")
    .ELFs <- if (nzchar(.region)) .split(.ev("FS_NRVR_ELFS"))[1] else if (.map) basename(dirname(Sys.glob(file.path(.basePath, "outputs", paste0("nrvreport_", .ev("FS_NRVR_TAG", "phase5")),
                                                            "*", "DONE.txt"))))[1]
             else .split(.ev("FS_NRVR_ELFS"))
    if (!length(.ELFs) || anyNA(.ELFs) || !all(nzchar(.ELFs)))
      stop("FS_SET=nrvreport needs FS_NRVR_ELFS=<ELFs whose 5 NRV runs are DONE>, or FS_NRVR_MAP=TRUE once one ELF is reported")
    .phaseSetup <- list(queue = paste0("experiment_queue_nrvreport_", .ev("FS_NRVR_TAG", "phase5"), if (.map) "_map",
                                       if (nzchar(.region)) paste0("_region_", .region), "_",
                                       format(Sys.time(), "%Y%m%d-%H%M"), ".rds"),
                        onlyELFs = .ELFs,
                        reps = 1L,
                        n_workers = length(.ELFs), # one job per ELF
                        refit = FALSE,
                        predict = FALSE,
                        nrvReport = .ev("FS_NRVR_TAG", "phase5"),
                        nrvReportMap = .map,
                        nrvRegionLayer = if (nzchar(.region)) .region,
                        nrvRegionELFs = if (nzchar(.region)) .ev("FS_NRVR_ELFS"))
  } else {
    stop("Set FS_SET=nrv, phase1, hindcast, refit, score, nrvreport or chain")
  }

  ####################
  # Build the queue rows
  ####################
  expt <- expand.grid(.ELFind = .ELFinds, .rep = .phaseSetup$reps, stringsAsFactors = FALSE)
  expt$.GCM <- "NRV"
  expt$.basePath <- .basePath
  ## doFit per model (global.R .spreadDoFit, .ignitionDoFit): FS_RF_DOFIT sets both (NA: fit only what the ledger lacks);
  ## FS_RF_DOFIT_SPREAD / FS_RF_DOFIT_IGNITION set one. E.g. spread FALSE, ignition NA: read the spread fit (the trial's own
  ## spread ledger, else the latest production fits; fireSenseUtils::readFitLedger) and refit ignition and escape, no ledger copy
  if (.phaseSetup$refit) {
    .doFitBoth <- .ev("FS_RF_DOFIT", "TRUE")
    expt$.spreadDoFit <- as.logical(.ev("FS_RF_DOFIT_SPREAD", .doFitBoth))
    expt$.ignitionDoFit <- as.logical(.ev("FS_RF_DOFIT_IGNITION", .doFitBoth))
  }
  if (nzchar(.phaseSetup$ledgerSuffix %||% "")) expt$.spreadFitFileSuffix <- .phaseSetup$ledgerSuffix
  if (!is.null(.phaseSetup$spreadLink)) expt$.spreadLink <- .phaseSetup$spreadLink
  if (!is.null(.phaseSetup$spreadCovariates)) expt$.spreadCovariates <- .phaseSetup$spreadCovariates
  if (!is.null(.phaseSetup$spreadClimateSplit)) expt$.spreadClimateSplit <- .phaseSetup$spreadClimateSplit
  if (!is.null(.phaseSetup$saveFitTables)) expt$.saveFitTables <- .phaseSetup$saveFitTables
  if (!is.null(.phaseSetup$ignitionXgb)) expt$.ignitionXgb <- .phaseSetup$ignitionXgb
  if (!is.null(.phaseSetup$ignitionYearClimate)) expt$.ignitionYearClimate <- .phaseSetup$ignitionYearClimate
  if (!is.null(.phaseSetup$ignitionSpatialField)) expt$.ignitionSpatialField <- .phaseSetup$ignitionSpatialField
  if (!is.null(.phaseSetup$ageDisturbanceSources)) expt$.ageDisturbanceSources <- .phaseSetup$ageDisturbanceSources
  if (!is.null(.phaseSetup$spreadLowerAsymptote)) expt$.spreadLowerAsymptote <- .phaseSetup$spreadLowerAsymptote
  if (!is.null(.phaseSetup$spreadRichardsNu)) expt$.spreadRichardsNu <- .phaseSetup$spreadRichardsNu
  if (!is.null(.phaseSetup$spreadWeighted)) expt$.spreadWeighted <- .phaseSetup$spreadWeighted
  if (!is.null(.phaseSetup$spreadGateRefusal)) expt$.spreadGateRefusal <- .phaseSetup$spreadGateRefusal
  if (!is.null(.phaseSetup$spreadReps)) expt$.spreadReps <- .phaseSetup$spreadReps
  if (!is.null(.phaseSetup$spreadCrpsWeights)) expt$.spreadCrpsWeights <- .phaseSetup$spreadCrpsWeights
  if (!is.null(.phaseSetup$spreadTests)) expt$.spreadTests <- .phaseSetup$spreadTests
  if (!is.null(.phaseSetup$spreadInitialPop)) expt$.spreadInitialPop <- .phaseSetup$spreadInitialPop
  if (!is.null(.phaseSetup$spreadInitialPopMethod)) expt$.spreadInitialPopMethod <- .phaseSetup$spreadInitialPopMethod
  if (!is.null(.phaseSetup$spreadSdBounds)) expt$.spreadSdBounds <- .phaseSetup$spreadSdBounds
  if (!is.null(.phaseSetup$spreadFireSdBounds)) expt$.spreadFireSdBounds <- .phaseSetup$spreadFireSdBounds
  if (!is.null(.phaseSetup$prepAreaMult)) expt$.prepAreaMult <- .phaseSetup$prepAreaMult
  if (!is.null(.phaseSetup$spreadSizeLikDf)) expt$.spreadSizeLikDf <- .phaseSetup$spreadSizeLikDf
  if (!is.null(.phaseSetup$wholeLandscape)) expt$.wholeLandscape <- as.logical(.phaseSetup$wholeLandscape)
  if (!is.null(.phaseSetup$spreadPowerLawShape)) expt$.spreadPowerLawShape <- .phaseSetup$spreadPowerLawShape
  if (!is.null(.phaseSetup[["spreadClimate"]])) expt$.spreadClimate <- .phaseSetup[["spreadClimate"]] # [[ ]]: $ partial-matched spreadClimateSplit (2026-11-21 to 11-22)
  if (!is.null(.phaseSetup$spreadPcAtP50)) expt$.spreadPcAtP50 <- .phaseSetup$spreadPcAtP50
  if (!is.null(.phaseSetup$spreadCoefSigns)) expt$.spreadCoefSigns <- .phaseSetup$spreadCoefSigns
  if (!is.null(.phaseSetup$annualAreaYearWeights)) expt$.annualAreaYearWeights <- .phaseSetup$annualAreaYearWeights
  if (!is.null(.phaseSetup$annualClimateCovariate)) expt$.annualClimateCovariate <- .phaseSetup$annualClimateCovariate
  if (!is.null(.phaseSetup$spreadClimateCurve)) expt$.spreadClimateCurve <- .phaseSetup$spreadClimateCurve
  if (!is.null(.phaseSetup$escapeYearClimate)) expt$.escapeYearClimate <- .phaseSetup$escapeYearClimate
  if (!is.null(.phaseSetup$yearClimateShape)) expt$.yearClimateShape <- .phaseSetup$yearClimateShape
  if (!is.null(.phaseSetup$yearClimateWeights)) expt$.yearClimateWeights <- .phaseSetup$yearClimateWeights
  if (!is.null(.phaseSetup$hcIgnitions)) expt$.hcIgnitions <- .phaseSetup$hcIgnitions
  if (isTRUE(.phaseSetup$hcAllSets)) expt$.hcAllSets <- TRUE
  ## FS_HC_REPLAY_SAVE=TRUE: a hindcast saves its replay files (dataPrepPredict, burn replaySave) for FS_SET=fasthc
  if (isTRUE(as.logical(.ev("FS_HC_REPLAY_SAVE", "FALSE")))) expt$.hcReplaySave <- TRUE
  ## FS_HC_YEAR_EFFECTS=fitted: a hindcast uses each fit year's fitted ignition/escape multipliers instead of a draw (fireSense_burn yearEffects)
  if (nzchar(.ev("FS_HC_YEAR_EFFECTS"))) expt$.hcYearEffects <- .ev("FS_HC_YEAR_EFFECTS")
  if (!is.null(.phaseSetup$fireCauses)) expt$.fireCauses <- .phaseSetup$fireCauses
  ## Biomass_core cohort-reduction options (#131), e.g. FS_COHORT_REMOVE_SUPPRESSED=0.01,0.75 FS_COHORT_ESTABLISHMENT_LIMIT=20,5;
  ## NRV rows only: a fit's Biomass_core keeps its cache keys (hindcasts do not run Biomass_core)
  if (identical(.set, "nrv")) {
    if (nzchar(.ev("FS_COHORT_REMOVE_SUPPRESSED"))) expt$.cohortRemoveSuppressed <- .ev("FS_COHORT_REMOVE_SUPPRESSED")
    if (nzchar(.ev("FS_COHORT_SQUASH"))) expt$.cohortSquash <- .ev("FS_COHORT_SQUASH")
    if (nzchar(.ev("FS_COHORT_ESTABLISHMENT_LIMIT"))) expt$.cohortEstablishmentLimit <- .ev("FS_COHORT_ESTABLISHMENT_LIMIT")
  }
  ## the phase and the run's diagnostics are columns, so a worker reads them as global.R's defaultDots
  if (isTRUE(.phaseSetup$score)) {expt$.score <- TRUE; expt$.hcYears <- paste(.hcYears, collapse = ",")}
  if (!is.null(.phaseSetup$nrvReport)) expt$.nrvReport <- .phaseSetup$nrvReport
  if (isTRUE(.phaseSetup$nrvReportMap)) expt$.nrvReportMap <- TRUE
  if (!is.null(.phaseSetup$nrvRegionLayer)) { expt$.nrvRegionLayer <- .phaseSetup$nrvRegionLayer; expt$.nrvRegionELFs <- .phaseSetup$nrvRegionELFs }
  expt$.phase1Only <- .phase1Only
  expt$.phase2Only <- !(.phase1Only || .phaseSetup$predict)
  .optionalColumn <- function(col, env, f = identity) if (nzchar(.ev(env))) expt[[col]] <<- f(.ev(env))
  .optionalColumn(".workerMemoryGB", "FS_WORKER_MEM_GB", as.numeric)
  .optionalColumn(".cacheChaining", "FS_NO_CACHECHAINING", function(x) !isTRUE(as.logical(x)))
  .optionalColumn(".fitQueue", "FS_FIT_QUEUE")
  .optionalColumn(".acceptUrlChange", "FS_ACCEPT_URL_CHANGE", as.logical) # one launch: accept a SCANFI-style url move (reproducible#744)
  .optionalColumn(".ledgerTesting", "FS_LEDGER_TESTING", as.logical) # experiments: the ledgers' Drive "testing" folders (production keeps the defaults)
  .optionalColumn(".deoptimWindow", "FS_DEOPTIM_WINDOW", as.integer)
  .optionalColumn(".deoptimMinGenerations", "FS_DEOPTIM_MIN_GENERATIONS", as.integer)
  ## FS_SPREAD_PROFILE_AT=<values,...>: a fit job fits nothing and profiles the ledger's spread fit (fireSense_spreadFit mode
  ## "profile"); FS_SPREAD_PROFILE_COEFS=fuel|<names,...> (unset: every covariate), FS_SPREAD_PROFILE_REPS=<n>
  .optionalColumn(".spreadProfileAt", "FS_SPREAD_PROFILE_AT")
  .optionalColumn(".spreadProfileCoefs", "FS_SPREAD_PROFILE_COEFS")
  .optionalColumn(".spreadProfileReps", "FS_SPREAD_PROFILE_REPS")
  ## NRV archive: a predict wave uploads into its own campaign folder, so it never overwrites the runs users read now
  if (identical(.set, "nrv") && isTRUE(.phaseSetup$predict) && !(nzchar(.ev("FS_ARCHIVE_DIR")) && nzchar(.ev("FS_ARCHIVE_LEDGER"))))
    stop("FS_NRV_WAVE=predict needs FS_ARCHIVE_DIR (the campaign's own Drive folder) and FS_ARCHIVE_LEDGER (its ledger file name)")
  .optionalColumn(".uploadGSdir", "FS_ARCHIVE_DIR")
  .optionalColumn(".archiveLedger", "FS_ARCHIVE_LEDGER")
  .optionalColumn(".afterQueue", "FS_AFTER_QUEUE")
  .optionalColumn(".diagFile", "FS_DIAG_FILE")
  .optionalColumn(".rprofPrefix", "FS_RPROF")
  ## FS_SET=fasthc and its score: .fastTag names the folder (hindcast<ledger>_fast<tag>); FS_FASTHC_SETS=<.rds|.csv> of spread
  ## parameter sets (fireSense_spreadPredict paramSets; the score then scores by set), FS_FASTHC_REPS the reps per set
  if (.fast || isTRUE(.phaseSetup$score)) {
    .optionalColumn(".fastTag", "FS_FASTHC_TAG")
    .optionalColumn(".paramSets", "FS_FASTHC_SETS")
    if (isTRUE(.phaseSetup$score) && nzchar(.ev("FS_FASTHC_SETS"))) expt$.scoreBySet <- TRUE
    ## a replay saves no climate: its score reads the reference hindcast's (fireSimulator_validation covariatePath)
    if (isTRUE(.phaseSetup$score) && nzchar(.ev("FS_FASTHC_FROM")))
      expt$.covariateFrom <- file.path(.basePath, "outputs", paste0("hindcast", .ev("FS_FASTHC_FROM")))
  }
  if (.fast) .optionalColumn(".repsPerSet", "FS_FASTHC_REPS", as.integer)
  .optionalColumn(".scoreSkip", "FS_SCORE_SKIP") # FS_SET=score: ELFs left out of the scoring, comma-separated
  .optionalColumn(".nrvReportModules", "FS_NRVR_MODULES") # FS_SET=nrvreport: the folder of the summary modules

  if (is.null(.phaseSetup$onlyELFs)) {
    ## every ELF, by ecozone priority
    top <- c("4", "6", "5", "9", "14", "12", "11", "15")
    expt <- expt[order(match(sub("\\..*", "", expt$.ELFind), top, nomatch = length(top) + 1)), ]
  } else {
    .missing <- setdiff(.phaseSetup$onlyELFs, expt$.ELFind)
    if (length(.missing)) warning("Not in the ELF map: ", paste(.missing, collapse = ", "))
    expt <- expt[expt$.ELFind %in% .phaseSetup$onlyELFs, , drop = FALSE]
    expt <- expt[order(match(expt$.ELFind, .phaseSetup$onlyELFs)), , drop = FALSE]
  }
  ## attribution: arms A and B are one rep, C and D every rep; one folder per arm (global.R). Rows by ELF, so an ELF's arms start together
  if (.attribSet) {
    expt <- do.call(rbind, lapply(c("A", "B", "C", "D"), function(a) {
      x <- expt[if (a %in% c("A", "B")) expt$.rep == 1L else TRUE, , drop = FALSE]; x$.attrib <- a; x}))
    expt <- expt[order(match(expt$.ELFind, .phaseSetup$onlyELFs), expt$.attrib, expt$.rep), , drop = FALSE]
  }
  if (!.phaseSetup$refit)
    message(sum(expt$.ELFind %in% .ELFsFitted), " of ", NROW(expt), " jobs' ELFs have a fit")

  if (!is.null(.phaseSetup$hindcastYears)) {
    .ny <- length(.phaseSetup$hindcastYears)
    expt <- expt[rep(seq_len(NROW(expt)), each = .ny), , drop = FALSE]
    expt$.hindcastYear <- rep(.phaseSetup$hindcastYears, times = NROW(expt) / .ny)
    ## each job replays its own ELF x year folder of the reference hindcast (its set 1: one job, 20 reps)
    if (.fast) expt$.replayFrom <- file.path(.basePath, "outputs", paste0("hindcast", .ev("FS_FASTHC_FROM")), expt$.ELFind, expt$.hindcastYear, "1")
    if (nzchar(.ev("FS_HC_JOBS")))
      expt <- expt[paste(expt$.ELFind, expt$.hindcastYear, expt$.rep, sep = "/") %in% .split(.ev("FS_HC_JOBS")), , drop = FALSE]
    if (isTRUE(as.logical(.ev("FS_HC_INTERLEAVE", "FALSE"))))
      expt <- expt[order(ave(seq_len(NROW(expt)), expt$.ELFind, FUN = seq_along), match(expt$.ELFind, unique(expt$.ELFind))), , drop = FALSE]
  }
  ## Slurm: spread fits on the job's own node, not on .cores's machines; 40 workers (FS_WORKERS; the chain's FS_FIT_WORKERS
  ## sets it per ELF) at 9 GB each (the fireSenseUtils default; FS_WORKER_MEM_GB sets it)
  if (.slurm) expt$.cores <- as.integer(.ev("FS_WORKERS", "40"))
  rownames(expt) <- NULL
  list(expt = expt, set = .set, label = .setLabel, trial = trial, phase1Only = .phase1Only, ps = .phaseSetup, ev = .ev,
       queue = .phaseSetup$queue, n_workers = .phaseSetup$n_workers,
       oneCore = identical(.set, "hindcast") || identical(.set, "score") || (identical(.set, "nrv") && .phaseSetup$predict))
}

## every queue column must be a name global.R uses (a defaultDots entry, a setupProject dot or a get0() name):
## a worker silently ignores a column the script never reads, e.g. a misspelled setting. .group, .after and
## .afterType are read by the launcher (SpaDES.project ?experimentGroups), not by global.R.
.checkColumns <- function(expt) {
  pd <- utils::getParseData(parse("global.R", keep.source = TRUE))
  .globalNames <- unique(gsub("^[\"']|[\"']$", "", pd$text[pd$token %in% c("SYMBOL", "SYMBOL_SUB", "STR_CONST")]))
  if (length(.unread <- setdiff(names(expt), c(.globalNames, ".group", ".after", ".afterType"))))
    stop("queue column(s) that global.R never reads: ", paste(.unread, collapse = ", "))
  message("Queueing ", NROW(expt), " jobs, fire years ", .fireYearStart, ":", .fireYearEnd)
}

####################
# Slurm (the GPSC): each worker is a one-node job; it takes this process's environment.
####################
## The memory per DEoptim worker of ELF `e`, for `workers` workers: its latest worker-memory record in fitMemory.rds, from any
## trial, budgeted as clusters does ((n - 1) x median + max, here divided by n), or fireSenseUtils::spreadFitWorkerMemoryGB
## without one. .fitSize() sizes the fit job from it and the chain passes it to the fit (FS_WORKER_MEM_GB): a fit's own run
## name has no record in a new trial, so it fell back to 9 GB per worker. 2026-12-14 Baseline fits asked for 298 GB from
## their records, then waited 8 h for 40 x 9 GB and stopped.
.elfWorkerGB <- function(e, workers = 40L) {
  rec <- clusters:::.fitMemoryRecent()
  mine <- rec[grepl(paste0("_", e, "_NRV_"), rec$runName, fixed = TRUE), , drop = FALSE] # fit run names end <ELF>_NRV_370_1
  clusters:::.memBudgetGB(workers, if (NROW(mine)) unlist(mine[which.max(mine$time), c("memMedianGB", "memMaxGB")])
                                   else fireSenseUtils::spreadFitWorkerMemoryGB) / workers
}
if (.slurm) {
  ## compute nodes reach the internet only through the science proxy; workers and the cluster stay direct
  if (!nzchar(Sys.getenv("https_proxy")))
    Sys.setenv(https_proxy = "http://webproxy.science.gc.ca:8888", http_proxy = "http://webproxy.science.gc.ca:8888",
               no_proxy = "localhost,127.0.0.1,science.gc.ca")
  .slurmTmp <- file.path(.basePath, "scratch", "tmp") # TMPDIR of the jobs (see .sbatchCommon)
  dir.create(.slurmTmp, recursive = TRUE, showWarnings = FALSE)
  ## the account's allocation is on gpsc8 (64 CPUs, ~486 GB per standard node); its "low" QoS allows 0 CPUs.
  ## A compute node's /tmp is a 500 MB tmpfs: R's tempdir() there (reproducible.tempPath, where downloads and
  ## postProcess land first) cut every file at ~500 MB (SCANFI landcover, crop "too few values", 2026-10-29).
  ## kill_on_invalid_dep: a job whose dependency can never be met (its fit failed) is cancelled, not left pending
  .sbatchCommon <- list(clusters = "gpsc8", account = "nrcan_forsite", partition = "standard",
                        qos = "nrcan__standard_gpsc8_allocation", nodes = 1, ntasks = 1,
                        export = paste0("ALL,TMPDIR=", .slurmTmp), kill_on_invalid_dep = "yes")
  ## a step's own options. `mem` (FS_SBATCH_MEM for one FS_SET) replaces the default memory; "" keeps it
  .sbatchStep <- function(s, mem = s$ev("FS_SBATCH_MEM"), cpus = s$ev("FS_SBATCH_CPUS")) {
    .mem <- function(default) if (nzchar(mem)) mem else default
    if (s$phase1Only) list(cpus_per_task = 1, mem = .mem("96G"), # 32G was OOM-killed (12.1_2, prepSpreadFitData); to be set from measured peaks
                           time = if (nzchar(Sys.getenv("FS_PREP_TIME"))) Sys.getenv("FS_PREP_TIME") else "1-00:00:00") # FS_PREP_TIME: a prep that rebuilds every input can exceed a day (natNow 12.3 TIMEOUT, 2026-12-02)
    else if (identical(s$set, "nrvreport") && !is.null(s$ps$nrvRegionLayer)) # a region: reads the ELF reports' csv tables
      list(cpus_per_task = 1, mem = .mem("8G"), time = "02:00:00")
    else if (identical(s$set, "nrvreport") && isTRUE(s$ps$nrvReportMap)) # the ELF map only
      list(cpus_per_task = 1, mem = .mem("64G"), time = "12:00:00") # the map plus the national burn-probability mosaics (fireSense_summary#55): 4G was OOM-killed twice at ~35 min (2026-11-27)
    else if (identical(s$set, "nrvreport")) # one ELF's 5 runs; the landscape metrics and figures use the CPUs
      list(cpus_per_task = 4, mem = .mem("24G"), time = "1-00:00:00") # 6.4: 42 min, MaxRSS 13 GB
    else if (identical(s$set, "score")) # the scoring job reads 12 ELFs at once (fireSimulator_validation nCores); ~8 GB each
      list(cpus_per_task = 12, mem = .mem("100G"), time = "2-00:00:00") # MaxRSS 80 GB scoring 40 ELFs (2026-11-20); memory grows with the ELF count
    else if (s$oneCore) # one core per ELF x year (hindcast) or ELF x set (NRV) job; FS_SBATCH_MEM until the MaxRSS of the first jobs is known
      list(cpus_per_task = 1, mem = .mem("64G"), time = if (identical(s$set, "nrv")) "7-00:00:00" else "2-00:00:00")
    else c(.fitSize(c(.split(s$ev("FS_RF_ELFS")), .split(s$ev("FS_NRV_ELFS"))), cpus = if (nzchar(cpus)) as.integer(cpus) else 42L, mem = mem,
                    workers = as.integer(s$ev("FS_WORKERS", "40"))),
           time = "7-00:00:00") # required by gpsc8, though the partition has no limit
  }
  ## A fit job's CPUs and memory. Every CPU of the partition comes with MaxMemPerCPU (gpsc8 standard: 7270 MB, also its
  ## default): asking for less buys nothing, more is charged as CPUs. So the job asks for exactly CPUs x MaxMemPerCPU, and
  ## gets more CPUs (up to the node's 64) until that covers what the fit needs; a need beyond a whole node stops the launch.
  ## Need = the main process (40 GB; 6.6.2 peaked at 36 GB, 2026-11-17) + 40 workers budgeted as clusters does
  ## ((n - 1) x median + max) from the ELF's latest worker-memory record in fitMemory.rds, from any trial (worker memory follows
  ## the ELF's data, not the trial), or fireSenseUtils::spreadFitWorkerMemoryGB each without one; or `mem` (FS_FIT_MEM,
  ## FS_SBATCH_MEM), if larger. 2026-11-17 a fit asked for 100G on 42 CPUs, prepared its data for 6 h, then waited for
  ## memory that could never come (40 x 9 GB).
  .fitSize <- function(elfs, cpus, mem = "", workers = 40L, mainGB = 40, nodeCpus = 64L) {
    workerGB <- vapply(if (length(elfs)) elfs else NA_character_, function(e) workers * .elfWorkerGB(e, workers), numeric(1))
    asked <- if (nzchar(mem)) as.numeric(sub("[GgMm]$", "", mem)) / (if (grepl("[Mm]$", mem)) 1024 else 1) else 0 # GB
    ## an explicit request wins: the estimate is for a spread fit, and a refit that reuses the spread ledger (FS_RF_DOFIT NA,
    ## ignition and escape only) needs far less (IgnitionSpatialField, 2026-11-30: 6.6.2 estimated at 484 GB)
    needGB <- if (asked > 0) asked else max(workerGB) + mainGB
    perCpuMB <- as.numeric(sub(".*MaxMemPerCPU=([0-9]+).*", "\\1", grep("MaxMemPerCPU=", value = TRUE,
      system2("scontrol", c("-M", .sbatchCommon$clusters, "show", "partition", .sbatchCommon$partition), stdout = TRUE))[1]))
    n <- max(cpus, ceiling(needGB * 1024 / perCpuMB))
    if (n > nodeCpus) stop("fit of ", paste(elfs, collapse = ", "), " needs ", round(needGB), " GB: more than a whole node (",
                           nodeCpus, " CPUs x ", perCpuMB, " MB)")
    message("fit of ", paste(elfs, collapse = ", "), ": needs ", round(needGB), " GB -> ", n, " CPUs, ", n * perCpuMB, " MB")
    list(cpus_per_task = n, mem = paste0(n * perCpuMB, "M"))
  }
  .logDir <- function(queue_path) file.path("logs", sub("\\.rds$", "", basename(queue_path)))
}

## FS_SET=chain: a whole campaign in one call (Slurm: experimentSBATCH(); elsewhere tmux panes, FS_CHAIN_WORKERS), one queue experiment_queue_chain_<FS_CHAIN_SUFFIX
## or today>.rds. For each trial (FS_TRIAL, comma-separated) x ELF (FS_RF_ELFS, or "all"), tag <trial>_<ELF><FS_CHAIN_SUFFIX>, three
## queue groups (SpaDES.project ?experimentGroups): fit_<tag> (the refit row), hc_<tag> (its ELF x year rows, after the
## fit succeeded) and score_<tag> (after every hindcast job ended, afterany). Memory per ELF: FS_FIT_MEM="6.6.2=320G,14.3=200G"
## (the fit job) and FS_FIT_WORKER_GB="6.6.2=6.1,14.3=3.5" (per DEoptim worker); "all=<value>" sets every ELF not named;
## an ELF left out takes the defaults.
## FS_FIT_CPUS="6.6.2=64" (the fit job's CPUs, default 42): the partition allows 7270 MB per CPU, so a whole node (64) for ~454G.
## FS_FIT_WORKERS="6.1.1=24" (the fit's DEoptim workers, and so its population, default 40): fewer where 40 do not fit in a node.
## FS_SCORE_MEM (unset: the .sbatchStep default, 100G): each score job. It reads 12 ELFs at once; 32G OOM-killed readers, dropping ELFs.
##   FS_SET=chain FS_TRIAL=wd03,wd04 FS_RF_ELFS=6.6.2,14.3 FS_FIT_MEM=... FS_FIT_WORKER_GB=... [FS_CHAIN_SUFFIX=_e] Rscript expt.R
## FS_DRY_RUN=TRUE writes the queue and the job scripts without submitting; delete both (queue .rds, logs/<queue>/) after.
## Without Slurm it only prints the rows per step and the pane count.
## Worker panes on this machine (no Slurm): one queue, these panes. Worker panes take the tmux session's environment,
## not this process's.
.runTmux <- function(df, n_workers, queue_path) {
  if (!nzchar(Sys.getenv("TMUX"))) stop("Run expt.R inside tmux")
  SpaDES.project::experimentTmux(
    df                  = df,
    devPackages         = .devPackages,
    global_path         = "global.R",
    n_workers           = n_workers,
    queue_path          = queue_path,
    on_error            = "continue",
    delay_before_source = 120,
    statusCalculate = quote({dd <- dir(file.path("/mnt/fast/outputs", runName), recursive = TRUE, full.names = TRUE)
                             ee <- grep(value = TRUE, pattern = "objFun.*png$", dd)
                             fi <- file.info(ee)
                             tail(fi[order(fi$mtime),], 1) |> rownames() |> dirname()}),
    folderWithIterInFilename = quote({dd <- dir(file.path("/mnt/fast/outputs", runName), recursive = TRUE, full.names = TRUE)
                                      ee <- grep(value = TRUE, pattern = "hists", dd)
                                      fi <- file.info(ee)
                                      tail(fi[order(fi$mtime),], 1) |> rownames() |> dirname()}),
    workersToMonitor = outs$params$fireSense_spreadFit$cores,
    runNameLabel = quote(colnames(q)[1]),
    ## every queue sheet, production or experiment, goes in FireSenseData/Queues
    ss_id = "https://drive.google.com/drive/folders/18YstaRWHEGWCSVJd0mMScyIIym_YhDIj"
  )
}

if (identical(Sys.getenv("FS_SET"), "chain")) {
  .trialsRun <- .split(Sys.getenv("FS_TRIAL")); .elfsRun <- .split(Sys.getenv("FS_RF_ELFS"))
  if (identical(.elfsRun, "all")) .elfsRun <- .ELFinds # FS_RF_ELFS=all: every ELF of the map that is fitted (no Arctic, prairie or zero-fire ELF)
  if (!length(.trialsRun) || !all(.trialsRun %in% names(.trials))) stop("FS_SET=chain needs FS_TRIAL=<trials in .trials, comma-separated>")
  if (!length(.elfsRun)) stop("FS_SET=chain needs FS_RF_ELFS")
  ## Most fires first (Eliot 2026-12-09): each ELF's natural ignitions over fireYears, as fireSense_ELFs counts them (a
  ## merged ELF sums its members). ELFs with no count go last, in their given order.
  .fireCounts <- fireSenseUtils::runELFs(outs, whatOut = "fireCounts")
  .elfsRun <- .elfsRun[order(-ifelse(.elfsRun %in% names(.fireCounts), .fireCounts[.elfsRun], -Inf), seq_along(.elfsRun))]
  message("Chain order, most natural ignitions first (", .fireYearStart, "-", .fireYearEnd,
          "; NA = no count): ", paste0(.elfsRun, " (", .fireCounts[.elfsRun], ")", collapse = ", "))
  ## "6.6.2=454G,all=294G": a value per ELF; "all" is the value of every ELF not named
  .perELF <- function(env) {
    kv <- strsplit(.split(Sys.getenv(env, "")), "="); v <- setNames(vapply(kv, `[`, "", 2L), vapply(kv, `[`, "", 1L))
    if ("all" %in% names(v)) {.n <- setdiff(.elfsRun, names(v)); v <- c(v[names(v) != "all"], setNames(rep(v[["all"]], length(.n)), .n))}
    v
  }
  .fitMem <- .perELF("FS_FIT_MEM"); .fitWorkerGB <- .perELF("FS_FIT_WORKER_GB"); .fitCpus <- .perELF("FS_FIT_CPUS")
  .fitWorkers <- .perELF("FS_FIT_WORKERS") # fewer DEoptim workers (and population) where 40 do not fit in a node: 6.1.1 at 454G, 2026-12-14
  .suffix <- Sys.getenv("FS_CHAIN_SUFFIX")
  .rows <- list(); .workers <- integer(); .opts <- list()
  ## FS_CHAIN_STEPS: which of prep, fit, hc, score, fasthc, fastscore, nrv, nrvreport (default prep,fit,hc,score). prep: the ELF's
  ## data preparation alone (the refit row with FS_PHASE1_ONLY=TRUE, 1 CPU), so the fit's whole node waits for it instead of
  ## holding 64 CPUs through hours of single-core preparation; the fit starts after it succeeds (FS_CHAIN_FIT_ONLY=TRUE: the fit step
  ## alone, e.g. a profile of the ledger fits, FS_SPREAD_PROFILE_AT). fasthc/fastscore need FS_CHAIN_FASTHC_FROM=<trial>: each
  ## trial's replay hindcast of that trial's hindcast (its ignitions and covariates, FS_HC_REPLAY_SAVE), after that trial's hc
  ## step of the ELF when it is in this call, and its score. nrv: the ELF's 1000-year NRV runs, reps 1-5 (FS_NRV_REPS), from the
  ## trial's ledger, after its fit (needs FS_ARCHIVE_DIR, FS_ARCHIVE_LEDGER); nrvreport: the ELF's NRV page, after its 5 runs
  ## (tag <trial><FS_CHAIN_SUFFIX>)
  .stepNames <- c("prep", "fit", "hc", "score", "fasthc", "fastscore", "nrv", "nrvreport")
  .stepsRun <- if (isTRUE(as.logical(Sys.getenv("FS_CHAIN_FIT_ONLY", "FALSE")))) "fit" else .split(Sys.getenv("FS_CHAIN_STEPS", "prep,fit,hc,score"))
  if (!all(.stepsRun %in% .stepNames)) stop("FS_CHAIN_STEPS must be among ", paste(.stepNames, collapse = ", "))
  .fastFrom <- Sys.getenv("FS_CHAIN_FASTHC_FROM")
  if (any(c("fasthc", "fastscore") %in% .stepsRun) && !.fastFrom %in% names(.trials)) stop("FS_CHAIN_STEPS fasthc needs FS_CHAIN_FASTHC_FROM=<trial>")
  for (.tr in .trialsRun) for (.e in .elfsRun) {
    .gOf <- function(tr) setNames(paste0(.stepNames, "_", tr, "_", gsub("\\.", "_", .e), .suffix), .stepNames)
    .g <- .gOf(.tr)
    .fastOver <- if (nzchar(.fastFrom)) c(FS_HC_ELFS = .e, FS_FASTHC_FROM = .trials[[.fastFrom]][["ledger"]], FS_FASTHC_TAG = .fastFrom,
                                         FS_HC_REPLAY_SAVE = "FALSE") # a replay saves no replay files
    .nW <- if (!is.na(.fitWorkers[.e])) as.integer(.fitWorkers[[.e]]) else 40L
    .fitOver <- c(FS_RF_ELFS = .e, FS_WORKERS = .nW, FS_WORKER_MEM_GB = if (!is.na(.fitWorkerGB[.e])) .fitWorkerGB[[.e]] else
                    if (.slurm) format(ceiling(.elfWorkerGB(.e, .nW) * 100) / 100))
    .steps <- list(prep = if ("prep" %in% .stepsRun) .step("refit", .tr, c(.fitOver, FS_PHASE1_ONLY = "TRUE")),
                   fit = .step("refit", .tr, .fitOver),
                   hc = .step("hindcast", .tr, c(FS_HC_ELFS = .e)),
                   score = .step("score", .tr, c(FS_HC_ELFS = .e)),
                   fasthc = if (nzchar(.fastFrom)) .step("fasthc", .tr, .fastOver),
                   fastscore = if (nzchar(.fastFrom)) .step("score", .tr, .fastOver),
                   nrv = if ("nrv" %in% .stepsRun) .step("nrv", .tr, c(FS_NRV_WAVE = "predict", FS_NRV_ELFS = .e,
                                                                       FS_NRV_LEDGER = .trials[[.tr]][["ledger"]])),
                   nrvreport = if ("nrvreport" %in% .stepsRun) .step("nrvreport", .tr, c(FS_NRVR_ELFS = .e, FS_NRVR_TAG = paste0(.tr, .suffix))))
    ## FS_PREP_MEM, FS_HC_MEM, FS_NRV_MEM: memory of each prep, hindcast and NRV job (unset: the .sbatchStep defaults, 96G, 64G, 64G).
    ## The partition gives 7270 MB per CPU, so a 1-CPU job is charged ceiling(mem / 7.1 GB) CPUs: 64G = 10, 32G = 5
    .mems <- c(prep = Sys.getenv("FS_PREP_MEM"), fit = if (!is.na(.fitMem[.e])) .fitMem[[.e]] else "", hc = Sys.getenv("FS_HC_MEM"),
               score = Sys.getenv("FS_SCORE_MEM"), fasthc = Sys.getenv("FS_HC_MEM"), fastscore = Sys.getenv("FS_SCORE_MEM"),
               nrv = Sys.getenv("FS_NRV_MEM"), nrvreport = "")
    .afters <- c(prep = "", fit = .g[["prep"]], hc = .g[["fit"]], score = .g[["hc"]],
                 fasthc = if (nzchar(.fastFrom)) .gOf(.fastFrom)[["hc"]] else "", fastscore = .g[["fasthc"]],
                 nrv = .g[["fit"]], nrvreport = .g[["nrv"]])
    for (.k in .stepsRun) {
      .x <- .steps[[.k]]$expt
      .x$.group <- .g[[.k]]
      ## a step whose predecessor is not in this call (an earlier launch ran it) starts at once
      .x$.after <- if (.afters[[.k]] %in% unlist(lapply(.trialsRun, function(tr) .gOf(tr)[.stepsRun]))) .afters[[.k]] else ""
      .x$.afterType <- c(prep = "afterok", fit = "afterok", hc = "afterok", score = "afterany", fasthc = "afterok", fastscore = "afterany",
                         nrv = "afterok", nrvreport = "afterok")[[.k]]
      .rows[[length(.rows) + 1L]] <- .x
      .workers[.g[[.k]]] <- .steps[[.k]]$n_workers
      if (.slurm) .opts[[.g[[.k]]]] <- .sbatchStep(.steps[[.k]], mem = .mems[[.k]],
                                                    cpus = if (.k == "fit" && !is.na(.fitCpus[.e])) .fitCpus[[.e]] else "")
    }
  }
  ## columns another step does not use are NA: global.R reads NA as "not set"
  .expt <- as.data.frame(data.table::rbindlist(.rows, fill = TRUE))
  .checkColumns(.expt)
  .queue <- paste0("experiment_queue_chain_", if (nzchar(.suffix)) sub("^_", "", .suffix) else format(Sys.Date(), "%Y-%m-%d"), ".rds")
  message("FS_SET=chain: queue ", .queue, ", ", length(.workers), " groups")
  if (!.slurm) {
    ## tmux: one pool of panes for every group (a pane claims a row once the groups in its .after have finished).
    ## FS_CHAIN_WORKERS panes, default one per fit plus FS_HC_WORKERS (12) for the hindcast and score rows.
    .nPanes <- as.integer(Sys.getenv("FS_CHAIN_WORKERS", sum(grepl("^fit_", .expt$.group)) + as.integer(Sys.getenv("FS_HC_WORKERS", "12"))))
    if (.dryRun) {
      print(table(sub("_.*", "", .expt$.group))); message("FS_DRY_RUN: ", nrow(.expt), " rows, ", .nPanes, " panes; nothing launched")
    } else .runTmux(.expt, .nPanes, .queue)
  } else SpaDES.project::experimentSBATCH(
    df          = .expt,
    devPackages = .devPackages, # one dev library for every group
    global_path = "global.R",
    n_workers   = .workers,
    queue_path  = .queue,
    log_dir     = .logDir(.queue),
    sbatch_opts = c(list(.sbatchCommon), .opts),
    ss_id       = NULL, # compute nodes have no internet: the local queue only
    dry_run     = .dryRun)
} else {
  .s <- .step(Sys.getenv("FS_SET"))
  message("FS_SET=", .s$label, ": queue ", .s$queue)
  expt <- .s$expt; queue_path <- .s$queue
  .checkColumns(expt)

  ####################
  # Run. Worker panes take the tmux session's environment, not this process's.
  ####################
  if (.slurm) {
    .submit <- function(df, queue_path, after) SpaDES.project::experimentSBATCH(
      df          = df,
      devPackages = .devPackages, # nothing changed since the last launch: its dev library
      global_path = "global.R",
      n_workers   = .s$n_workers,
      queue_path  = queue_path,
      log_dir     = .logDir(queue_path),
      ## FS_SBATCH_AFTER=<job ids> starts these jobs only after those succeed (a fit after its phase 1);
      ## FS_HC_AFTER_FITS=TRUE: each ELF's hindcast after its own fit job, if one is queued or running (found by its
      ## log folder; none: it starts now and stops if the ledger has no fit)
      sbatch_opts = c(.sbatchCommon, .sbatchStep(.s),
                      if (length(after)) list(dependency = paste0(if (identical(.s$set, "score")) "afterany:" else "afterok:", paste(after, collapse = ":")))),
      ss_id       = NULL, # compute nodes have no internet: the local queue only
      dry_run     = .dryRun
    )

    .after <- .split(.s$ev("FS_SBATCH_AFTER"))
    ## FS_SCORE_NOW=TRUE: score what has finished now, without waiting for the jobs still queued (rerun later for the rest)
    if (identical(.s$set, "score") && !isTRUE(as.logical(.s$ev("FS_SCORE_NOW", "FALSE")))) # every job of the hindcast being scored
      .after <- c(.after, vapply(Filter(function(j) length(j) == 3 && grepl(paste0("experiment_queue_hindcast_", .s$ev("FS_HC_TAG"), "(_|/)"), j[3]),
                                        strsplit(system2("squeue", c("-M", "gpsc8", "-u", Sys.info()[["user"]], "-h", "-o", "'%i|%T|%o'"), stdout = TRUE), "\\|")),
                                 `[`, "", 1))
    if (.s$oneCore && !identical(.s$set, "score") && isTRUE(as.logical(.s$ev("FS_HC_AFTER_FITS", "FALSE")))) {
      .jobs <- strsplit(system2("squeue", c("-M", "gpsc8", "-u", Sys.info()[["user"]], "-h", "-o", "'%i|%T|%o'"), stdout = TRUE), "\\|")
      .jobs <- Filter(function(j) length(j) == 3 && j[2] %in% c("RUNNING", "PENDING"), .jobs)
      for (.elf in unique(expt$.ELFind)) {
        ## the fit job of this ELF: queue refit_<trial>_<ELF>
        .rfQueue <- paste0(if (nzchar(.s$trial)) .s$trial else "pile[A-Za-z0-9]*", "_", gsub("\\.", "_", .elf))
        .fit <- vapply(Filter(function(j) grepl(paste0("experiment_queue_refit_", .rfQueue, "/"), j[3]), .jobs), `[`, "", 1)
        .submit(expt[expt$.ELFind == .elf, , drop = FALSE], sub("\\.rds$", paste0("_", .elf, ".rds"), queue_path), c(.after, .fit))
      }
    } else .submit(expt, queue_path, .after)
  } else {
    workers <- .runTmux(expt, .s$n_workers, queue_path)
  }
}
