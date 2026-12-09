## Replays one queue row up to where phase 1 stops (.phase1Only, global.R), as its worker would, so R/copyList.R can
## record (under strace) every file the row opens. Run it through R/copyList.R, not alone.
## Usage: Rscript R/offlineReplay.R <queue .rds> <ELF>
a <- commandArgs(TRUE)
stopifnot(length(a) == 2L)
.row <- as.data.frame(readRDS(a[1]))
.row <- .row[.row$.ELFind == a[2], startsWith(names(.row), "."), drop = FALSE]
if (NROW(.row) != 1L) stop(a[1], " has ", NROW(.row), " rows for ELF ", a[2], "; need exactly 1")
## the libraries a worker runs on: the current dev library, then the stable one (expt.R; the stable SpaDES.project
## predates currentDevLibrary(), so the dev library goes first before it is called)
.stableLib <- .libPaths()[1]
.libPaths(c(readLines(file.path(paste0(.stableLib, "_dev"), "current"), n = 1L), .libPaths()))
.lib <- SpaDES.project::currentDevLibrary(stable = .stableLib)
.libPaths(.lib)
options(spades.packagePath = .lib, SpaDES.project.updateRprofile = FALSE)
list2env(as.list(.row), globalenv())       # the queue columns, as a worker sets them
.phase1Only <- TRUE; .phase2Only <- FALSE  # build every input and cache, then stop before the fit
Sys.setenv(SPADES_USE_REQUIRE = "false")   # workers never install
options(spades.useRequire = FALSE,
        reproducible.gdriveAuthRetries = 0) # offline, each Drive call would otherwise retry ~42 s first
source("global.R")
