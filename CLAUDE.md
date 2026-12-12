# FireSenseTesting

## Run scripts
- Every FireSense run uses one pair: `global.R` (one job; workers source it per job) and `expt.R`
  (installs packages, builds the queue, launches tmux or Slurm workers). Both are tracked here. Do not create
  or edit other copies (`*_old.R` are retired). Until 2026-11-05 the pair was `global_draft.R` + `expt_draft.R`; on
  the GPSC those names remain as symlinks to the pair while jobs launched under them finish.
- What differs per machine (basePath, spread-fit hosts, maxWorkersPerHost, mc.cores) is in `site.R`, read from
  the current folder. Run from the project folder; never put host or folder paths into the scripts.
- `~/GitHub/FireSenseTesting_burnable` is a second project folder with its own library, modules/ and outputs;
  its `global.R`, `expt.R` and `site.R` are symlinks to the files here. A branch checkout here changes
  what its workers run.
- This folder and the GPSC copy (`/gpfs/fs7/nrcan/nrcan_forsite/elm001/firesense/FireSenseTesting`) are both clones
  of `master` and must stay identical: commit and push every change here, then `git pull` there. No side branches,
  no hand-copied files, no edits on the GPSC.
- Settings reach a job as queue columns (defaultDots), not environment variables read in `global.R`.
- `modules/*` are git submodules on both machines, each at the head of the branch its run names (`branch =` in
  `.gitmodules`). `expt.R` runs `git submodule update --init --remote` at every launch (Eliot 2026-12-10), so a module
  merge needs nothing by hand; `git pull` is for the project's own files only. Never rsync or hand-copy module files.

## RULE: modsForFireSense branches (Eliot 2026-12-11)
- A package or module that carries FireSense-only changes runs on its `modsForFireSense` branch (`expt.R` `@modsForFireSense`,
  `.gitmodules` `branch = modsForFireSense`), and that branch must contain ALL of its base (`development`) before any launch.
- `expt.R` enforces it: right after the submodule update it runs `R/updateModsForFireSense.sh --check`, which stops the launch if
  a branch in use lacks commits of its base or is missing from the script's CONFIG. Fix by merging the base in
  (`R/updateModsForFireSense.sh <repo>`, or by hand); a real code conflict goes to Eliot. Merge, never rebase.
- A new `modsForFireSense` repo goes into the script's CONFIG in the same commit that starts using it.
