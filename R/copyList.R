## The files one ELF needs on a machine without internet (e.g. a cluster whose compute nodes cannot reach it): replays
## the ELF's queue row up to the end of phase 1 (R/offlineReplay.R) under strace (reproducible::filesUsedTrace()) and
## lists what it opened under the folders that are copied. Copy those files, then the run there finds every input and
## cache it needs.
##
## 1. Run the ELF's phase 1 here, online (expt.R), so every input is downloaded and every cache built.
## 2. Start a tmux server with no network (needs sudo; a separate server, -L offline, or the shell joins the existing
##    one, which has network):
##      sudo ip netns add offline && sudo ip netns exec offline ip link set lo up
##      sudo ip netns exec offline sudo -u $USER tmux -L offline new -s offline
## 3. In it, from the project folder: Rscript R/copyList.R <queue .rds> <ELF> <output folder>
## 4. rsync --files-from=<output folder>/copyList_<ELF>_basePath.txt <basePath>/ <remote basePath>/ ; same with
##    _project.txt from the project folder.
## Writes copyList_<ELF>.rds (path, folder, size), copyList_<ELF>_basePath.txt (relative to site.R's basePath) and
## copyList_<ELF>_project.txt (relative to the project folder).
a <- commandArgs(TRUE)
stopifnot(length(a) == 3L)
queue <- normalizePath(a[1], mustWork = TRUE); elf <- a[2]; out <- a[3]
if (!inherits(try(suppressWarnings(readLines("https://github.com", n = 1L)), silent = TRUE), "try-error"))
  stop("this machine reaches the internet, so the list would miss what an offline run downloads; run it in the ",
       "offline tmux server (see the top of R/copyList.R)")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
.basePath <- normalizePath(source("site.R")$value$basePath)
proj <- normalizePath(".")
mntFast <- path.expand("~/mntFast") # older cache entries name basePath files through this link
f <- withCallingHandlers( # a replay that failed opened only part of what the run needs: no list
  reproducible::filesUsedTrace(script = "R/offlineReplay.R", args = c(queue, elf),
    folders = c(file.path(.basePath, c("inputs", "data", "cache", "outputs", "scratch")),
                if (dir.exists(mntFast)) mntFast, proj)),
  warning = function(w) if (grepl("exited with status", conditionMessage(w)))
    stop("the replay failed (its error is above), so no list is written: ", conditionMessage(w), call. = FALSE))
cat(elf, ":", nrow(f), "files,", round(sum(f$size, na.rm = TRUE) / 1e9, 2), "GB\n")
saveRDS(f, file.path(out, paste0("copyList_", elf, ".rds")))
inProj <- startsWith(f$path, paste0(proj, "/"))
writeLines(sort(sub(paste0(proj, "/"), "", f$path[inProj], fixed = TRUE)),
           file.path(out, paste0("copyList_", elf, "_project.txt")))
rel <- f$path[!inProj]
rel <- ifelse(startsWith(rel, paste0(.basePath, "/")), substring(rel, nchar(.basePath) + 2L),
              substring(rel, nchar(mntFast) + 2L))
writeLines(sort(unique(as.character(rel))),file.path(out, paste0("copyList_", elf, "_basePath.txt")))
