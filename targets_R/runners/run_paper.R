# Runs pipeline 02 (targets_R/_targets_02_paper.R): the figures and tables of
# the paper. The same command on every machine, from the repo root:
#   Rscript targets_R/runners/run_paper.R          (terminal)
#   source("targets_R/runners/run_paper.R")        (R console)
# On a machine with SLURM (sequoia) it submits itself as one job with the
# resources of r/machine.R (machine_profile$paper_slurm) and returns; inside
# that job, and on any other machine, it runs tar_make() with the workers of
# r/machine.R. Targets that are up to date are skipped. As the runners of the
# analysis repo (targets_R/runners/).
# Store: _targets/02_paper. Log and per-target times: _targets/02_paper_logs/.

source(file.path("r", "config.R")) # paths, machine, machine_profile, submit_to_slurm()
log_dir <- file.path("_targets", "02_paper_logs")

if (!submit_to_slurm(
  "targets_R/runners/run_paper.R", machine_profile$paper_slurm,
  job_name = "paper_02", log_dir = log_dir
)) {
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  library(targets)
  # Restored at the end, so an R console keeps its own setting
  old_project <- Sys.getenv("TAR_PROJECT", unset = NA)
  Sys.setenv(TAR_PROJECT = "02_paper")
  cat(
    "Start:", format(Sys.time()), "| machine:", machine, "| host:", Sys.info()[["nodename"]],
    "| workers:", machine_profile$workers, "\n"
  )
  res <- tryCatch(
    tar_make(callr_function = NULL, reporter = "timestamp"),
    error = function(e) e
  )
  m <- tar_meta(fields = c(seconds, bytes, warnings, error), targets_only = TRUE)
  m$warnings <- as.character(m$warnings)
  m$error <- as.character(m$error)
  utils::write.csv(m[order(-m$seconds), ], file.path(log_dir, "target_times.csv"), row.names = FALSE)
  cat("End:", format(Sys.time()), "\n")
  err <- m[!is.na(m$error), c("name", "error")]
  cat("Targets with errors:", nrow(err), "\n")
  if (nrow(err)) print(as.data.frame(err), right = FALSE)
  if (is.na(old_project)) Sys.unsetenv("TAR_PROJECT") else Sys.setenv(TAR_PROJECT = old_project)
  if (inherits(res, "error")) {
    cat("tar_make FAILED:", conditionMessage(res), "\n")
    if (!interactive()) quit(save = "no", status = 1)
  }
}
