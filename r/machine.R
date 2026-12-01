# The machine pipeline 02 runs on, and how it runs there (parallel workers,
# SLURM), as in the analysis repo (DISPLACE-westcoast-analysis, r/machine.R).
# Detected automatically; DISPLACE_MACHINE overrides it ("sequoia", "mac" or
# "local"). Nothing here enters a target's command or value, so the targets
# store stays valid whichever machine runs it; paths are in r/config.R (the
# "shared" link). Loaded by r/config.R.

detect_machine <- function() {
  forced <- Sys.getenv("DISPLACE_MACHINE")
  if (nzchar(forced)) {
    stopifnot(forced %in% c("sequoia", "mac", "local"))
    return(forced)
  }
  node <- Sys.info()[["nodename"]]
  if (grepl("^sequoia", node) || nzchar(Sys.getenv("SLURM_CLUSTER_NAME"))) {
    "sequoia"
  } else if (identical(Sys.info()[["sysname"]], "Darwin")) {
    "mac"
  } else {
    "local"
  }
}

machine <- detect_machine()

# How each machine runs pipeline 02. sequoia: one SLURM job on the emlab_nodes
# partition (never grit_nodes), targets run in parallel inside it; elsewhere:
# local worker processes. workers: targets run at the same time, each in its
# own R process (crew); paper_slurm: the job the runner submits on the cluster
# (NULL: run here). Memory: a vmslike file is about 12 GB once read and some
# targets read two, so a worker can take about 30 GB; the Mac runs one target
# at a time.
machine_profile <- list(
  sequoia = list(
    slurm_partition = "emlab_nodes",
    workers = 6L,
    paper_slurm = list(cpus = 8L, mem = "256G", time = "12:00:00")
  ),
  mac = list(
    slurm_partition = NA_character_,
    workers = 1L,
    paper_slurm = NULL
  ),
  local = list(
    slurm_partition = NA_character_,
    workers = max(1L, parallel::detectCores() - 1L),
    paper_slurm = NULL
  )
)[[machine]]

# PAPER_WORKERS overrides the number of workers (e.g. to run one at a time)
if (nzchar(Sys.getenv("PAPER_WORKERS"))) {
  machine_profile$workers <- as.integer(Sys.getenv("PAPER_WORKERS"))
}

# Used by the runner (targets_R/runners/run_paper.R): on a machine with SLURM
# (resources not NULL), submits `script` (path from the repo root) as a job
# with those resources (cpus, mem, time) and returns TRUE; returns FALSE when
# the runner should run here: no SLURM on this machine, or already inside the
# job it submitted (marked with DISPLACE_RUNNER_JOB=1, not SLURM_JOB_ID: a
# session can itself sit inside a SLURM allocation).
submit_to_slurm <- function(script, resources, job_name, log_dir) {
  if (is.null(resources) || identical(Sys.getenv("DISPLACE_RUNNER_JOB"), "1")) {
    return(FALSE)
  }
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  out <- system2("sbatch", c(
    paste0("--job-name=", job_name), paste0("--partition=", machine_profile$slurm_partition),
    "--nodes=1", "--ntasks=1", paste0("--cpus-per-task=", resources$cpus),
    paste0("--mem=", resources$mem), paste0("--time=", resources$time),
    paste0("--chdir=", getwd()), paste0("--output=", file.path(log_dir, "slurm_%j.out")),
    # GRIT rule: no temp files in /tmp (it takes nodes down) and hpc-scratch is
    # full, so R's tempdir() (read from TMPDIR) is a per-job folder in home,
    # removed when the job ends
    "--wrap", shQuote(paste(
      "export TMPDIR=$HOME/tmp/slurm/$SLURM_JOB_ID; mkdir -p \"$TMPDIR\";",
      "trap 'rm -rf \"$TMPDIR\"' EXIT;",
      ". ~/opt/R/4.6.1/env.sh; DISPLACE_RUNNER_JOB=1 Rscript", script
    ))
  ), stdout = TRUE)
  cat(out, sep = "\n")
  cat("Submitted on", machine, "with", resources$cpus, "CPUs and", resources$mem, "; log in", log_dir, "\n")
  TRUE
}
