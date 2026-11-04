# Entry point: runs pipeline 02 (the paper's figures and tables) through its
# runner, which on sequoia submits itself as a SLURM job and on any other
# machine runs here, with the parallel workers of r/machine.R. From the repo
# root:
#   source("run.r")   or   Rscript targets_R/runners/run_paper.R

source(file.path("targets_R", "runners", "run_paper.R"))
