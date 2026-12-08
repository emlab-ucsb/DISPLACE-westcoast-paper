# DISPLACE-westcoast-paper

Manuscript and code for *Small projected economic impacts of planned offshore
wind development on a U.S. West Coast groundfish fishery*. The paper uses the
DISPLACE agent-based model to simulate how the Humboldt and Morro Bay offshore
wind lease areas affect the U.S. West Coast DTS (Dover sole, thornyheads,
sablefish) fishery. `main.tex` is the manuscript and `si.tex` the
supplementary material (text in `si_content.tex`), both compiled on Overleaf;
they share `preamble.tex`, and `combined.tex` builds the two as one PDF. A
`targets` pipeline (`targets_R/_targets_02_paper.R`, functions in `r/`)
regenerates every figure (`figures/`) and table (`tables/`) from the DISPLACE
outputs. Those outputs are produced by the analysis repository,
DISPLACE-westcoast-analysis. Run it with `Rscript targets_R/runners/run_paper.R`
(R 4.6.1, packages in `renv.lock`). Confidential inputs and code are not included.
