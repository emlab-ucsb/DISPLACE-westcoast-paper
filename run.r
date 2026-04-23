# Entry point for the paper reproducibility pipeline.
#
# The repo has two targets projects:
#
#   01_data_export  -- extracts inputs from the private analysis project
#                      and writes them to data/. Requires access to the
#                      emlab private storage and to the
#                      DISPLACE-california-analysis targets stores.
#                      Readers of the published repo cannot run this.
#
#   02_paper        -- reads everything from data/ and produces figures/
#                      and tables/. This is the pipeline intended for
#                      external reproduction.
#
# Uncomment pipeline 01 only if you have access to the source project.

# Sys.setenv(TAR_PROJECT = "01_data_export")
# targets::tar_make()

Sys.setenv(TAR_PROJECT = "02_paper")
targets::tar_make()
