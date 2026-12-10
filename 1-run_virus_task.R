# Clear workspace
rm(list = ls())

# Source helper functions
source("0-helpers.R")

# Run pre-task instructions
run_instructions()

# Run the full session:
#   CALIBRATION (QUEST+, ~420 trials) -> MANUAL_PRE (100) -> RUN01-RUN12 (100 each) -> MANUAL_POST (100)
run_task()

# Resume after a crash or early exit from a given block. The participant's
# latest saved calibration (output/calibration_pNNN_*_PF.csv) is reloaded:
# run_task(start_block = "RUN05")

# Run a single block of the participant's session:
# run_task(block = "MANUAL_POST")

# Short end-to-end pilot (60 calibration trials, 20-trial manual blocks,
# 10-trial runs); output files are suffixed _PILOT and skipped by collate_data.R:
# run_task(pilot = TRUE)

# Collate exports into data/ (from a terminal):
#   Rscript collate_data.R output data
