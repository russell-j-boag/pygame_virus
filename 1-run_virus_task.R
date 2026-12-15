# Clear workspace
rm(list = ls())

# Source helper functions
source("0-helpers.R")

# Ask how the participant feels about machines in general (propensity to trust)
run_propensity()

# Run pre-task instructions
run_instructions()

# Run the full session: CALIBRATION (QUEST+, 400 trials), then MANUAL, SHARED,
# INDEPENDENT and COMPLEMENTARY (400 trials each) in the participant's
# counterbalanced order
run_task()

# Resume after a crash or early exit from a given block (the terminal prints the
# participant's block order). The block restarts from its first run, and the
# latest saved calibration (output/calibration_pNNN_*_PF.csv) is reloaded:
# run_task(start_block = "SHARED")

# Run a single block of the participant's session:
# run_task(block = "MANUAL")

# Short end-to-end pilot (60 calibration trials, then 8 runs of 10 per condition);
# output files are suffixed _PILOT and skipped by collate_data.R:
# run_propensity(pilot = TRUE)
# run_task(pilot = TRUE)

# Collate exports into data/ (from a terminal):
#   Rscript collate_data.R output data
