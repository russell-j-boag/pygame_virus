# Clear workspace
rm(list = ls())

# Source helper functions
source("0-helpers.R")

# Run pre-task instructions
run_instructions()

# Run task (CALIBRATION + MANUAL / 95% aid / 65% aid, counterbalanced) with the
# EyeLink. MEASURE the screen width and viewing distance in the lab and set them:
run_task(eyetracker = "eyelink", screen_width_cm = 53, view_distance_cm = 60)

# # Short end-to-end pilot on a Mac without the tracker (files tagged _PILOT):
# run_task(pilot = TRUE, eyetracker = "simulated", allow_no_vsync = TRUE)

# # You can also run one block at a time by selecting a specific block
# # (main blocks reuse the participant's newest CALIBRATION delta summary):
# run_task(block = "CALIBRATION")
# run_task(block = "MANUAL")
# run_task(block = "AUTOMATION1")
# run_task(block = "AUTOMATION2")
