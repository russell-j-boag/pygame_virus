# Clear workspace
rm(list = ls())

# Source helper functions
source("0-helpers.R")

# Run pre-task instructions
run_instructions()

# Run task (CALIBRATION without eye tracking, then MANUAL / 95% aid / 65% aid,
# counterbalanced, each as two 200-trial parts with a break) with the EyeLink.
# The participant does the instructions and CALIBRATION without the chin rest
# and moves to it before the first condition, when the screen asks them to let
# the experimenter know; the experimenter presses Enter to start the camera set-up.
# Set up the chin rest 90 cm from the screen. MEASURE the screen width and the
# distance in the lab and set them here:
run_task(eyetracker = "eyelink", screen_width_cm = 53, view_distance_cm = 90)

# # Short end-to-end pilot on a Mac without the tracker (files tagged _PILOT):
# run_task(pilot = TRUE, eyetracker = "simulated", allow_no_vsync = TRUE)

# # You can also run one block at a time by selecting a specific block
# # (main blocks reuse the participant's newest CALIBRATION delta summary):
# run_task(block = "CALIBRATION")
# run_task(block = "MANUAL")                 # both parts, with the break
# run_task(block = "AUTOMATION1")
# run_task(block = "AUTOMATION2")
# run_task(block = "AUTOMATION1", part = 2)  # one part only (e.g. resume after a hard quit in part 2)
