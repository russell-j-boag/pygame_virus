# Before real data collection: values to confirm

Confirm these lab values before running real participants. Until then the task uses
placeholders.

## Screen geometry (sets the visual-angle calculations)

These set the pixels-per-degree conversion. That conversion sizes the 1° padding around each
gaze region (aid banner, sample dish, timer, progress bar, the two response labels) and the
minimum spacing between regions.

| Value | Placeholder | Lab value |
|---|---|---|
| Physical width of the visible screen area (cm) | 53.0 | |
| Viewing distance, eye to screen (cm) | 60 | |

- Measure the visible image area, not the outer bezel.
- Measure the viewing distance with the chin rest in its data-collection position.
- The layout is set for the placeholders (53 cm at 60 cm): at 1920×1080 and 1280×720 every
  region keeps the full 1° padding (aid banner to dish 2.1°; each response label 2.5° from the
  dish at 1920×1080). A smaller screen or a longer distance (more pixels per degree) shrinks
  the aid-banner, dish and label padding, never below what keeps the regions apart: e.g. 53 cm
  at 70 cm gives the aid banner and dish 0.89° and the labels 0.92°, 47.6 cm at 80 cm 0.70° and
  0.72°. The validator prints the pads.

## EyeLink set-up

| Value | Lab value |
|---|---|
| EyeLink model | EyeLink 1000 (two units, one per testing station) |
| Mount (desktop, tower, remote) | |
| Sample rate (Hz) | |
| Eye recorded (left, right or binocular) | |

- The task's tracker commands are standard EyeLink 1000 commands (Host software 4.x), and
  pylink 2.2 supports the 1000, so no code change is needed for the model.
- On an EyeLink 1000, 1000 Hz is available for one eye. Binocular recording at 1000 Hz needs
  the 2000 Hz camera upgrade; without it binocular runs at up to 500 Hz. The remote option
  also runs at up to 500 Hz.
- Instruction slide 2 (the first of the two EYE TRACKING slides) says the camera is "below the display". That is right for the desktop
  mount; change the wording if a station uses the tower mount.
- Validation recommendation (logged, not enforced): average error < 0.5°, maximum < 1.0°.
- **Calibration area:** the task widens the target area vertically so the target rows reach the
  centre of every gaze region, from the aid banner at the top to the response labels at the
  bottom, but keeps the rows at least 1° inside the screen edge (targets at the very edge are
  where a desktop mount loses the eye): `calibration_area_proportion` and
  `validation_area_proportion` = 0.88 × 0.92 at 1920×1080 with the 53 cm / 60 cm placeholders
  (EyeLink default 0.88 × 0.83), so the top and bottom rows sit about 43 px (1.1°) from the
  screen edges, and the top of the aid banner and the bottom of the response labels are within
  about 0.8° of a target row. **Check on each mount that the tracker holds the pupil and the
  corneal reflection at the bottom-row targets** (and the top ones): look at the camera image
  and the validation result for those points. If it cannot, tell the developer before data
  collection; the area is logged per block in `_EYETRACKING.csv`.

## Two stations

Two participants are tested at the same time, one per station (each station has its own
Display PC, Host PC and EyeLink 1000). Both stations must run the same settings, or the
station becomes a confound.

| Value | Station A | Station B |
|---|---|---|
| Screen width, visible area (cm) | | |
| Viewing distance (cm) | | |
| Mount | | |
| Sample rate (Hz) | | |
| Eye recorded | | |
| Monitor brightness and contrast settings | | |
| Host PC address (default 100.1.1.1) | | |

- **Station log:** the task does not record the station (both trackers report the same
  address and version). The experimenter logs participant number and station for every
  session.
- **Participant numbers:** the number sets the block order and keys (a 12-participant cycle),
  so avoid a fixed odd/even split between stations: odd numbers only ever get orders 1, 3
  and 5.
- **Host PC addresses:** each Display PC talks to its own Host PC at 100.1.1.1. That only works
  if each pair has its own direct cable. If Host PCs share a network, give one another
  address and pass it with `run_task(eyelink_ip = ...)`.
- **Monitor and room light:** pupil size follows luminance. Fix the monitor's brightness and
  contrast (and turn off any automatic brightness or night mode) and keep the room lighting
  the same at every station and steady through each session. The task's own frames are
  matched in luminance; the room is not.
- **Timing and tracker pilots:** run `TIMING_VALIDATION.md` on every Display PC, including the
  eye-tracker steps with each station's own tracker.

## Where these go

- Pass the screen values to `run_task(screen_width_cm = ..., view_distance_cm = ...)`
  (`--screen-width-cm` / `--view-distance-cm`). Every trial row records the values used
  (`screen_width_cm`, `view_distance_cm`, `px_per_deg`).
- The tracker settings are constants in `python/eyetracker.py` (`SAMPLE_RATE_HZ` 1000,
  `CALIBRATION_TYPE` HV9, pupil area); the eye is chosen on the Host PC. Change them there once
  the model is known. Each block's values are recorded in the per-launch `_EYETRACKING.csv`.
- The brightness disc grey is calibrated automatically for the window size at every launch
  (logged as `brightness_disc_grey`); there is nothing to set.
