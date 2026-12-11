# Before real data collection: values to confirm

Confirm these lab values before running real participants. Until then the task uses
placeholders.

## Screen geometry (sets the visual-angle calculations)

These set the pixels-per-degree conversion. That conversion sizes the 1° padding around each
gaze region (aid banner, sample dish, timer, progress bar) and the minimum spacing between
regions.

| Value | Placeholder | Lab value |
|---|---|---|
| Physical width of the visible screen area (cm) | 53.0 | |
| Viewing distance, eye to screen (cm) | 60 | |

- Measure the visible image area, not the outer bezel.
- Measure the viewing distance with the chin rest in its data-collection position.
- The aid banner sits close above the dish: on a 16:9 screen the gap is about 1.5°, so the
  AID and STIM regions are padded by about 0.75° instead of 1° (they can never overlap). If
  1° matters for the analysis, the dish can be moved down (`DISH_CENTER_DY_BASE`); decide
  before data collection, because it changes the display.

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
- Instruction slide 2 says the camera is "below the display". That is right for the desktop
  mount; change the wording if a station uses the tower mount.
- Validation recommendation (logged, not enforced): average error < 0.5°, maximum < 1.0°.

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
