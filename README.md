# pygame_virus — eye-tracking version (Semester 1 2027)

Virus detection task (random-dot classification, after Bartlett & McCarley) in
Pygame, with **EyeLink eye tracking** throughout. Participants judge whether a
sample of 3222 moving black and white dots has more BLACK (V-BLACK, one key) or
more WHITE (V-WHITE, the other key), alone or with an automated decision aid of
95% or 65% accuracy: the original `pygame_virus` manual / 95% aid / 65% aid
design, in shorter blocks. It runs in parallel with the ATC eye-tracking task
(`pygame_eye_tracking`) and shares its eye-tracker interface, timing rule and
data chain. The display is greyscale so that pupil size can be used as a measure
of effort, and every trial records how bright its sample actually was.

## Design

| Block | Trials | Aid |
|---|---|---|
| `CALIBRATION` | 300 | none (staircase to 80% accuracy; participants see it as "Manual block") |
| `MANUAL` | 200 | none (aid banner masked `#####`) |
| `AUTOMATION1` | 200 | 95% accurate |
| `AUTOMATION2` | 200 | 65% accurate |

- `CALIBRATION` always comes first. Its staircase summary (mean and SD of the
  realised dot imbalance over the last 150 trials after a 50-trial burn-in)
  sets the difficulty of the three main blocks.
- The main blocks follow the original allocation as a 12-row
  `COUNTERBALANCE_TABLE`: participant 1 gets MANUAL, AUTOMATION1, AUTOMATION2,
  cycling through the 6 orders; the keys flip every 6 participants (7–12 use
  J = V-BLACK). Participant `p` uses row `((p - 1) % 12) + 1`.
- **Exact-count schedules** (`build_block_schedule`): half V-BLACK and half
  V-WHITE samples per block; aid errors exact within each sample class
  (AUTOMATION1 5 + 5 wrong, AUTOMATION2 35 + 35), then shuffled.
- The dish keeps its original position but is about 5% smaller (radius 246
  base px instead of 260) so every gaze region gets the full 1° padding (see
  below); the dot count is scaled with its area to keep the original density
  (3600 × (246/260)² = 3222.6, rounded to the nearest even number, 3222, so a
  50/50 sample exists and the hardest sample, `DELTA_MIN` = 1/3222, differs by
  two dots).
- The original 10 s response deadline and block instructions; the aid shows
  its label only (transparency fixed at "none"), at sample onset.
- Post-block sliders after every block (own accuracy; also the aid's accuracy
  after aided blocks) and the trust questionnaire after each aided block.
- `--pilot` (`run_task(pilot = TRUE)`): 40 calibration trials (burn-in 10,
  summary over 20) and 20 per main block; files and rows carry `_PILOT`.

## Pupil-ready display

- **Greyscale only**: task grey 128 background, dark grey (20) text and
  elements, the dots black and white on the grey dish. The aid label is one
  grey for BLACK, WHITE and `#####`, so it has to be read (fixated).
- **Brightness disc**: the fixation, feedback, "press any key" and
  eye-tracker screens draw a plain disc in place of the dish, in the grey whose
  luminance equals the mean of 50/50 dish renders (calibrated at launch for the
  window size: grey 148 at 1920×1080). Every between-sample frame stays within
  ±2% of the mean trial-frame luminance (`tests/test_eye_tracking_display.py`;
  observed −1.3% to +0.7% at 1920×1080).
- **Per-trial luminance**: the sample's own luminance is measured exactly
  (pixel masks over the dish, during trial preparation) and logged:
  `stim_mean_lum`, `stim_lum_diff_pct` (dish vs the 50/50 reference),
  `screen_lum_diff_pct` (whole frame), `lum_ref_5050`, `brightness_disc_grey`.
  V-BLACK samples are darker and V-WHITE lighter than the reference: about
  ±3% of dish luminance at the calibrated difficulty (±0.9% of the frame), up
  to ±24% at the easiest allowed sample. Use `stim_lum_diff_pct` as a covariate
  in pupil analyses.

## Eye tracking (`python/eyetracker.py`)

- `--eyetracker eyelink` (default; fails loudly if the Host PC cannot be
  reached), `dummy` (pylink's dummy mode), `simulated` (no pylink; Mac pilots and
  tests; writes a synthetic `.asc` per block) or `none`.
- Each launch: connect, camera set-up + calibration (HV9) + validation before
  its first block (target area widened vertically so the target rows reach the centre
  of every AOI while staying at least 1° inside the screen edge: `calibration_area_proportion` / `validation_area_proportion`
  0.88 × 0.92 at 1920×1080, 53 cm / 60 cm, logged per block), then before each later block an experimenter screen
  (C = recalibrate, Enter = continue) and a drift check at the dish centre.
  Calibration graphics are drawn on the task grey with the brightness disc.
  One EDF per block (Host PC name: block letter + launch time in base 36),
  transferred at the end of the block to `output/results_..._bNN_<BLOCK>.edf`.
  A hard quit (Option/Alt+Q) mid-block still stops recording and transfers that
  block's partial EDF.
- Per trial (one recording): `TRIALID`, recording starts 100 ms before the
  fixation cross, `FIXATION_ONSET`, `STIM_ONSET` at the first response-eligible
  flip (`"<offset_ms> STIM_ONSET"`), `RESPONSE` / `TIMEOUT` with their own
  offsets, `FEEDBACK_ONSET`, `FEEDBACK_END` (feedback is self-paced),
  `!V IAREA` (rectangles, and an ELLIPSE for the dish), `!V TRIAL_VAR`s (block,
  condition, reliability, aid label and correctness, response, RT, luminance,
  exact AOIs), `TRIAL_RESULT`; recording stops after feedback. A GetSecs ↔
  tracker-time pair per trial gives `et_onset_tracker_ms`.
- **No blocking tracker call inside a response window** (enforced: it raises);
  `STIM_ONSET` is the only message sent between onset and response, and its send
  time is logged (`et_msg_max_send_ms`). RT is unchanged (native key timestamp −
  onset).
- **Areas of interest** (static): `AID` (the aid banner, at its widest label),
  `STIM` (the sample dish, a circle), `TIMER` (countdown), `PROGRESS`
  (progress bar + "Samples left"), and `RESP_D` / `RESP_J` (the response-label
  columns: D's on the left, J's on the right, at the bottom of the screen under
  the dish). Each is padded by 1° of visual angle (px/deg from
  `--screen-width-cm` / `--view-distance-cm` and the window width), or, where
  that is smaller, by the largest pad that keeps it at least 1 px from each
  neighbour padded alike (exact shapes: a padded rectangle keeps square corners),
  so the padded AOIs never overlap. The layout is set for the placeholder
  geometry (53 cm wide at 60 cm): at 1920×1080 the dish is 2.1° below the aid
  banner and each label 2.5° from the dish (2.06° and 2.4° at 1280×720), so
  every AOI keeps the full 1°. Padded boxes at the screen edge run past it (logged unclipped). Every
  trial row logs the padded boxes and pads (`aoi_<name>_{x,y,w,h,pad}`);
  `--show-aois` outlines them (development only).

## Running

```r
source("0-helpers.R")
run_instructions()                        # instruction slides (incl. the eye-tracking slide)
run_task(screen_width_cm = 53, view_distance_cm = 60)    # full session with the EyeLink
run_task(pilot = TRUE, eyetracker = "simulated", allow_no_vsync = TRUE)   # Mac pilot
run_task(block = "AUTOMATION1")           # one block (uses the latest saved calibration)
```

Run `0-setup_pygame.R` once to create `r-pygame` (it also installs
`psychtoolbox==3.0.22.2` and `sr-research-pylink==2.2.596.0`). **Measure the
screen width and viewing distance** in the lab: the defaults are placeholders
(see `BEFORE_DATA_COLLECTION.md`).

**Resuming after a hard quit.** Option/Alt+Q ends the launch; the block in
progress is not exported (its partial EDF is kept). Run that block and each
remaining block with `run_task(block = ...)`, in the participant's order: every
launch writes its own complete files, and `collate_data.R` merges the launches
(each block must appear once per participant).

## Outputs (`output/`)

Per block: `results_pNNN_<timestamp>_bNN_<BLOCK>.csv` (trials), the EDF (or
simulated `.asc`) and the post-block files; after CALIBRATION
`delta_pNNN_<timestamp>_b01_CALIBRATION.csv` (staircase summary). Per launch:
the `_b00_ALL` files (trials, sliders, questionnaire), `..._EYETRACKING.csv`
(one row per block started: EDF names and transfer status, calibration /
validation and drift-check results, tracker settings, trials recorded,
`blocking_calls_in_window`) and `..._DISPLAY_CHECK.csv`.

Trial columns added for this version: the luminance columns above,
`fixation_onset_s`, `feedback_onset_s`, `et_mode`, `edf_file`, `et_trialid`,
`et_clock_getsecs_s`, `et_clock_tracker_ms`, `et_clock_gap_ms`,
`et_onset_tracker_ms`, `et_msg_max_send_ms`, `et_n_msgs_in_window`, the screen
geometry (`screen_width_px/height_px`, `screen_width_cm`, `view_distance_cm`,
`px_per_deg`, `aoi_pad_deg`) and the AOI columns.

```sh
Rscript collate_data.R [input_dir] [output_dir] [--include-pilot]
Rscript tests/validate_collated_data.R data            # data contract (exit 1 on failure)
python analysis/prepare_dmc_trials.py --data data      # frozen DMC2 snapshot
Rscript analysis/check_dmc_input.R <snapshot dir>      # DMC-side input checks
Rscript analysis/check_linear_models.R data            # RT200/timeout rules + base-R model fit check
python analysis/gaze_measures.py --data data --asc-dir output   # per-trial gaze and pupil measures
```

`collate_data.R` keeps the original output names: `data_virus_all.csv` (every
column, values copied as text), `data_virus.csv` (analysis subset),
`data_virus_postblock_all.csv`, `data_virus_sliders_all.csv`, plus
`data_virus_calibration.csv`, `data_virus_display_checks.csv`,
`data_virus_tracker_blocks.csv`, `input_manifest.csv` and
`source_checksums.csv`. Real data must have `et_mode == eyelink` on every row and
a transferred EDF for every block (`--expect-pilot` / `--allow-no-eyetracker`
relax this for pilots and simulations).

`gaze_measures.py` reads ASC files: convert each EDF on the lab PC with
`edf2asc -y <file>.edf` (EyeLink Developers Kit or Data Viewer). Measures per
response window: first fixation latency to the aid, dwell on AID / STIM / TIMER /
PROGRESS / RESP_D / RESP_J (ms and proportions), dwell on the label of the key
pressed vs the other label, aid ↔ sample transitions, blinks, and mean pupil
area baseline-corrected to the last 200 ms of the fixation cross, with the
trial's `stim_lum_diff_pct` alongside.

## Response timing

**Validation checklist for each collection PC (display, keyboard, eye tracker):
[TIMING_VALIDATION.md](TIMING_VALIDATION.md).**

The display is a single vsync-locked fullscreen (`SCALED`) window, verified at
launch on the PTB clock (`--allow-no-vsync` is for development only). The
response timing contract is unchanged from `pygame_virus`:
`rt_timing_version = ptb_queue_flip_v1` (`psychtoolbox==3.0.22.2`). RT is the
native key-down timestamp minus the post-flip onset timestamp; the first
eligible D/J press is final, pre-onset presses and held keys are ignored, and
the window accepts `onset <= key_time < onset + 10 s`, including keys read after
the deadline. Timeouts have missing RT.

```sh
PYTHON_BIN=~/Library/r-miniconda-arm64/envs/r-pygame/bin/python
SDL_VIDEODRIVER=dummy "$PYTHON_BIN" -m unittest discover -s tests -v
"$PYTHON_BIN" python/check_display_timing.py
"$PYTHON_BIN" python/check_response_timing.py
```

The tests cover schedules, counterbalancing, the staircase, AOI geometry,
luminance, the eye-tracker interface (pylink dummy-mode tests run only where
pylink is installed), gaze measures on synthetic ASC files, and pilot-size
simulated sessions through the whole chain, including a hard quit and resumed
launches. `python tests/simulate_sessions.py` runs three full-length simulated
participants (simulated tracker with clock offset and drift) and checks every
RT against ground truth, every tracker message's time (within 1 ms), the
no-blocking-call rule, and the whole analysis chain.

## Provenance

Branch `eye_tracking` of `pygame_virus`, started from `main` (`e0aabbf`). The
Semester 1 2026 source archive, participant audit, analyses and validation
records stay on `main`. The vsync display, pilot mode and strict collation
follow `pygame_complementarity` (`533fb1e`); the eye-tracker interface,
calibration graphics, AOI rules, validator and analysis scripts follow the ATC
eye-tracking task `pygame_eye_tracking` (`31bf263`).

## Author
Russell J. Boag
