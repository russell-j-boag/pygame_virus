# Project Notes

- Use the `r-pygame` conda environment for Pygame checks and task runs (`~/Library/r-miniconda-arm64/envs/r-pygame/bin/python` on the reference Mac). The default `python3` may not have `pygame` installed.
- Run the tests with `"$PYTHON_BIN" -m unittest discover -s tests -v`. Headless renders need `SDL_VIDEODRIVER=dummy`.

# Current Task Design

- The session runs one unaided `CALIBRATION` block (300 trials, staircase to 80% accuracy), then the original `pygame_virus` main blocks with 200 trials each, in the participant's counterbalanced order: `MANUAL` (masked `#####` aid banner), `AUTOMATION1` (95% aid) and `AUTOMATION2` (65% aid). Keep these block names and the `aid_accuracy_setting` column: the DMC preparer in `aid_reliance_2026_awrl_lba` keys on them.
- Participant-facing text calls CALIBRATION the "Manual block", so that participants do not try to game the staircase. Do not change the calibration titles.
- The 10 s deadline, the original block instructions and the aid shown at sample onset with transparency fixed at "none" are part of the design.
- Schedules are exact-count (`build_block_schedule`): half V-BLACK samples, and aid errors exact within each sample class (5 + 5 at 95%, 35 + 35 at 65%), then shuffled. Do not switch back to per-trial Bernoulli draws.
- The 12-row allocation cycle (`COUNTERBALANCE_TABLE`) reproduces the original allocation exactly: participant 1 gets MANUAL, AUTOMATION1, AUTOMATION2, cycling the 6 orders; keys flip every 6 participants. Use `counterbalance_allocation_for_participant` as the source of truth.
- Main blocks use the participant's newest CALIBRATION staircase summary (`delta_block_mean` / `delta_block_sd` in `output/delta_*_CALIBRATION.csv`).
- `--pilot` (`run_task(pilot = TRUE)`) runs 40 calibration trials (burn-in 10, summary over 20) and 20 per main block (19/1 and 13/7 aid-correct). Files carry a `_PILOT` tag; `collate_data.R` skips them unless `--include-pilot` is given.
- A hard quit (Option/Alt+Q) ends the launch; resume with one `--block` launch per remaining block. `block_idx`, `global_trial` and the EDF letter always follow the participant's designed session position, so resumed launches collate into one session.

# Eye Tracking and Display

- `python/eyetracker.py` is the only place that talks to the tracker (`eyelink`, `dummy`, `simulated`, `none`). pylink is imported lazily; `simulated` needs no pylink and is what the tests and the Mac pilot use. `python/eyelink_pygame_display.py` draws calibration on the task window (task grey with the brightness disc).
- Timing rule: no blocking tracker call (start/stop recording, calibration, drift check, file open/close/transfer) between the onset timestamp and the response or deadline. `BaseTracker._blocking` raises inside a window; `STIM_ONSET` is the only in-window message and is sent only after `mark_onset`. Keep `simulate_sessions.py`'s message-timing (< 1 ms) and placement checks green.
- Display: greyscale palette (`BG` 128, `ELEMENT_COLOR` / `TEXT_COLOR` 20, dots 0 / 255, one aid-label grey). Fixation, feedback, "press any key" and eye-tracker screens draw the brightness disc (`BRIGHTNESS_DISC_COLOR`, calibrated at launch by `calibrate_brightness_disc`). Any new screen element must stay grey and keep every between-sample frame within ±2% of the trial-frame luminance (`tests/test_eye_tracking_display.py`). Per-trial luminance (`stimulus_luminance_fields`) is exact (pixel masks); keep it out of the response window.
- AOIs (static): AID, STIM (circle, IAREA ELLIPSE), TIMER, PROGRESS, RESP_D, RESP_J (the response-label columns), padded by `AOI_PAD_DEG` (1°) using px/deg from `--screen-width-cm` / `--view-distance-cm` and the real surface width, or, where smaller, by the largest pad keeping it ≥ 1 px from each neighbour padded alike, with exact shapes (`pair_pad_limit`, `compute_aoi_layout`). The validator re-derives the pads and the non-overlap from the CSV columns. The layout (`DISH_RADIUS_BASE` 246 at the original `DISH_CENTER_DY_BASE` 20, `N_DOTS` 3222 for the original dot density, `RESP_LABEL_*_BASE`, mirrored in `instructions.py`) gives every AOI the full 1° at the 53 cm / 60 cm placeholder at 1920x1080 and 1280x720; keep that, and the slide copy in step with the task (tests check both).
- The EyeLink calibration / validation area is widened vertically at launch (`calibration_area_proportion()`) so the target rows reach every AOI's centre while staying at least `CALIBRATION_EDGE_MARGIN_DEG` (1°) inside the screen edge; the validator checks it from the tracker-block rows.
- Real (non-pilot) data must have `et_mode == eyelink` and an EDF that transferred for every block.

# Response Timing

- The native response-timing path (`python/response_timing.py`, `ptb_queue_flip_v1`) is inherited unchanged from `pygame_virus`. Do not alter its semantics. Keep the timing tests in `tests/test_response_timing.py` green.
- The task window comes from `python/display_timing.create_task_display`: a single `SCALED` (+`FULLSCREEN`) window with `vsync=1`, verified at launch with the PTB clock. The task stops unless the vsync lock is verified (`--allow-no-vsync` is for development only). Under verified vsync the response loop is paced by `flip()`, not `clock.tick`. Rows record `display_sync`, `display_refresh_hz`, `n_late_flips` and `max_flip_interval_s`.
- Validation chain: `tests/simulate_sessions.py` (full simulated sessions with timing edge cases, a hard quit + resumed launches, and the simulated tracker, checked against ground truth) -> `collate_data.R` -> `tests/validate_collated_data.R` -> `analysis/prepare_dmc_trials.py` + `analysis/check_dmc_input.R` -> `analysis/check_linear_models.R` -> `analysis/gaze_measures.py` (vs the simulated tracker's true gaze measures). The checklist for lab PCs is `TIMING_VALIDATION.md`. After changing any design constant, re-run `python analysis/export_design_tables.py`; a test fails while the exported tables are stale.

# Provenance

- Branch `eye_tracking` of `pygame_virus`, started from `main` (`e0aabbf`). Historical analyses, data, source archives and validation records stay on `main`; do not recreate them here.
- Ported from `pygame_complementarity` (`533fb1e`): vsync display and checks, pilot mode, strict collation. Ported from `pygame_eye_tracking` (`31bf263`): `eyetracker.py`, `eyelink_pygame_display.py`, the AOI rules, the validator / DMC / gaze-measure scripts and the simulation checks. Do not edit those repositories from here.
- Future source bundles must be built from this repository's current source, with a distinct release name and a manifest recording the source revision, any uncommitted changes and the timing convention.
