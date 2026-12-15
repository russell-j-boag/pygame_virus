# Project Notes

- Use the `r-pygame` conda environment for Pygame checks and task runs (`~/Library/r-miniconda-arm64/envs/r-pygame/bin/python`). It provides pygame, numpy and psychtoolbox; it has no scipy or pandas. Do not install packages into it.
- The default `python3` may not have `pygame`; use the `r-pygame` interpreter for imports, tests and screenshots.
- Run the tests with `~/Library/r-miniconda-arm64/envs/r-pygame/bin/python -m unittest discover -s tests -v`. The collation test needs `Rscript` with dplyr and readr.

# Current Task Design (human-aid error complementarity, Semester 1 2027)

- Session: `CALIBRATION` (QUEST+, 20 warm-up + 380 fitted trials), then `MANUAL`, `SHARED`, `INDEPENDENT` and `COMPLEMENTARY` (400 each) in a counterbalanced order. 2,000 trials. Every trial has the same 5 s deadline.
- Calibration inverts the participant's posterior-predictive psychometric function at 65% (hard) and 95% (easy). The easy level is capped at delta 0.15 and flagged `easy_capped = 1` when 95% looks unreachable. Every later trial uses one of these two fixed deltas, with no jitter.
- Each condition has 8 runs of 50 trials. A run has one difficulty, and hard and easy runs alternate. Each run has 25 BLACK and 25 WHITE samples.
- The aided conditions differ only in where the aid's errors fall. Aid accuracy (hard, easy) is shared .65/.95, independent .80/.80 and complementary .95/.65, exact over each block's 200 hard and 200 easy trials (e.g. shared 33, 32, 33, 32 of 50 in its hard runs). Errors are split over BLACK and WHITE as evenly as possible. The schedule is fixed in advance (`build_condition_schedule`), not drawn trial by trial.
- A coloured border marks the run's difficulty in every condition, including `MANUAL`: Okabe-Ito sky blue or vermillion (data values `skyblue`/`vermillion`, participant labels Blue/Orange). The mapping is fixed within a participant and counterbalanced. `CALIBRATION` has no border. `MANUAL` shows the masked aid `#####`.
- Response labels on trial frames (V-BLACK / V-WHITE over Press D / Press J) use the layout of `pygame_virus_eye_tracking`: two columns at the bottom, D's left and J's right, each column's inner edge 120 base px from the centre. The bottom margin is that task's 8 px plus the run border's width, so the labels clear the border and keep their place without one. `instructions.py` repeats the constants; `tests/test_response_labels.py` checks that the slides and the task match.
- Participant-facing text: say that blue and orange runs differ in difficulty and that the automation's accuracy may differ between them and from block to block. Never say which colour is harder or name the conditions. `CALIBRATION` is titled "MANUAL BLOCK", so that participants do not try to influence it; do not rename it. A test checks this wording.
- Counterbalancing uses a 48-participant cycle, unshuffled: 24 condition orders in Latin-square sets of four x 2 key mappings, with keys x colours crossed (12 per cell) and starting difficulty balanced within participants and against condition, position, keys and colours. `tests/test_response_timing.py` checks each balance, and `tests/validate_collated_data.R` re-derives the table independently: change both if the design changes.
- Use the allocation and schedule functions in `python/virus_task.py` as the source of truth: `counterbalance_allocation_for_participant`, `run_difficulty`, `aid_correct_counts`, `build_condition_schedule` and `build_blocks_for_participant`.
- Sliders: self-accuracy after `CALIBRATION` and `MANUAL` only; aid accuracy overall, in blue runs and in orange runs after aided blocks. Slider and questionnaire wording is identical in the four Semester 1 2027 tasks (confidence, complementarity, ATC and virus eye tracking): change it in all four. The trust questionnaire follows aided blocks only.
- The propensity-to-trust items (`PROPENSITY_ITEMS`) are asked once per participant, before the instructions (`--propensity`, `run_propensity()`) or before the first block if no answers are saved. Keep items, order and file format identical to `pygame_aid_confidence`. The wording comes from secondary sources: check it against Merritt et al. (2013) before data collection.
- The block CSV is written after every run. `_b00_ALL` holds completed blocks only.
- QUEST+ code is in `python/questplus_np.py`. The shipped prior `python/calibration_prior.json` is rebuilt by `calibration_sim/fit_prior.py`. Selection settings were chosen by `calibration_sim/simulate_calibration.py` (results in `calibration_sim/simulation_results.md`). If the grid or prior changes, rerun both and the tests.
- `--start-block NAME` resumes a session from the first run of that block and reloads the latest `output/calibration_pNNN_*_PF.csv`. `--pilot` shortens every block and suffixes the files `_PILOT`; `collate_data.R` skips pilot files unless `--include-pilot` is given.

# Response timing (do not change casually)

- Trials use the native Psychtoolbox queue (`ptb_queue_flip_v1`, `python/response_timing.py`). The queue starts before trial preparation. Onset is marked immediately after the first stimulus flip.
- The run border on trial frames is drawn inside `draw_trial_frame()` before that flip.
- QUEST+ updates and next-stimulus selection run after the response window closes.
- The task window is a vsync-locked SCALED window, created once and verified by `python/display_timing.py`. The task stops if vsync cannot be verified, unless `--allow-no-vsync` is given (development only). Never open real windows in tests: use `SDL_VIDEODRIVER=dummy` and the fake clocks in `tests/fake_timing.py`.
- Dot motion runs on a fixed 120 Hz step clock (`MOTION_STEP_HZ`, `motion_steps_due`), not once per frame.
- Keep `present_trial()` and the timing tests intact when changing the design. After changing the task or the output, also run `python tests/simulate_sessions.py --pilot` (simulated participants -> collation -> `tests/validate_collated_data.R` -> `analysis/` checks).
