# Project Notes

- Use the `r-pygame` conda environment for Pygame checks and task runs (`~/Library/r-miniconda-arm64/envs/r-pygame/bin/python`). It provides pygame, numpy and psychtoolbox; it has no scipy or pandas. Do not install packages into it.
- The default `python3` may not have `pygame`; use the `r-pygame` interpreter for imports, tests and screenshots.
- Run the tests with `~/Library/r-miniconda-arm64/envs/r-pygame/bin/python -m unittest discover -s tests -v`. The collation test needs `Rscript` with dplyr and readr.

# Current Task Design (human-aid error complementarity, Semester 1 2027)

- Session: `CALIBRATION` (QUEST+, 20 warm-up + 400 fitted trials) -> `MANUAL_PRE` (100) -> `RUN01`-`RUN12` (100 each) -> `MANUAL_POST` (100). Every trial has the same 5 s deadline.
- Calibration inverts the participant's posterior-predictive psychometric function at 65% (hard) and 95% (easy). The easy level is capped at delta 0.15 and flagged `easy_capped = 1` when 95% looks unreachable. Every later trial uses one of these two fixed deltas, with no jitter.
- Aided runs differ only in where the aid's errors fall. Aid accuracy (hard, easy) is shared .65/.95, complementary .95/.65 and independent .80/.80. Every run is exactly 80/100 aid-correct. Over a type's 4 runs the hard/easy accuracies are exact (e.g. shared 33/47, 32/48, 33/47, 32/48). The aid-correct schedule is fixed in advance (`build_run_schedule`), not drawn trial by trial.
- A coloured border (Okabe-Ito sky blue/yellow/vermillion; data values `skyblue`/`yellow`/`vermillion`, participant labels Blue/Yellow/Orange; chosen as the Okabe-Ito triple most distinct under simulated colour blindness) marks the run type. It is label-only: participants are told only that each colour is one of three run types. Manual blocks have no border and show the masked aid `#####`.
- Counterbalancing uses a 36-participant cycle: 6 base orders x 3 colour mappings (cyclic Latin square) x 2 key mappings, unshuffled. Participant 1 is order 1 x colours 1 x standard keys, and participant 2 the same with flipped keys. The 12 runs are 4 rotations of the base order (e.g. SCI|CIS|ISC|SCI), so no type occurs twice in a row.
- Use the allocation and schedule functions in `python/virus_task.py` as the source of truth: `counterbalance_allocation_for_participant`, `run_type_sequence`, `aid_correct_counts`, `build_run_schedule` and `build_blocks_for_participant`.
- QUEST+ code is in `python/questplus_np.py`. The shipped prior `python/calibration_prior.json` is rebuilt by `calibration_sim/fit_prior.py`. Selection settings were chosen by `calibration_sim/simulate_calibration.py` (results in `calibration_sim/simulation_results.md`). If the grid or prior changes, rerun both and the tests.
- `--start-block NAME` resumes a session and reloads the latest `output/calibration_pNNN_*_PF.csv`. `--pilot` shortens every block and suffixes the files `_PILOT`; `collate_data.R` skips pilot files unless `--include-pilot` is given.

# Response timing (do not change casually)

- Trials use the native Psychtoolbox queue (`ptb_queue_flip_v1`, `python/response_timing.py`). The queue starts before trial preparation. Onset is marked immediately after the first stimulus flip.
- The run border on trial frames is drawn inside `draw_trial_frame()` before that flip.
- QUEST+ updates and next-stimulus selection run after the response window closes.
- The task window is a vsync-locked SCALED window, created once and verified by `python/display_timing.py`. The task stops if vsync cannot be verified, unless `--allow-no-vsync` is given (development only). Never open real windows in tests: use `SDL_VIDEODRIVER=dummy` and the fake clocks in `tests/fake_timing.py`.
- Dot motion runs on a fixed 120 Hz step clock (`MOTION_STEP_HZ`, `motion_steps_due`), not once per frame.
- Keep `present_trial()` and the timing tests intact when changing the design. After changing the task or the output, also run `python tests/simulate_sessions.py --pilot` (simulated participants -> collation -> `tests/validate_collated_data.R` -> `analysis/` checks).
