# pygame_complementarity

Virus-detection random-dot task (Bartlett & McCarley RDC style) for studying whether people
benefit more from an automated aid whose errors are **complementary** to their own than from one
whose errors are **shared** or **independent**. Semester 1 2027. Adapted from `pygame_virus`
(`time_pressure` branch), keeping its native keyboard timing.

## Structure

- `python/virus_task.py`: the task (session flow, calibration, run schedules, output)
- `python/questplus_np.py`: QUEST+ in numpy; `python/calibration_prior.json`: shipped empirical prior
- `python/instructions.py`: pre-task instruction slides
- `python/response_timing.py`, `python/check_response_timing.py`: native response timing and its diagnostic
- `python/display_timing.py`, `python/check_display_timing.py`: vsync-locked display, flip audit and its diagnostic
- `calibration_sim/`: prior fitting and the calibration-method simulation
- `0-setup_pygame.R`, `0-helpers.R`, `1-run_virus_task.R`: R/reticulate launchers
- `collate_data.R`: collates `output/` into `data/`
- `tests/`: unit, integration and design tests; `tests/simulate_sessions.py` (simulated participants
  through the whole chain) and `tests/validate_collated_data.R` (collated-data contract)
- `analysis/`: DMC2 input (`prepare_dmc_trials.py`, `check_dmc_input.R`) and linear-model checks
  (`check_linear_models.R`)
- **[TIMING_VALIDATION.md](TIMING_VALIDATION.md)**: what to run on each lab PC before collection

## Getting started

1. Run `0-setup_pygame.R` once. It installs Python, pygame and the pinned native keyboard
   backend (`psychtoolbox==3.0.22.2`, which also brings numpy).
2. Run `1-run_virus_task.R`. It asks the six propensity-to-trust items, shows the instruction
   slides and then runs the full session. The participant number is entered twice: before the
   items and at the start of the session.

From R, after `source("0-helpers.R")`:

```r
run_propensity()                  # propensity-to-trust items, before the instructions
run_instructions()                # instruction slides
run_task()                        # full session
run_task(start_block = "SHARED")  # resume after a crash; reloads the saved calibration
run_task(block = "MANUAL")        # a single block
run_task(pilot = TRUE)            # short end-to-end pilot (files suffixed _PILOT)
```

The same options exist on the command line: `python python/virus_task.py --propensity`,
`--start-block SHARED`, `--block NAME` and `--pilot`.

A resumed session restarts the named block from its first run and then continues in the
participant's own block order, which the terminal prints at the start of each session.

The task verifies vsync before the session and stops with `[DISPLAY TIMING ERROR]` if it
cannot (see [TIMING_VALIDATION.md](TIMING_VALIDATION.md)). `--allow-no-vsync` (R:
`allow_no_vsync = TRUE`) is for development only and is recorded in the data.

## Session

| Block | Trials | Aid | Aid accuracy, hard runs | Aid accuracy, easy runs |
|---|---|---|---|---|
| `CALIBRATION` | 20 warm-up + 380 | none | – | – |
| `MANUAL` | 400 (8 runs of 50) | masked `#####` | – | – |
| `SHARED` | 400 (8 runs of 50) | shown | 65% (130 of 200) | 95% (190 of 200) |
| `INDEPENDENT` | 400 (8 runs of 50) | shown | 80% (160 of 200) | 80% (160 of 200) |
| `COMPLEMENTARY` | 400 (8 runs of 50) | shown | 95% (190 of 200) | 65% (130 of 200) |

* 2,000 trials. `CALIBRATION` is always first. The other four blocks are counterbalanced.
* The aid is 80% accurate overall in every aided block. Only where its errors fall differs.
* Every trial has a 5 s deadline and trial feedback. A timeout counts as an error.
* At about 3 s per trial, the trials alone take about 100 minutes. Pilot the session length.
* **Pilot mode.** 10 warm-up + 50 calibration trials, then 8 runs of 10 in each of the four
  conditions: 380 trials.

### Runs and border colours

* **Runs.** Each condition has 8 runs of 50 trials. A run has one difficulty, and hard and easy
  runs alternate.
* **Border.** A coloured border marks the run's difficulty in every condition, including `MANUAL`:
  Okabe-Ito sky blue (86,180,233) or vermillion (213,94,0), shown to participants as Blue and
  Orange. One colour means the same difficulty throughout a participant's session, and the colours
  are swapped for half of the participants. This pair stays distinct under simulated colour
  blindness; blue and green do not.
* **What participants are told.** A blue or orange border shows which type of run they are in, the
  two types differ in how difficult the samples are, and the automation's accuracy may also differ
  between them and may change from block to block. They are not told which colour is harder, nor
  how the aid's accuracy changes.
* **Run screens.** Each run starts with a "RUN n OF 8" screen that already has the new border. It
  waits for a key press, so it also serves as a break.
* **Fixed schedules.** Each run has 25 BLACK and 25 WHITE samples. Aid correctness is scheduled in
  advance with exact counts, e.g. 33, 32, 33 and 32 correct in the four hard runs of `SHARED`. Aid
  errors are split over BLACK and WHITE as evenly as possible, and the trial order is shuffled.
* **Names.** `CALIBRATION` is called a manual block on screen, so that participants do not try to
  influence the calibration. Keep it that way, and do not show the condition names.

### Questions

* **Propensity to trust.** Six items (Merritt et al., 2013), answered from 1 to 5 before the
  instruction slides (`run_propensity()`). `ptt_distrust` is reverse scored. A session that starts
  without saved answers asks the items before its first block. The items, their order and the
  1-5 scale (strongly disagree to strongly agree) match the paper's appendix word for word.
* **After every block:** percentage sliders. `CALIBRATION` and `MANUAL` ask for self-accuracy.
  Aided blocks ask for the aid's accuracy only: overall, in the blue runs and in the orange runs.
* **After every aided block:** the 6-item trust questionnaire.

### Calibration (QUEST+)

* **Model.** Weibull 2AFC with lapse, `PC(δ) = .5 + (.5 − λ)(1 − exp(−(δ/α)^β))`, where
  δ = |proportion BLACK − .5|.
* **Grid.** α 0.004–0.20, β 0.6–8, λ 0–.10. Stimulus domain: 35 log-spaced dot imbalances
  from 1/3600 to 900/3600.
* **Procedure.** QUEST+ (Watson, 2017) with `target_variance` selection: each trial uses the
  stimulus that most reduces the expected posterior variance of log δ65 and log δ95, chosen at
  random among the 3 best.
* **Prior.** Empirical: the average participant posterior from 137 earlier participants,
  mixed 80/20 with a diffuse prior. See `calibration_sim/`.
* **Targets.** Hard and easy δ come from inverting the posterior-predictive function at .65
  and .95, snapped to whole dots.
* **Easy cap.** Easy δ is capped at 0.15 and flagged `easy_capped = 1` when 95% looks
  unreachable: P(1 − λ < .96) > .50, or the predictive function stays below .95 at 0.15.
  About a quarter of participants are expected to be capped.
* **Fit summary.** Written to `output/calibration_pNNN_<timestamp>_PF.csv`. The terminal
  prints the levels and a warning when the easy level is capped.
* **Settings choice.** The simulation (`calibration_sim/simulation_results.md`) compared
  min-entropy and target-variance selection, empirical and diffuse priors, cap rules,
  300/380/400/500 trials and the previous two-staircase method. With the shipped settings and
  380 trials, true accuracy at the hard level is within 3 points of 65% for 63% of simulated
  participants (65% with 400 trials), with a median error of 2.2 points for both. Rebuild the prior with
  `python calibration_sim/fit_prior.py` and rerun the simulation with
  `python calibration_sim/simulate_calibration.py`.

### Counterbalancing

* **Cycle.** 48 participants: all 24 orders of the four conditions × 2 key mappings (D/J). The
  table repeats from participant 49. The allocation is predictable, with no shuffling.
* **Orders.** The 24 orders form six 4 × 4 Latin squares, so each condition is in each position
  once in every four participants (1–4, 5–8, ...).
* **Keys and colours.** The 2 key mappings and 2 colour mappings are crossed: every group of four
  has all four combinations, and the cycle has 12 participants in each.
* **Starting difficulty.** The blocks of a session start easy, hard, hard, easy or the reverse, so
  two conditions start easy and two start hard for every participant. Over the cycle, starting
  difficulty is balanced against condition, position, keys, colours, and condition × position
  within each key mapping and each colour mapping.
* **Sample size.** Recruit in multiples of 48 for full balance. After 24 participants all 24 orders
  have been used once.

## Output

Each launch writes to `output/`. `<ts>` is the launch timestamp, plus `_PILOT` in pilot mode.

| File | Contents |
|---|---|
| `results_pNNN_<ts>_PROPENSITY.csv` | the six propensity-to-trust answers, raw and scored |
| `results_pNNN_<ts>_bXX_<BLOCK>.csv` | trials of one block (refreshed after every run) |
| `results_pNNN_<ts>_b00_ALL.csv` | all trials of the launch (refreshed after every block) |
| `results_pNNN_<ts>_b00_POSTBLOCK_SLIDERS_ALL.csv` / `..._POSTBLOCK_ALL.csv` | sliders / trust questionnaire |
| `calibration_pNNN_<ts>_PF.csv` | QUEST+ posterior summary, targets, `easy_capped`, predicted accuracies |
| `results_pNNN_<ts>_bXX_MANUAL_CHECK.csv` | accuracy by difficulty in the `MANUAL` block |
| `results_pNNN_<ts>_DISPLAY_CHECK.csv` | the launch's vsync check: sync mode, refresh, flip-interval statistics, driver, versions |

If a session is aborted in the middle of a block, that block's own file keeps its finished runs.
They are not in the `_b00_ALL` export and are not collated, because the block is repeated when
the session resumes.

Main trial fields:

* `block_type` (`CALIBRATION`/`MANUAL`/`AIDED`)
* `condition` (`manual`/`shared`/`independent`/`complementary`; blank for calibration)
* `run_idx` (1–8 within a block), `border_colour` (`skyblue`/`vermillion`), `start_difficulty`
  (difficulty of the block's first run)
* `counterbalance_row`, `condition_order_idx`, `block_order`, `colour_mapping_idx`
* `difficulty` (`warmup`/`calibration`/`hard`/`easy`), `delta_used`, `delta_hard`, `delta_easy`
* `easy_capped`, `calibration_source` (`current`, `file`, or `fallback` when no calibration was found)
* `qp_is_warmup`, `qp_delta_chosen`
* `aid_correct_planned`, `aid_acc_hard_setting`, `aid_acc_easy_setting`
* `stimulus`, `aid_label`, `aid_correct`, `response`, `correct` (FALSE on timeouts), `rt_s`
* `global_trial`: position in the participant's designed session, so a resumed launch continues
  the numbering
* the timing audit fields below

`Rscript collate_data.R output data` writes the following to `data/`:

* `data_complementarity_all.csv`, `data_complementarity.csv`
* `..._sliders_all.csv`, `..._trust_all.csv`, `..._propensity.csv`, `..._calibration.csv`,
  `..._display_checks.csv`
* `input_manifest.csv` (MD5s) and `source_checksums.csv`

Then `Rscript tests/validate_collated_data.R data` checks the data contract.
`python analysis/prepare_dmc_trials.py --input data --output <dir>` writes the DMC2 snapshot
(`trials.csv`, `participants.csv`, `manifest.json`), following the conventions of the
`aid_reliance_2026_awrl_lba` preparers.

Collation rules:

* Values are copied as text, so timing precision is kept exactly. Only the logical columns
  (`correct`, `aid_correct`, `aid_correct_planned`, `keymap_flip`) are recoded from `True`/`False`
  to `TRUE`/`FALSE`.
* Every launch needs its `_DISPLAY_CHECK.csv`.
* Trial, slider and trust exports must belong to the same launch.
* A participant may have several launches, but each block only once. Move an unwanted
  duplicate out of `output/`.
* If a participant answered the propensity items more than once, the most recent set is used. A
  missing set is a warning in collation and a failure in the data-contract check.
* Pilot launches are skipped unless `--include-pilot` is given.

## Response timing

Trials use `rt_timing_version = ptb_queue_flip_v1`, unchanged from the source repository.

* **Onset.** A native Psychtoolbox keyboard queue starts before trial preparation. Stimulus
  onset is `GetSecs()` immediately after the first response-eligible flip. RT is the original
  key-down timestamp minus that onset.
* **Eligible keys.** The first eligible D/J press wins. Pre-onset and repeated key-downs are
  ignored, and a held key must be released before it can respond again.
* **Deadline.** A key timestamped before the 5 s deadline counts even if it is retrieved later.
* **Lifecycle.** The queue stops before feedback and is released on completion or error. A
  backend failure stops the task; there is no frame-based fallback.
* **Outside the timing window.** The run border on trial frames is drawn before the onset flip.
  QUEST+ updates and next-stimulus selection (about 1 ms) run after the response window closes.
* **Display.** The window is created with vsync (SCALED) and verified at start-up
  (`python/display_timing.py`), so a flip returns at the vertical blank and onset is the refresh
  time, plus constant display latency that is not measured. Trial frames are paced by the
  display. `clock.tick` caps the frame rate only when vsync is unavailable.
* **Motion.** Dots move on a fixed 120 Hz step clock (`MOTION_STEP_HZ`): two steps per frame at
  60 Hz. This keeps the dot speed of the earlier studies (one step per frame at 120 FPS) on any
  monitor.

`response_timing.py` also has the startup-cancellation fix from `pygame_virus` main: a
cancelled start-up now releases the queue too. Because of this change its SHA-256 differs
from the snapshot recorded in the source repository.

| Field | Meaning |
| --- | --- |
| `rt_timing_version` | `ptb_queue_flip_v1` |
| `rt_backend_version` | Psychtoolbox package version |
| `stimulus_onset_s` | Native clock immediately after the first stimulus flip |
| `response_timestamp_s` | Accepted key-down timestamp; missing on timeout |
| `n_ignored_pre_onset_keydowns` | Response-key downs between the held-state snapshot and onset |
| `response_readout_delay_s` | Retrieval time minus key-down time; missing on timeout |
| `display_sync` | `vsync_verified` (or `unverified_override` / `dummy_driver`, never for data) |
| `display_refresh_hz` | Refresh rate measured at start-up |
| `n_late_flips` | Frame intervals longer than 1.5 refresh periods during the response window |
| `max_flip_interval_s` | Longest frame interval during the response window |
| `n_motion_steps` | Dot-motion steps shown during the response window |

On each collection computer, run the following with its `r-pygame` Python:

```sh
PY=~/Library/r-miniconda-arm64/envs/r-pygame/bin/python
$PY -m unittest discover -s tests -v
$PY python/check_response_timing.py --preflight
$PY python/check_response_timing.py
$PY python/check_display_timing.py          # fullscreen; must print PASS
```

[TIMING_VALIDATION.md](TIMING_VALIDATION.md) has the full procedure: the pilot checklist,
collation and the data and DMC checks.

On macOS, enable Input Monitoring for the launching application (Terminal or R/RStudio).

## Screenshot review deck

```sh
$PY python/capture_instruction_screenshots.py --overwrite
$PY python/capture_virus_task_screenshots.py --overwrite --participant 1   # --all-runs for all 8 runs per block
$PY python/build_screenshot_deck.py --overwrite
```

* Screenshots render at 1512x982 by default.
* Each run's screens carry its border colour. By default the first two runs of each block are
  rendered (one of each colour).
* The outputs are ignored by git. The deck builder needs `pandoc` and Pillow.

## Author
Russell J. Boag
