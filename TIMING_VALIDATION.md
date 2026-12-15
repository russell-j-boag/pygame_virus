# Timing and data validation (complementarity task)

Run this on **each Windows lab PC** that will collect data, on the monitor used for testing,
before the first participant. It takes about 30 minutes. A section for macOS is at the end.

What it shows:

* the native keyboard queue works and timestamps keys independently of the display loop;
* the display is vsync-locked, and real trial frames fit in the frame budget;
* a pilot session with deliberate odd behaviour produces data that pass the data contract and
  the DMC2 input checks;
* what is **not** validated: physical screen-to-key latency. There is no photodiode, so the
  constant delay between the flip at vertical blank and light on the screen, plus keyboard
  hardware latency, is unmeasured. RTs are exact relative to the flip; they are not absolute.

Send back the files listed under each step marked **Send**.

## 0. Setup

1. Open the project in RStudio and run `0-setup_pygame.R` once. It installs the `r-pygame`
   environment with pygame, numpy and `psychtoolbox==3.0.22.2`.
2. Use a **wired USB keyboard**. Windows needs no permissions.
3. Close other programs. Set the monitor to its native resolution and refresh rate. In the
   NVIDIA or AMD control panel, set "Vertical sync" to *application-controlled* or *on*.
4. Open a terminal in the project folder (RStudio: *Tools > Terminal*) and find the Python path:

```r
reticulate::use_condaenv("r-pygame", required = TRUE); reticulate::py_config()$python
```

On Windows this is usually `%LOCALAPPDATA%\r-miniconda\envs\r-pygame\python.exe`. Below it is
written as `PY`. In PowerShell, set it once:

```powershell
$PY = "$env:LOCALAPPDATA\r-miniconda\envs\r-pygame\python.exe"
& $PY -m unittest discover -s tests -v
```

Expected: `OK` (one QUEST+ package comparison is skipped). This also runs a simulated pilot
participant through the whole chain (needs `Rscript` on the PATH).

## 1. Keyboard queue

```powershell
& $PY python/check_response_timing.py --preflight
& $PY python/check_response_timing.py
```

* The preflight prints `"native_queue_preflight": "passed"` without opening a window.
* The interactive check opens a small window. Answer all 8 checks with **one** press of D or J
  each, releasing between presses. The added stalls (0/8/20/50 ms, twice) simulate a busy
  display loop.
* **PASS:** `"all_stall_conditions_answered": true`. `response_readout_delay_s` grows with the
  stall, but the key timestamps do not depend on it.
* **Send:** `analysis_outputs/response_timing/native_win32_<UTC>.json`.

## 2. Display timing

```powershell
& $PY python/check_display_timing.py
```

The check runs fullscreen for 10 s with real trial frames: 3600 moving dots, the aid label and
the run border cycling through its colours. Press Esc to stop early.

* **PASS** requires all of the following:
  * `vsync_verified`: flips lock to the refresh period;
  * late flips (intervals longer than 1.5 refresh periods) below 1%;
  * median frame work (dot motion plus drawing) below 50% of the refresh period.
* Note the refresh rate it reports (for example 60.00 Hz).
* If it reports **FAIL** on `vsync_verified`, check the driver's vertical-sync setting and
  that the monitor is the primary display, then rerun. Do not collect data on a FAIL. The task
  itself also refuses to start without verified vsync (`[DISPLAY TIMING ERROR]`).
* **Send:** `analysis_outputs/display_timing/display_win32_<UTC>.json`.

## 3. Pilot session with deliberate behaviours

In R:

```r
source("0-helpers.R")
run_propensity(pilot = TRUE)      # six questions
run_task(pilot = TRUE)
```

Enter participant **999** both times. The pilot has 60 calibration trials and then 8 runs of 10
trials in each of the four conditions (380 trials). For participant 999 the conditions come in the
order `INDEPENDENT`, `MANUAL`, `SHARED`, `COMPLEMENTARY`. The terminal prints the `[DISPLAY]`
check (it must say `vsync_verified`) and the session plan. Then work through this checklist and tick each item:

| # | When | Do this | Expected in the data |
|---|---|---|---|
| 1 | any 3+ trials | press D or J during the fixation cross, before the dots appear, and release | the press never counts: the trial still waits for a new press |
| 2 | 1+ trial | hold a key down from before the dots appear, release it after they appear, then press again | the response is the second press, with its RT |
| 3 | 2+ trials | press both keys in quick succession | the first key counts |
| 4 | 3+ trials | respond as fast as you can after onset | `rt_s` below 0.2 s kept in the raw data |
| 5 | 3+ trials | do not respond (5 s deadline) | `response` = TIMEOUT, `rt_s` NA, feedback "TOO SLOW" |
| 6 | `SHARED` (the 4th block), during run 3 | quit with **Alt+Q** (Esc is ignored during trials) | the partial block is not in the `_b00_ALL` export; its own file (`_b04_SHARED.csv`) has runs 1 and 2 |
| 7 | after the quit | `run_task(pilot = TRUE, start_block = "SHARED")`, participant 999 | the block restarts from run 1; calibration reloaded (`calibration_source` = file); `global_trial` continues |
| 8 | end | finish the session; press Esc on the final screen | complete exports |

Each launch writes `output/results_p999_<ts>_PILOT_DISPLAY_CHECK.csv`.

How the queue handles early presses:

* The keyboard queue opens at the start of each trial, after the fixation cross, about 5–20 ms
  before the first stimulus flip.
* A press and release during the fixation cross happens before the queue opens, so it is
  discarded. A key still held when the queue opens is in the held-key snapshot and must be
  released before it can respond.
* `n_ignored_pre_onset_keydowns` therefore counts only presses inside that 5–20 ms window, and
  it is usually 0 in a manual pilot.
* What matters is that no early press is ever taken as the response. The simulation (step 5)
  injects presses inside the window and checks that they are counted.

## 4. Collate and check the data

From the terminal in the project folder:

```powershell
Rscript collate_data.R output data --include-pilot
Rscript tests/validate_collated_data.R data --expect-pilot
& $PY analysis/prepare_dmc_trials.py --input data --output analysis_outputs/dmc_pilot --include-pilot
Rscript analysis/check_dmc_input.R analysis_outputs/dmc_pilot/trials.csv
Rscript analysis/check_linear_models.R data --report-only
```

* `validate_collated_data.R` must end with **PASS**. It checks:
  * codings, aid fields and correctness;
  * `rt_s = response_timestamp_s − stimulus_onset_s` (to 1e-9 s), `0 ≤ rt_s < 5`, and
    `rt_s` NA exactly on timeouts;
  * `display_sync = vsync_verified` on every trial and launch;
  * one complete session with `global_trial` 1..380 across both launches;
  * the block order, counterbalancing, alternating runs, border colours and exact aid-correct counts;
  * one complete set of sliders and trust items per block, and of propensity items.
* Its report must show the deliberate behaviours:
  * timeouts in the blocks where you let trials run out;
  * the RT200 line counting your fast responses (excluded from analysis, kept in the raw data);
  * late flips at or near 0.
* `prepare_dmc_trials.py` and `check_dmc_input.R` must print **PASS**. The modelled trials are
  the four conditions: 320 per pilot participant, 1,600 in a full session.
* With `--report-only`, `check_linear_models.R` only shows that the planned models fit. A
  single pilot is too small to estimate effects.
* **Send:**
  * the `data/` folder;
  * `analysis_outputs/dmc_pilot/`;
  * the terminal output of the five commands above;
  * the ticked checklist from step 3.

Before real data collection, move the pilot files out of `output/`: collation skips `_PILOT`
files anyway, but they must not be mixed with participant data.

## 5. Simulation (optional; any computer)

```powershell
& $PY tests/simulate_sessions.py --pilot --outdir analysis_outputs/simulation_pilot
& $PY tests/simulate_sessions.py --outdir analysis_outputs/simulation_full
```

This runs four simulated participants (one starting with each condition) through the real task code (dummy display, a fake
60 Hz vblank, and fake keyboard timestamps). The last participant is quit in
the second run of their third condition and resumed. The simulation:

* injects every edge case above, plus 8/20/50 ms readout stalls and presses at the deadline
  − 1 µs, exactly at the deadline and after it;
* compares every exported row with `ground_truth.csv`;
* runs all the checks of step 4. In the full-length run, `check_linear_models.R` also asserts
  the simulated effect directions.

Each full-length participant takes about 5 s. Add `--render` to also run the real dot motion
and drawing: about 10 minutes per full participant.

## Display and motion notes

* The task window is a SCALED fullscreen window at the desktop size, with `vsync=1`. At
  start-up, `python/display_timing.py` times 90 flips. The task stops unless the intervals are
  locked to a refresh period:
  * median 4–42 ms;
  * at least 90% within ±20% of the median;
  * no interval below half the median.
* `--allow-no-vsync` (R: `allow_no_vsync = TRUE`) exists for development only. It is recorded
  as `display_sync = unverified_override`, which the data contract rejects.
* Trial frames are paced by the display. Each trial records:
  * `display_sync` and `display_refresh_hz`;
  * `n_late_flips` (frame intervals over 1.5 refresh periods);
  * `max_flip_interval_s`;
  * `n_motion_steps`.
* Dot motion uses a fixed 120 Hz step clock (`MOTION_STEP_HZ`). On a 60 Hz monitor each frame
  advances two motion steps, so dot speed and wander match the earlier virus studies, which
  updated the dots once per frame at 120 FPS, on any refresh rate.
* QUEST+ (target-variance selection) updates and picks the next stimulus after the response
  window has closed and after feedback, before the next trial's queue opens. This takes about
  1 ms on an Apple-silicon Mac.

## macOS

* Grant **Input Monitoring** to the application that launches Python (Terminal or RStudio),
  then restart it.
* Use `PY=~/Library/r-miniconda-arm64/envs/r-pygame/bin/python` and `$PY` instead of `& $PY`.
* On macOS, plain pygame windows do not block on vertical blank. The task uses a SCALED
  window, which does. Create it only once per process.
