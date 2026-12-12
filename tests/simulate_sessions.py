"""Simulated participants through the real virus eye-tracking task, then the whole data chain.

Each participant runs complete launches of ``run_experiment`` (CALIBRATION,
then MANUAL, AUTOMATION1 (95% aid) and AUTOMATION2 (65% aid) in the
participant's counterbalanced order, each condition as two consecutive parts
with a break between them) under the SDL dummy driver at 1920x1080.
The native keyboard, pygame clock and display are replaced by VsyncFakeTiming
(tests/fake_timing.py): frames are locked to a simulated 60 Hz vblank and key
events carry their own timestamps on the RT clock. The ``simulated`` eye
tracker (python/eyetracker.py) runs on its own clock (GetSecs*1000 + an offset
+ 35 ppm drift; each message costs 0.2 ms of fake time) and writes a synthetic
EyeLink ASC file per eye-tracked part, plus the true gaze measures of every
trial. CALIBRATION is not eye-tracked: its rows must say et_mode = none with
blank tracker columns, and no tracker call may happen until part 1 of the first
condition, which opens the first EDF and runs the first calibration.
Real dots, staircase, schedules, luminance measurement, AOIs and CSV writers
run unchanged; only participant-facing waits are auto-answered.

Participant model (seeded): in aided blocks the participant follows the aid
with P_FOLLOW[reliability]; otherwise the answer is correct with a Weibull
probability at the trial's actual dot imbalance (the participant's own
psychometric function, so the staircase has something to find).
RT = 0.25 s + lognormal (median ~1.05 s).

Edge cases are injected at fixed rates (EDGE_RATES, at least MIN_PER_LABEL
each per participant) and logged in ground_truth.csv. The last participant is
hard-quit (Alt+Q) in trial 4 of the third part of their session (part 2 of their
first condition) and resumed as the lab would: ``--block <condition> --part 2``
for the quit part, then one ``--block`` launch per remaining condition (both
parts); the quit part's partial EDF is still closed and transferred.

Checks: every output row vs ground truth (|diff| < 1e-9 s); tracker messages
(STIM_ONSET, RESPONSE / TIMEOUT, FIXATION_ONSET, FEEDBACK_ONSET: message time
- offset recovers the true event time on the tracker clock within 1 ms;
et_onset_tracker_ms within 0.1 ms; one message per response window);
placement (no blocking tracker call overlaps any response window); tracker
set-up (no tracker call during CALIBRATION, the first calibration at part 1 of
the first condition, one EDF per tracked part); then
collate_data.R -> tests/validate_collated_data.R ->
analysis/prepare_dmc_trials.py -> analysis/check_dmc_input.R ->
analysis/check_linear_models.R -> analysis/gaze_measures.py on the ASC files vs
the tracker's true gaze measures.

  python tests/simulate_sessions.py --pilot --outdir /tmp/sim_pilot
  python tests/simulate_sessions.py --outdir /tmp/sim_full          # full length

Writes <outdir>/ground_truth.csv, <outdir>/gaze_truth.csv and
<outdir>/simulation_report.json; exit 1 if anything fails.
"""

import argparse
from collections import Counter, defaultdict
from contextlib import ExitStack
import csv
import dataclasses
import json
import math
import os
from pathlib import Path
import random
import shutil
import subprocess
import sys
import time
from unittest.mock import patch

os.environ["SDL_VIDEODRIVER"] = "dummy"
os.environ["SDL_AUDIODRIVER"] = "dummy"
os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
ROOT = Path(__file__).resolve().parents[1]
for path in (ROOT / "python", ROOT / "tests"):
    if str(path) not in sys.path:
        sys.path.insert(0, str(path))

import pygame  # noqa: E402
import display_timing as dt  # noqa: E402
import eyetracker as et  # noqa: E402
import virus_task as task  # noqa: E402
from fake_timing import VsyncFakeTiming  # noqa: E402

SIM_REFRESH_HZ = 60.0
SIM_SIZE = (1920, 1080)
DRAW_S = 0.004
# Participants 1, 9, 12: counterbalance rows 1 / 9 / 12 = orders M-A1-A2 / A1-M-A2 / A2-A1-M,
# standard / flipped / flipped keys.
DEFAULT_PARTICIPANTS = (1, 9, 12)
ABORT_POSITION, ABORT_TRIAL = 3, 4        # last participant: quit in trial 4 of session part 3 (condition 1, part 2)
RT_SHIFT_S, RT_SCALE_S, RT_SIGMA = 0.25, 0.80, 0.45
RT_MAX_S = 6.0
P_FOLLOW = {0.95: .85, 0.65: .55}         # P(follow the aid) by aid reliability
EDGE_RATES = {
    "pre_onset": .02, "held_across_onset": .01, "double_press": .02,
    "stall_8ms": .01, "stall_20ms": .01, "stall_50ms": .01,
    "at_onset": .005, "fast": .015, "deadline_minus_eps": .005,
    "at_deadline": .005, "after_deadline": .005, "timeout": .01,
}
MIN_PER_LABEL = 2
STALLS = {"stall_8ms": .008, "stall_20ms": .020, "stall_50ms": .050}
TOL = 1e-9
TRACKER_OFFSET_MS = 7_654_321.0
TRACKER_DRIFT_PPM = 35.0
EXPERIMENTER_SCREEN_KEYS = (pygame.K_RETURN, pygame.K_d, pygame.K_j, pygame.K_SPACE, pygame.K_RETURN)
TRACKER_SEND_LATENCY_S = 0.0002
MSG_TOL_MS = 1.0
GT_FIELDS = (
    "participant_id", "launch", "run_timestamp", "block", "block_idx", "part", "trial", "block_trial_idx",
    "global_trial", "tracked", "edge_case",
    "stimulus", "delta", "aid_label", "reliability", "followed_aid", "chosen", "planned_key",
    "planned_key_timestamp_s", "planned_rt_s", "expected_onset_s", "expected_rt_s", "expected_response",
    "expected_correct", "expected_n_ignored", "stall_s", "n_flips", "expected_n_late_flips",
    "expected_max_flip_interval_s", "n_motion_steps", "fixation_onset_s", "feedback_onset_s",
    "et_trialid", "exported",
)
GAZE_TRUTH_FIELDS = ("participant_id", "edf_file", "et_trialid", "block", "onset_ms", "end_ms",
                     "first_fix_latency_aid_ms", "dwell_aid_ms", "dwell_stim_ms", "dwell_timer_ms",
                     "dwell_progress_ms", "dwell_resp_d_ms", "dwell_resp_j_ms", "dwell_resp_chosen_ms",
                     "dwell_resp_other_ms", "dwell_resp_black_ms", "dwell_resp_white_ms",
                     "n_transitions_aid_stim", "n_blinks", "pupil_baseline", "pupil_mean")


@dataclasses.dataclass
class Participant:
    pid: int
    alpha: float
    beta: float
    lapse: float
    rng: random.Random

    @classmethod
    def make(cls, pid, seed):
        rng = random.Random(seed * 7919 + pid)
        return cls(pid, alpha=rng.uniform(.022, .035), beta=rng.uniform(1.6, 2.6), lapse=rng.uniform(0, .02),
                   rng=rng)

    def p_correct(self, delta):
        """Weibull: 0.5 at delta 0, 1 - lapse/2... asymptote 1 - lapse."""
        return 0.5 + (0.5 - self.lapse) * (1.0 - math.exp(-(max(delta, 0.0) / self.alpha) ** self.beta))

    def rt(self):
        return RT_SHIFT_S + RT_SCALE_S * math.exp(self.rng.gauss(0.0, RT_SIGMA))


def assign_edge_cases(n_trials, rng):
    """{global_trial: label} with each label's count = max(MIN_PER_LABEL, round(rate * n))."""
    labels = []
    for label, rate in EDGE_RATES.items():
        labels += [label] * max(MIN_PER_LABEL, int(round(rate * n_trials)))
    picks = rng.sample(range(1, n_trials + 1), len(labels))
    return dict(zip(picks, labels))


class SessionSimulator:
    def __init__(self, participant, outdir, pilot, seed, render=False):
        self.p = participant
        self.outdir = Path(outdir)
        self.pilot = pilot
        self.seed = seed
        self.render = render
        blocks = task.build_blocks_for_participant(participant.pid, pilot=pilot)
        self.blocks = blocks
        self.n_session = sum(b["N_TRIALS"] for b in blocks)
        self.edges = assign_edge_cases(self.n_session, participant.rng)
        self.timing = VsyncFakeTiming(refresh_hz=SIM_REFRESH_HZ, draw_s=DRAW_S)
        self.timing.planner = self.plan_trial
        self.gt = []
        self.ctx = {}
        self.trackers = {}          # launch -> SimulatedTracker
        self.screens = []           # (launch, "break" / "experimenter", block and part of the trial before it, time)
        self.launch = None
        self.abort_pending = None
        self.aborted = False

    # ---- capture what the real task generated -------------------------------------------
    def wrap_present_trial(self, original):
        def present_trial(*args, **kw):
            # (screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state, trials_left,
            #  trial_number, timing, responses)
            block_cfg, block_state, trial_number = args[6], args[7], args[9]
            self.ctx.update(block_cfg=block_cfg, plan=block_state["trial_plan"][trial_number - 1],
                            trial=trial_number, keymap=args[5], aid_label=None)
            return original(*args, **kw)
        return present_trial

    def wrap_make_dots(self, original):
        def make_trial_dots(n, prop, center, radius):
            dots, n_black, n_white = original(n, prop, center, radius)
            self.ctx.update(stimulus="BLACK" if n_black > n_white else "WHITE",
                            delta=abs(n_black - n_white) / (2.0 * (n_black + n_white)))
            return dots, n_black, n_white
        return make_trial_dots

    def wrap_aid(self, original):
        def make_aid_recommendation(stimulus, aid_correct=None, accuracy=None):
            label, correct = original(stimulus, aid_correct=aid_correct, accuracy=accuracy)
            self.ctx["aid_label"] = label
            return label, correct
        return make_aid_recommendation

    def wrap_run_single_trial(self, original):
        def run_single_trial(*args, **kw):
            # (screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
            #  trials_left, trial_number, global_trial_index, run_timestamp, timing)
            block_cfg = args[6]
            self.ctx = {"global_trial": args[10], "run_timestamp": args[11],
                        "et_trialid": (kw.get("et_context") or {}).get("trialid", "")}
            if self.abort_pending == (block_cfg["SESSION_IDX"], block_cfg["PART"], args[9]):
                self.ctx["abort"] = True
            row = original(*args, **kw)
            self.finish_trial(row)
            return row
        return run_single_trial

    def wrap_display(self, original):
        def create_display_surface(allow_no_vsync=False):
            screen, info = dt.create_task_display(fullscreen=False, windowed_size=SIM_SIZE,
                                                  allow_no_vsync=allow_no_vsync)
            # Dummy driver has no refresh: emulate a 60 Hz lab monitor (VsyncFakeTiming.flip).
            info = dataclasses.replace(info, refresh_hz=SIM_REFRESH_HZ,
                                       message=f"SDL dummy driver; simulated {SIM_REFRESH_HZ:g} Hz vblank")
            task.set_display_info(info)
            return screen, info
        return create_display_surface

    def event_source(self):
        # Alt+Q at the first control-event poll of the abort trial (before its onset).
        if self.ctx.pop("abort", False):
            self.abort_pending = None
            self.aborted = True
            return [pygame.event.Event(pygame.KEYDOWN, key=pygame.K_q, mod=pygame.KMOD_LALT, unicode="q")]
        return []

    # ---- the participant -------------------------------------------------------------------
    def plan_trial(self, timing):
        c = self.ctx
        w = timing.window
        cfg = c["block_cfg"]
        label = self.edges.get(c["global_trial"], "normal")
        reliability = cfg["AID_ACCURACY"] if cfg["AUTOMATION_ON"] else None
        followed = None
        if reliability is not None:
            followed = self.p.rng.random() < P_FOLLOW[round(float(reliability), 2)]
        if followed:
            chosen = c["aid_label"]
        else:
            own_correct = self.p.rng.random() < self.p.p_correct(c["delta"])
            chosen = c["stimulus"] if own_correct else ("WHITE" if c["stimulus"] == "BLACK" else "BLACK")
        km = c["keymap"]
        key = km["key_black_name"] if chosen == "BLACK" else km["key_white_name"]
        other = km["key_white_name"] if chosen == "BLACK" else km["key_black_name"]
        deadline = task.TRIAL_DEADLINE_MS / 1000.0
        rt = min(self.p.rt(), RT_MAX_S)
        if c["global_trial"] % 10 == 0:
            rt = round(rt, 3) + 0.0005                      # sub-ms precision check
        n_ignored = 0
        timing.stall_s = STALLS.get(label, 0.0)
        respond = timing.respond_at
        if label == "pre_onset":
            respond(0.0005, other, anchor="start")
            respond(0.0010, other, pressed=False, anchor="start")
            n_ignored = 1
        elif label == "held_across_onset":
            rt = max(rt, 0.45)
            respond(0.0005, key, anchor="start")            # held through onset ...
            respond(0.3, key, pressed=False)                # ... released ...
            n_ignored = 1                                   # ... and pressed again at rt
        elif label == "at_onset":
            rt = 0.0
        elif label == "fast":
            rt = round(self.p.rng.uniform(0.05, 0.19), 3) + 0.0005
        elif label == "deadline_minus_eps":
            rt = deadline - 1e-6
        elif label == "at_deadline":
            rt = deadline
        elif label == "after_deadline":
            rt = deadline + 0.015
        if label == "timeout":
            planned_ts, response = None, "TIMEOUT"
        else:
            respond(rt, key)
            respond(rt + 0.09, key, pressed=False)
            if label == "double_press":
                respond(rt + 0.012, other)
            planned_ts = w.onset_s + rt
            response = "TIMEOUT" if rt >= deadline else chosen
        c["gt"] = dict(
            participant_id=self.p.pid, launch=self.launch, run_timestamp=c["run_timestamp"], block=cfg["name"],
            block_idx=cfg["SESSION_IDX"], part=cfg["PART"], trial=c["trial"],
            block_trial_idx=cfg["PART_TRIAL_OFFSET"] + c["trial"], global_trial=c["global_trial"],
            tracked=task.block_is_eye_tracked(cfg["name"]), edge_case=label,
            stimulus=c["stimulus"], delta=c["delta"], aid_label=c["aid_label"] or "",
            reliability="" if reliability is None else reliability,
            followed_aid="" if followed is None else followed, chosen=chosen,
            planned_key="" if planned_ts is None else key, planned_key_timestamp_s=planned_ts, planned_rt_s=rt,
            expected_onset_s=w.onset_s,
            expected_rt_s=None if response == "TIMEOUT" else planned_ts - w.onset_s,
            expected_response=response, expected_correct=response == c["stimulus"],
            expected_n_ignored=n_ignored, stall_s=timing.stall_s, et_trialid=c["et_trialid"],
        )

    def finish_trial(self, row):
        t = self.timing
        g = self.ctx["gt"]
        t.stall_s = 0.0
        frames_per_flip = math.ceil((DRAW_S + g["stall_s"]) / t.period - 1e-9)
        n_intervals = len(t.flips) - 1
        g.update(
            expected_onset_s=t.flips[0],                         # first flip after the queue opened
            n_flips=len(t.flips),
            expected_n_late_flips=n_intervals if frames_per_flip > 1 else 0,
            expected_max_flip_interval_s=frames_per_flip * t.period if n_intervals > 0 else None,
            n_motion_steps=t.motion_steps,
            fixation_onset_s=t.fixations[-1],
            feedback_onset_s=t.feedback_onsets[-1],
            exported=True,
        )
        self.gt.append(g)

    # ---- launches --------------------------------------------------------------------------
    def run_launch(self, argv, run_ts, launch, abort=None, eyetracker="simulated", tracker=None,
                   quit_at_experimenter_screen=False):
        """abort = (position among the session's parts, trial): hard-quit before that trial's onset.

        ``tracker`` replaces the simulated tracker (with its mode in ``eyetracker``), e.g. pylink's dummy mode
        (tests/test_eyetracker.py). ``quit_at_experimenter_screen``: Alt+Q there instead of the experimenter's Enter.
        """
        self.launch = launch
        if abort is not None:
            quit_part = self.blocks[abort[0] - 1]
            abort = (quit_part["SESSION_IDX"], quit_part["PART"], abort[1])
        self.abort_pending = abort
        self.aborted = False
        args = task.parse_cli_args(argv + ["--eyetracker", eyetracker])
        t = self.timing
        rng = self.p.rng

        def advance(seconds):
            t.t += seconds

        def intro_wait(*a, **k):
            advance(1.0)

        def note_screen(kind):
            last = self.gt[-1] if self.gt else {}
            self.screens.append((launch, kind, last.get("block"), last.get("part"), t.now()))

        def break_screen(*a, **k):
            note_screen("break")
            advance(1.0)

        real_experimenter_screen = task.run_et_experimenter_screen

        def experimenter_screen(*a):
            # The real screen: an Enter queued before it shows is dropped, the participant's D, J and Space are
            # ignored, and the experimenter's Enter continues.
            note_screen("experimenter")
            keys = [(key, 0) for key in EXPERIMENTER_SCREEN_KEYS]
            if quit_at_experimenter_screen:
                keys[-1] = (pygame.K_q, pygame.KMOD_LALT)

            def get(*a, **k):
                key, mod = keys.pop(0)
                return [pygame.event.Event(pygame.KEYDOWN, key=key, mod=mod, unicode="")]
            with patch.object(pygame.event, "get", side_effect=get):
                real_experimenter_screen(*a)
            if keys:
                raise RuntimeError(f"The experimenter screen closed with {len(keys)} key(s) still to come")
            advance(20.0)

        if tracker is None:
            tracker = et.SimulatedTracker(
                t.now, advance, offset_ms=TRACKER_OFFSET_MS + 1000.0 * self.p.pid + 37.0 * len(self.trackers),
                drift_ppm=TRACKER_DRIFT_PPM, seed=self.seed * 31 + self.p.pid * 7 + len(self.trackers),
                send_latency_s=TRACKER_SEND_LATENCY_S, advance_fn=advance)
        self.trackers[launch] = tracker
        operator_choices = iter(["recalibrate"] + ["continue"] * 10)   # one recalibration per launch

        cwd = os.getcwd()
        os.chdir(self.outdir)
        first_gt = len(self.gt)
        try:
            with ExitStack() as stack:
                t.install(stack, task, real_dots=True, real_motion=self.render, real_draw=self.render)
                stack.enter_context(patch.object(pygame.event, "get", side_effect=lambda *a, **k: self.event_source()))
                for name, value in (
                    ("run_ts", run_ts),
                    ("present_trial", self.wrap_present_trial(task.present_trial)),
                    ("make_trial_dots", self.wrap_make_dots(task.make_trial_dots)),
                    ("make_aid_recommendation", self.wrap_aid(task.make_aid_recommendation)),
                    ("run_single_trial", self.wrap_run_single_trial(task.run_single_trial)),
                    ("create_display_surface", self.wrap_display(task.create_display_surface)),
                    ("make_tracker", lambda *a, **k: tracker),
                    ("run_et_experimenter_screen", experimenter_screen),
                    ("run_et_operator_screen", lambda *a, **k: next(operator_choices)),
                    ("run_participant_number_screen", lambda *a: {"participant": self.p.pid}),
                    ("run_instructions", intro_wait),
                    ("run_block_instructions", intro_wait),
                    ("show_break_screen", break_screen),
                    ("wait_for_keypress", intro_wait),
                    ("press_any_key_screen", intro_wait),
                    ("show_block_complete_screen", lambda *a, **k: advance(1.0)),
                    ("run_slider_question_screen", lambda **k: rng.randint(0, 100)),
                    ("run_likert_question", lambda *a, **k: rng.randint(task.QUESTION_SCALE_MIN, task.QUESTION_SCALE_MAX)),
                    ("run_questionnaire_intro_screen", lambda **k: None),
                ):
                    stack.enter_context(patch.object(task, name, value))
                stack.enter_context(patch.object(pygame.time, "Clock", return_value=t))
                stack.enter_context(patch.object(pygame.event, "set_grab"))
                stack.enter_context(patch.object(pygame.mouse, "set_visible"))
                try:
                    task.run_experiment(args, t)
                except SystemExit:
                    pass
        finally:
            os.chdir(cwd)
        if abort is not None:
            if not self.aborted:
                raise RuntimeError("Abort was not triggered")
            for g in self.gt[first_gt:]:
                if (g["block_idx"], g["part"]) == abort[:2]:
                    g["exported"] = False                # partial part: not in the exports


def resume_launches(parts, abort_position):
    """The lab's resume after a hard quit in session part ``abort_position`` (1-based position among the
    session's parts): the quit condition again (whole, or from the quit part on with --part), then every
    later condition with one --block launch."""
    quit_part = parts[abort_position - 1]
    out = []
    if quit_part["PART"] == 1:
        out.append((["--block", quit_part["name"]], f"resumed_{quit_part['name']}"))
    else:
        for p in range(quit_part["PART"], quit_part["N_PARTS"] + 1):
            out.append((["--block", quit_part["name"], "--part", str(p)], f"resumed_{quit_part['name']}_part{p}"))
    later = [b["name"] for b in parts[abort_position:] if b["name"] != quit_part["name"]]
    for name in dict.fromkeys(later):
        out.append((["--block", name], f"resumed_{name}"))
    return out


def run_participant(pid, outdir, pilot, seed, abort, render):
    p = Participant.make(pid, seed)
    sim = SessionSimulator(p, outdir, pilot, seed, render=render)
    suffix = ["--pilot"] if pilot else []
    t0 = time.perf_counter()
    if abort:
        sim.run_launch(suffix, f"20270301_{pid:02d}0000", "first", abort=(ABORT_POSITION, ABORT_TRIAL))
        for i, (argv, name) in enumerate(resume_launches(sim.blocks, ABORT_POSITION)):
            sim.run_launch(suffix + argv, f"20270301_{pid:02d}{3 + i}000", name)
    else:
        sim.run_launch(suffix, f"20270301_{pid:02d}0000", "only")
    return sim, time.perf_counter() - t0


# ---- comparison ------------------------------------------------------------------------------
def read_csv(path):
    with open(path, newline="") as f:
        return list(csv.DictReader(f))


def num(x):
    return None if x in ("", "NA", None) else float(x)


def output_rows(outdir):
    rows = {}
    for path in sorted((Path(outdir) / "output").glob("results_p*_b00_ALL.csv")):
        for r in read_csv(path):
            rows[(int(r["participant_id"]), r["run_timestamp"], r["block"], int(r["part"]), int(r["trial"]))] = r
    return rows


GT_FLOATS = ("delta", "planned_key_timestamp_s", "planned_rt_s", "expected_onset_s", "expected_rt_s", "stall_s",
             "expected_max_flip_interval_s", "fixation_onset_s", "feedback_onset_s")
GT_INTS = ("participant_id", "block_idx", "part", "trial", "block_trial_idx", "global_trial", "expected_n_ignored",
           "n_flips", "expected_n_late_flips", "n_motion_steps")


def load_ground_truth(path):
    """ground_truth.csv back as typed dicts (floats round-trip exactly through repr)."""
    out = []
    for r in read_csv(path):
        g = dict(r)
        for k in GT_FLOATS:
            g[k] = num(r[k])
        for k in GT_INTS:
            g[k] = int(r[k])
        g["exported"] = r["exported"] == "True"
        g["tracked"] = r["tracked"] == "True"
        g["expected_correct"] = r["expected_correct"] == "True"
        out.append(g)
    return out


def compare(gts, rows):
    """Every ground-truth trial vs the exported rows {(pid, run_timestamp, block, part, trial): row}."""
    problems = []
    checked = Counter()
    seen = set()
    lum = defaultdict(list)

    def bad(g, msg):
        if len(problems) < 50:
            problems.append(f"p{g['participant_id']} {g['block']} part {g['part']} t{g['trial']} "
                            f"({g['edge_case']}): {msg}")
        checked["mismatches"] += 1

    for g in gts:
        key = (g["participant_id"], g["run_timestamp"], g["block"], g["part"], g["trial"])
        r = rows.get(key)
        if not g["exported"]:
            if r is not None:
                bad(g, "partial block of an aborted launch was exported")
            checked["aborted_not_exported"] += 1
            continue
        if r is None:
            bad(g, "missing from the exports")
            continue
        seen.add(key)
        checked["rows"] += 1
        checked[g["edge_case"]] += 1
        if r["response"] != g["expected_response"]:
            bad(g, f"response {r['response']} != {g['expected_response']}")
        if r["correct"] != str(bool(g["expected_correct"])):
            bad(g, f"correct {r['correct']} != {g['expected_correct']}")
        if r["stimulus"] != g["stimulus"] or (r["aid_label"] or "") != g["aid_label"]:
            bad(g, "stimulus/aid label differ from what was shown")
        onset, ts, rt_s = num(r["stimulus_onset_s"]), num(r["response_timestamp_s"]), num(r["rt_s"])
        if abs(onset - g["expected_onset_s"]) >= TOL:
            bad(g, f"onset {onset!r} != first flip {g['expected_onset_s']!r}")
        if g["expected_response"] == "TIMEOUT":
            if rt_s is not None or ts is not None or r["response_readout_delay_s"] != "":
                bad(g, "timeout with RT/timestamp fields")
        else:
            if rt_s is None or ts is None:
                bad(g, "answered trial without RT")
            else:
                if abs(rt_s - (ts - onset)) >= TOL:
                    bad(g, "rt_s != response_timestamp_s - stimulus_onset_s")
                if abs(rt_s - g["expected_rt_s"]) >= TOL:
                    bad(g, f"rt_s {rt_s!r} != expected {g['expected_rt_s']!r}")
                if abs(rt_s - g["planned_rt_s"]) >= TOL:
                    bad(g, f"rt_s {rt_s!r} != planned {g['planned_rt_s']!r}")
                if abs(ts - g["planned_key_timestamp_s"]) >= TOL:
                    bad(g, "response timestamp != planned key timestamp")
        if int(r["n_ignored_pre_onset_keydowns"]) != g["expected_n_ignored"]:
            bad(g, f"n_ignored {r['n_ignored_pre_onset_keydowns']} != {g['expected_n_ignored']}")
        if int(r["n_late_flips"]) != g["expected_n_late_flips"]:
            bad(g, f"n_late_flips {r['n_late_flips']} != {g['expected_n_late_flips']}")
        mf = num(r["max_flip_interval_s"])
        if (mf is None) != (g["expected_max_flip_interval_s"] is None) or (
                mf is not None and abs(mf - g["expected_max_flip_interval_s"]) >= 1e-6):
            bad(g, f"max_flip_interval_s {mf} != {g['expected_max_flip_interval_s']}")
        if int(r["n_motion_steps"]) != g["n_motion_steps"]:
            bad(g, "n_motion_steps differs from update_dots calls")
        if r["display_sync"] != "dummy_driver" or num(r["display_refresh_hz"]) != SIM_REFRESH_HZ:
            bad(g, "display fields")
        if r["rt_timing_version"] != "ptb_queue_flip_v1":
            bad(g, "rt_timing_version")
        if g["edge_case"] in STALLS and g["expected_response"] != "TIMEOUT":
            if num(r["response_readout_delay_s"]) <= 0:
                bad(g, "stall without readout delay")
        if g["edge_case"] == "deadline_minus_eps":
            checked["deadline_eps_retrieved_after_deadline"] += int(
                num(r["response_readout_delay_s"]) + rt_s >= float(r["trial_deadline_s"]))
        if (int(r["block_idx"]), int(r["block_trial_idx"]), int(r["global_trial"])) != \
                (g["block_idx"], g["block_trial_idx"], g["global_trial"]):
            bad(g, f"part indices block_idx {r['block_idx']} block_trial_idx {r['block_trial_idx']} "
                   f"global_trial {r['global_trial']}")
        # eye tracking and display columns: the conditions are tracked, CALIBRATION is not (et_mode none)
        if g["tracked"]:
            checked["tracked_rows"] += 1
            if r["et_mode"] != "simulated" or r["et_trialid"] != g["et_trialid"] or \
                    not r["edf_file"].endswith(f"_b{g['block_idx']:02d}_{g['block']}_P{g['part']}.asc") or \
                    g["et_trialid"] != f"B{g['block_idx']}P{g['part']}T{g['trial']}":
                bad(g, f"eye-tracking columns {r['et_mode']} {r['et_trialid']} {r['edf_file']}")
        else:
            checked["untracked_rows"] += 1
            blank = ("edf_file", "et_trialid", "et_clock_getsecs_s", "et_clock_tracker_ms", "et_clock_gap_ms",
                     "et_onset_tracker_ms", "et_msg_max_send_ms", "et_n_msgs_in_window")
            if r["et_mode"] != "none" or any(r[k] != "" for k in blank):
                bad(g, f"CALIBRATION row not marked untracked: {r['et_mode']} {r['edf_file']!r} "
                       f"{r['et_trialid']!r} {r['et_n_msgs_in_window']!r}")
        if abs(num(r["fixation_onset_s"]) - g["fixation_onset_s"]) >= TOL or \
                abs(num(r["feedback_onset_s"]) - g["feedback_onset_s"]) >= TOL:
            bad(g, "fixation / feedback onset")
        if num(r["screen_width_px"]) != SIM_SIZE[0] or num(r["aoi_stim_w"]) is None:
            bad(g, "geometry / AOI columns")
        if num(r["stim_mean_lum"]) is None or num(r["brightness_disc_grey"]) is None:
            bad(g, "luminance columns")
        else:
            lum[r["stimulus"]].append(num(r["stim_lum_diff_pct"]))
    extra = set(rows) - seen
    for key in sorted(extra):
        problems.append(f"output row without ground truth: {key}")
    checked["unexpected_rows"] = len(extra)
    lum_summary = {k: dict(n=len(v), mean_pct=round(sum(v) / len(v), 4), min_pct=round(min(v), 4),
                           max_pct=round(max(v), 4)) for k, v in lum.items() if v}
    if lum_summary and not (lum_summary.get("BLACK", {}).get("mean_pct", 0) < 0 <
                            lum_summary.get("WHITE", {}).get("mean_pct", 0)):
        problems.append(f"V-BLACK samples should be darker than V-WHITE on average: {lum_summary}")
    return problems, dict(checked), lum_summary


# ---- tracker checks --------------------------------------------------------------------------
def trial_messages(tracker):
    """{(edf_file, trialid): [(stamp_ms, line), ...]} from the tracker's session message log."""
    out, cur, edf = {}, None, ""
    for stamp, line in tracker.messages:
        if line.startswith("DISPLAY_COORDS"):
            edf = None                                    # a new block file starts
        if line.startswith("TRIALID "):
            cur = line.split()[1]
            out.setdefault(cur, []).append([])
        if cur is not None:
            out[cur][-1].append((stamp, line))
    return out


def check_tracker_messages(sim):
    """Message time - offset vs the true event time on the tracker clock (< 1 ms, plus drift over the
    offset); et_onset_tracker_ms (clock pair) vs truth (< 0.1 ms); one message per response window."""
    rows = output_rows(sim.outdir)
    failures, worst, n = [], defaultdict(float), Counter()
    by_launch = defaultdict(list)
    for g in sim.gt:
        by_launch[g["launch"]].append(g)
    for launch, gts in by_launch.items():
        tracker = sim.trackers[launch]
        msgs = trial_messages(tracker)
        seen = Counter()
        for g in gts:
            if not g["tracked"]:
                continue                                  # CALIBRATION: nothing sent to the tracker
            tid = g["et_trialid"]
            occurrences = msgs.get(tid, [])
            if seen[tid] >= len(occurrences):
                failures.append(f"{launch} {tid}: no TRIALID")
                continue
            lines = occurrences[seen[tid]]
            seen[tid] += 1
            if not g["exported"]:
                continue
            events = dict(STIM_ONSET=g["expected_onset_s"], FIXATION_ONSET=g["fixation_onset_s"],
                          FEEDBACK_ONSET=g["feedback_onset_s"])
            if g["expected_response"] == "TIMEOUT":
                events["TIMEOUT"] = g["expected_onset_s"] + task.TRIAL_DEADLINE_MS / 1000.0
            else:
                events["RESPONSE"] = g["planned_key_timestamp_s"]
            for word, true_s in events.items():
                hits = [(st, ln) for st, ln in lines if (ln.split() + ["", ""])[1] == word]
                if len(hits) != 1:
                    failures.append(f"{launch} {tid} {word}: {len(hits)} messages")
                    continue
                stamp, line = hits[0]
                offset_ms = int(line.split()[0])
                err = (stamp - offset_ms) - tracker.tracker_ms_at(float(true_s))
                worst[word] = max(worst[word], abs(err))
                n[word] += 1
                if abs(err) >= MSG_TOL_MS + abs(offset_ms) * TRACKER_DRIFT_PPM * 1e-6:
                    failures.append(f"{launch} {tid} {word}: {err:+.3f} ms")
            r = rows[(g["participant_id"], g["run_timestamp"], g["block"], g["part"], g["trial"])]
            onset_ms = num(r["et_onset_tracker_ms"])
            err = None if onset_ms is None else onset_ms - tracker.tracker_ms_at(g["expected_onset_s"])
            worst["et_onset_tracker_ms"] = max(worst["et_onset_tracker_ms"], abs(err) if err is not None else 1e9)
            n["et_onset_tracker_ms"] += 1
            if err is None or abs(err) >= 0.1:
                failures.append(f"{launch} {tid} et_onset_tracker_ms error {err}")
            if r["et_n_msgs_in_window"] != "1":
                failures.append(f"{launch} {tid}: {r['et_n_msgs_in_window']} messages in the response window")
    return failures, {k: dict(n=n[k], max_abs_err_ms=round(worst[k], 6)) for k in sorted(n)}


def check_placement(sim):
    """No blocking tracker call may overlap a response window [onset, response or deadline]."""
    out, bad = {}, []
    for launch, tracker in sim.trackers.items():
        windows = []
        for g in sim.gt:
            if g["launch"] != launch:
                continue
            start = g["expected_onset_s"]
            end = g["planned_key_timestamp_s"] if g["expected_response"] != "TIMEOUT" else \
                start + task.TRIAL_DEADLINE_MS / 1000.0
            windows.append((start, float(end), g["et_trialid"]))
        calls = sorted(tracker.blocking_log, key=lambda c: c[1])
        for name, t0, t1 in calls:
            for start, end, tid in windows:
                if t0 < end and t1 > start:
                    bad.append(f"{launch}: {name} [{t0:.4f}, {t1:.4f}] overlaps {tid} [{start:.4f}, {end:.4f}]")
        gaps = []
        for start, end, tid in windows:
            before = [c1 for _, _, c1 in calls if c1 <= start]
            after = [c0 for _, c0, _ in calls if c0 >= end]
            if before and after:
                gaps.append(min(start - max(before), min(after) - end))
        out[launch] = dict(n_blocking_calls=len(calls), n_windows=len(windows),
                           violations=len([b for b in bad if b.startswith(launch + ":")]) +
                           len(tracker.window_violations),
                           min_clearance_ms=round(1000 * min(gaps), 3) if gaps else None,
                           calls=dict(Counter(c[0] for c in calls)))
    return bad, out


def check_tracker_setup(sim):
    """CALIBRATION is not eye-tracked and every condition part is: no tracker call between the first and the
    last CALIBRATION trial; the launch's first calibration opens the first tracked part (part 1 of the first
    condition in a full session), after the launch's one "wait for the experimenter" screen, which comes before
    that part's EDF is opened (wait, open EDF, calibrate, drift check); one EDF per
    tracked part, with unique Host PC names; and the BREAK screen once between the two parts of each condition
    run within one launch."""
    bad, stats = [], {}
    for launch, tracker in sim.trackers.items():
        gts = [g for g in sim.gt if g["launch"] == launch]
        calls = sorted(tracker.blocking_log, key=lambda c: c[1])
        cal = [g for g in gts if not g["tracked"]]
        tracked_parts = list(dict.fromkeys((g["block"], g["part"], g["block_idx"]) for g in gts if g["tracked"]))
        if cal:
            lo, hi = cal[0]["fixation_onset_s"], cal[-1]["feedback_onset_s"]
            during = [c for c in calls if c[1] < hi and c[2] > lo]
            if during:
                bad.append(f"{launch}: tracker call(s) during CALIBRATION: {[c[0] for c in during][:5]}")
            if any(line.startswith("TRIALID B1P") for _, line in tracker.messages):
                bad.append(f"{launch}: CALIBRATION trials sent to the tracker")
        names = [c[0] for c in calls if c[0] != "open_session"]
        first_tracked = next((g for g in gts if g["tracked"]), None)
        if first_tracked is not None:
            if names[:2] != ["open_block_file", "calibrate"]:
                bad.append(f"{launch}: first tracker calls {names[:3]}, expected open_block_file + calibrate")
            first_cal = next(c for c in calls if c[0] == "calibrate")
            if cal and first_cal[1] < cal[-1]["feedback_onset_s"]:
                bad.append(f"{launch}: calibration before the end of CALIBRATION")
            if first_cal[2] > first_tracked["fixation_onset_s"]:
                bad.append(f"{launch}: first calibration after the first tracked trial")
        waits = [x[4] for x in sim.screens if x[:2] == (launch, "experimenter")]
        if len(waits) != (1 if first_tracked is not None else 0):
            bad.append(f"{launch}: {len(waits)} experimenter screens for {len(tracked_parts)} tracked parts")
        elif waits:
            before = [c[0] for c in calls if c[1] < waits[0] and c[0] != "open_session"]
            if before or names[:3] != ["open_block_file", "calibrate", "drift_check"]:
                bad.append(f"{launch}: not wait screen, open EDF, calibrate, drift check "
                           f"(before the screen {before[:3]}, after it {names[:3]})")
            if cal and waits[0] < cal[-1]["feedback_onset_s"]:
                bad.append(f"{launch}: experimenter screen before the end of CALIBRATION")
        n_open = names.count("open_block_file")
        if n_open != len(tracked_parts):
            bad.append(f"{launch}: {n_open} EDFs opened for {len(tracked_parts)} tracked parts")
        breaks = [x for x in sim.screens if x[:2] == (launch, "break")]
        both = [b for b, p, _ in tracked_parts if p == 2 and (b, 1) in {(b2, p2) for b2, p2, _ in tracked_parts}]
        if [(x[2], x[3]) for x in breaks] != [(b, 1) for b in both]:
            bad.append(f"{launch}: BREAK screens {breaks} (expected after part 1 of {both})")
        stats[launch] = dict(calibration_trials=len(cal), tracked_parts=len(tracked_parts), edfs_opened=n_open,
                             calibrations=names.count("calibrate"), breaks=len(breaks),
                             experimenter_screens=len(waits),
                             first_calls=names[:2])
    return bad, stats


def write_ground_truth(sims, outdir):
    path = Path(outdir) / "ground_truth.csv"
    with path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=GT_FIELDS)
        w.writeheader()
        for sim in sims:
            for g in sim.gt:
                w.writerow({k: ("" if g.get(k) is None else g.get(k)) for k in GT_FIELDS})
    return path


def write_gaze_truth(sims, outdir):
    path = Path(outdir) / "gaze_truth.csv"
    with path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=GAZE_TRUTH_FIELDS)
        w.writeheader()
        for sim in sims:
            for tracker in sim.trackers.values():
                for t in tracker.truth:
                    row = {k: ("" if t.get(k) is None else t.get(k)) for k in GAZE_TRUTH_FIELDS}
                    row["participant_id"] = sim.p.pid
                    w.writerow(row)
    return path


def run_step(name, cmd, cwd=ROOT, timeout=1800):
    t0 = time.perf_counter()
    proc = subprocess.run([str(c) for c in cmd], cwd=cwd, capture_output=True, text=True, timeout=timeout)
    out = (proc.stdout + proc.stderr).strip()
    return {"step": name, "command": " ".join(str(c) for c in cmd), "returncode": proc.returncode,
            "seconds": round(time.perf_counter() - t0, 2), "output_tail": out[-20000:]}


def simulate(participants=DEFAULT_PARTICIPANTS, outdir="analysis_outputs/simulation", pilot=False, seed=2027,
             abort=True, render=False, run_r=True):
    outdir = Path(outdir).resolve()
    if outdir.exists():
        shutil.rmtree(outdir)
    (outdir / "output").mkdir(parents=True)
    pygame.init()
    sims, walls = [], {}
    random.seed(seed)                 # the task's own RNG (schedules, dots)
    try:
        for i, pid in enumerate(participants):
            do_abort = abort and i == len(participants) - 1
            sim, wall = run_participant(pid, outdir, pilot, seed, do_abort, render)
            sims.append(sim)
            walls[pid] = wall
    finally:
        pygame.quit()
    gt_path = write_ground_truth(sims, outdir)
    gaze_path = write_gaze_truth(sims, outdir)
    problems, checked, lum_summary = compare([g for s in sims for g in s.gt], output_rows(outdir))
    msg_failures, msg_stats, placement, setup = [], {}, {}, {}
    for sim in sims:
        mf, ms = check_tracker_messages(sim)
        msg_failures += [f"p{sim.p.pid} {x}" for x in mf]
        for k, v in ms.items():
            cur = msg_stats.setdefault(k, dict(n=0, max_abs_err_ms=0.0))
            cur["n"] += v["n"]
            cur["max_abs_err_ms"] = max(cur["max_abs_err_ms"], v["max_abs_err_ms"])
        pb, pstats = check_placement(sim)
        problems += [f"p{sim.p.pid} placement: {x}" for x in pb[:20]]
        for launch, st in pstats.items():
            placement[f"p{sim.p.pid}:{launch}"] = st
        sb, sstats = check_tracker_setup(sim)
        problems += [f"p{sim.p.pid} tracker set-up: {x}" for x in sb[:20]]
        for launch, st in sstats.items():
            setup[f"p{sim.p.pid}:{launch}"] = st
    problems += msg_failures[:30]

    rscript = shutil.which("Rscript")
    steps = []
    if run_r and rscript:
        data = outdir / "data"
        dmc = outdir / "dmc"
        pilot_flag = ["--include-pilot"] if pilot else []
        steps.append(run_step("collate", [rscript, ROOT / "collate_data.R", outdir / "output", data, *pilot_flag]))
        steps.append(run_step("validate_collated_data", [
            rscript, ROOT / "tests/validate_collated_data.R", data, "--allow-dummy-display",
            "--allow-no-eyetracker", "--expect-participants", str(len(participants)),
            *(["--expect-pilot"] if pilot else [])]))
        prep = run_step("prepare_dmc_trials", [sys.executable, ROOT / "analysis/prepare_dmc_trials.py",
                                               "--data", data, "--out", dmc, *pilot_flag])
        steps.append(prep)
        snapshot = prep["output_tail"].strip().splitlines()[-1] if prep["returncode"] == 0 else dmc
        steps.append(run_step("check_dmc_input", [rscript, ROOT / "analysis/check_dmc_input.R", snapshot]))
        steps.append(run_step("check_linear_models", [
            rscript, ROOT / "analysis/check_linear_models.R", data,
            *(["--expect-pilot"] if pilot else ["--assert-simulated-directions"])]))
        steps.append(run_step("gaze_measures", [sys.executable, ROOT / "analysis/gaze_measures.py",
                                                "--data", data, "--asc-dir", outdir / "output",
                                                "--out", outdir / "gaze" / "gaze_measures.csv",
                                                "--compare-truth", gaze_path, *pilot_flag]))
    elif run_r:
        problems.append("Rscript not found: collation and R checks not run")

    n_trials = sum(len(s.gt) for s in sims)
    report = {
        "passed": not problems and all(s["returncode"] == 0 for s in steps)
                  and all(p["violations"] == 0 for p in placement.values()),
        "participants": list(participants),
        "pilot": pilot,
        "seed": seed,
        "render": render,
        "simulated_refresh_hz": SIM_REFRESH_HZ,
        "screen": list(SIM_SIZE),
        "aborted_and_resumed": [participants[-1]] if abort else [],
        "trials_simulated": n_trials,
        "checks": checked,
        "stim_lum_diff_pct_by_stimulus": lum_summary,
        "tracker_messages": dict(failures=len(msg_failures), tolerance_ms=MSG_TOL_MS, by_event=msg_stats),
        "placement": placement,
        "tracker_setup": setup,
        "problems": problems,
        "participant_parameters": [
            {"pid": s.p.pid, "alpha": s.p.alpha, "beta": s.p.beta, "lapse": s.p.lapse} for s in sims],
        "wall_seconds_per_participant": {str(k): round(v, 2) for k, v in walls.items()},
        "wall_ms_per_trial": round(1000 * sum(walls.values()) / max(1, n_trials), 3),
        "ground_truth": str(gt_path),
        "gaze_truth": str(gaze_path),
        "steps": steps,
    }
    (outdir / "simulation_report.json").write_text(json.dumps(report, indent=2, default=str) + "\n")
    return report


def print_summary(report):
    print("\n=== Simulation summary ===")
    print(f"participants {report['participants']} (pilot={report['pilot']}), trials {report['trials_simulated']}, "
          f"wall {report['wall_seconds_per_participant']} s ({report['wall_ms_per_trial']} ms/trial)")
    for k, v in sorted(report["checks"].items()):
        print(f"  {k:<40} {v}")
    print(f"stim_lum_diff_pct by stimulus: {report['stim_lum_diff_pct_by_stimulus']}")
    print("[TRACKER] message time - offset vs true event time (tracker clock):")
    for k, v in report["tracker_messages"]["by_event"].items():
        print(f"  {k:<22} n={v['n']:<6} max |err| {v['max_abs_err_ms']:.4f} ms")
    for name, p in report["placement"].items():
        print(f"[PLACEMENT] {name}: {p['n_blocking_calls']} blocking calls, {p['n_windows']} windows, "
              f"{p['violations']} violations, min clearance {p['min_clearance_ms']} ms")
    for name, p in report["tracker_setup"].items():
        print(f"[SET-UP] {name}: {p['calibration_trials']} untracked CALIBRATION trials, {p['tracked_parts']} "
              f"tracked parts, {p['edfs_opened']} EDFs, {p['calibrations']} calibration(s), {p['breaks']} break(s), {p['experimenter_screens']} experimenter screen(s); "
              f"first calls {p['first_calls']}")
    for s in report["steps"]:
        print(f"  [{'PASS' if s['returncode'] == 0 else 'FAIL'}] {s['step']} ({s['seconds']} s)")
        if s["returncode"] != 0:
            print("      " + s["output_tail"][-3000:].replace("\n", "\n      "))
    for p in report["problems"][:20]:
        print("  PROBLEM:", p)
    print("PASS" if report["passed"] else "FAIL")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--participants", type=int, nargs="+", default=list(DEFAULT_PARTICIPANTS))
    parser.add_argument("--outdir", type=Path, default=Path("analysis_outputs/simulation"))
    parser.add_argument("--pilot", action="store_true", help="Pilot-length sessions (quick).")
    parser.add_argument("--seed", type=int, default=2027)
    parser.add_argument("--no-abort", action="store_true", help="Do not quit-and-resume the last participant.")
    parser.add_argument("--render", action="store_true",
                        help="Also run the real dot motion and frame drawing (slower; checks render cost).")
    parser.add_argument("--no-chain", action="store_true", help="Skip collation and the R / analysis checks.")
    args = parser.parse_args(argv)
    report = simulate(args.participants, args.outdir, pilot=args.pilot, seed=args.seed, abort=not args.no_abort,
                      render=args.render, run_r=not args.no_chain)
    print_summary(report)
    print(f"Report: {Path(args.outdir).resolve() / 'simulation_report.json'}")
    return 0 if report["passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
