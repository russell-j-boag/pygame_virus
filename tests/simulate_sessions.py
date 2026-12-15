"""Simulated participants through the real virus task code, then the whole data chain.

Each participant runs complete launches of ``run_experiment`` (CALIBRATION ->
MANUAL, SHARED, INDEPENDENT and COMPLEMENTARY in the participant's order) under
the SDL dummy driver. The first participant answers the propensity items in a
separate --propensity launch, the others at the start of the session. The
native keyboard, pygame clock and display are replaced by VsyncFakeTiming
(tests/fake_timing.py): frames are locked to a simulated 60 Hz vblank (the lab
monitors) and key events carry their own timestamps on the RT clock.

Participant model (seeded): in aided blocks the participant follows the aid with
a probability that depends on condition x difficulty (FOLLOW); otherwise the
answer is correct with the Weibull probability at the trial's actual dot
imbalance, using the participant's own psychometric function (so the QUEST+
calibration has something real to find). RT = 0.25 s + lognormal (median
~1.0 s hard, ~0.8 s easy).

Edge cases are injected at fixed rates (EDGE_RATES, at least MIN_PER_LABEL
each per participant) and logged in ground_truth.csv. One participant (the
last) is hard-quit (Alt+Q) in the second run of their third condition and
resumed with --start-block at that condition, as the interactive pilot does.

Then: every output row is compared with ground truth, collate_data.R builds
<outdir>/data, and the data contract (tests/validate_collated_data.R), DMC
input (analysis/prepare_dmc_trials.py + analysis/check_dmc_input.R) and
linear-model checks (analysis/check_linear_models.R) run on it.

  python tests/simulate_sessions.py --pilot --outdir /tmp/sim_pilot
  python tests/simulate_sessions.py --outdir /tmp/sim_full          # full length

Writes <outdir>/ground_truth.csv and <outdir>/simulation_report.json; exit 1
if anything fails.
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
import shutil
import subprocess
import sys
import time
from unittest.mock import patch

os.environ["SDL_VIDEODRIVER"] = "dummy"
os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
ROOT = Path(__file__).resolve().parents[1]
for path in (ROOT / "python", ROOT / "tests"):
    if str(path) not in sys.path:
        sys.path.insert(0, str(path))

import numpy as np  # noqa: E402
import pygame  # noqa: E402
import display_timing as dt  # noqa: E402
import questplus_np as q  # noqa: E402
import virus_task as task  # noqa: E402
from fake_timing import VsyncFakeTiming  # noqa: E402

SIM_REFRESH_HZ = 60.0
DRAW_S = 0.004
# Participants 1-4: the first Latin square, so each condition comes first once and each
# key x colour combination occurs once.
DEFAULT_PARTICIPANTS = (1, 2, 3, 4)
ABORT_SESSION_IDX, ABORT_TRIAL_IN_RUN = 4, 4   # third condition; 4th trial of its second run
RT_SHIFT_S = 0.25
RT_SIGMA = 0.45
RT_SCALE = {"hard": 0.75, "easy": 0.55}       # median RT = shift + scale
FOLLOW = {                                     # P(follow aid) by condition x difficulty
    ("complementary", "hard"): 0.70, ("complementary", "easy"): 0.20,
    ("independent", "hard"): 0.50, ("independent", "easy"): 0.20,
    ("shared", "hard"): 0.30, ("shared", "easy"): 0.20,
}
EDGE_RATES = {
    "pre_onset": .02, "held_across_onset": .01, "double_press": .02,
    "stall_8ms": .01, "stall_20ms": .01, "stall_50ms": .01,
    "at_onset": .005, "fast": .015, "deadline_minus_eps": .005,
    "at_deadline": .005, "after_deadline": .005, "timeout": .01,
}
MIN_PER_LABEL = 2
STALLS = {"stall_8ms": .008, "stall_20ms": .020, "stall_50ms": .050}
TOL = 1e-9
GT_FIELDS = (
    "participant_id", "launch", "run_timestamp", "block", "trial", "global_trial", "edge_case",
    "condition", "run_idx", "difficulty", "border_colour", "stimulus", "delta", "aid_label", "followed_aid", "chosen", "planned_key",
    "planned_key_timestamp_s", "planned_rt_s", "expected_onset_s", "expected_rt_s", "expected_response",
    "expected_correct", "expected_n_ignored", "stall_s", "n_flips", "expected_n_late_flips",
    "expected_max_flip_interval_s", "n_motion_steps", "exported",
)


@dataclasses.dataclass
class Participant:
    pid: int
    alpha: float
    beta: float
    lapse: float
    rng: np.random.Generator

    @classmethod
    def make(cls, pid, seed):
        rng = np.random.default_rng([seed, pid])
        return cls(pid, alpha=float(rng.uniform(.022, .035)), beta=float(rng.uniform(1.6, 2.6)),
                   lapse=float(rng.uniform(0, .02)), rng=rng)

    def p_correct(self, delta):
        return float(q.weibull_pc(delta, self.alpha, self.beta, self.lapse))

    def rt(self, difficulty):
        return RT_SHIFT_S + RT_SCALE[difficulty] * float(np.exp(self.rng.normal(0, RT_SIGMA)))


def assign_edge_cases(n_trials, rng):
    """{global_trial: label} with each label's count = max(MIN_PER_LABEL, round(rate * n))."""
    labels = []
    for label, rate in EDGE_RATES.items():
        labels += [label] * max(MIN_PER_LABEL, int(round(rate * n_trials)))
    picks = rng.choice(np.arange(1, n_trials + 1), size=len(labels), replace=False)
    return dict(zip((int(x) for x in picks), labels))


class SessionSimulator:
    def __init__(self, participant, outdir, pilot, render=False):
        self.p = participant
        self.outdir = Path(outdir)
        self.pilot = pilot
        self.render = render
        blocks = task.build_blocks_for_participant(participant.pid, pilot=pilot)
        self.n_session = sum(b["N_TRIALS"] for b in blocks)
        self.edges = assign_edge_cases(self.n_session, participant.rng)
        self.timing = VsyncFakeTiming(refresh_hz=SIM_REFRESH_HZ, draw_s=DRAW_S)
        self.timing.planner = self.plan_trial
        self.gt = []
        self.ctx = {}
        self.qp_times = []
        self.qp_update_times = []
        self.qp_inside_window = 0
        self.launch = None
        self.abort_pending = None

    # ---- capture what the real task generated -------------------------------------------
    def wrap_present_trial(self, original):
        def present_trial(screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
                          trials_left, trial_number, timing, responses):
            self.ctx.update(block_cfg=block_cfg, plan=block_state["trial_plan"][trial_number - 1],
                            trial=trial_number, keymap=keymap, aid_label=None)
            return original(screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
                            trials_left, trial_number, timing, responses)
        return present_trial

    def wrap_make_dots(self, original):
        def make_trial_dots(n, prop, center, radius):
            dots, n_black, n_white = original(n, prop, center, radius)
            self.ctx.update(stimulus="BLACK" if n_black > n_white else "WHITE",
                            delta=abs(n_black - n_white) / (2.0 * (n_black + n_white)))
            return dots, n_black, n_white
        return make_trial_dots

    def wrap_aid(self, original):
        def make_aid_recommendation(stimulus, planned):
            label, correct = original(stimulus, planned)
            self.ctx["aid_label"] = label
            return label, correct
        return make_aid_recommendation

    def wrap_run_single_trial(self, original):
        def run_single_trial(*args):
            # (screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
            #  trials_left, trial_number, global_trial_index, run_timestamp, timing)
            self.ctx = {"global_trial": args[10], "run_timestamp": args[11]}
            if self.abort_pending == (args[6]["name"], args[9]):
                self.ctx["abort"] = True
            row = original(*args)
            self.finish_trial(row)
            return row
        return run_single_trial

    def wrap_questplus(self, original):
        def make_calibration_questplus(prior_file=None, seed=None):
            qp = original(prior_file=prior_file, seed=seed)
            next_stim, update = qp.next_stim, qp.update
            def timed_next():
                self.qp_inside_window += int(self.timing.active)
                t0 = time.perf_counter()
                value = next_stim()
                self.qp_times.append(time.perf_counter() - t0)
                return value
            def timed_update(*a, **k):
                self.qp_inside_window += int(self.timing.active)
                t0 = time.perf_counter()
                value = update(*a, **k)
                self.qp_update_times.append(time.perf_counter() - t0)
                return value
            qp.next_stim, qp.update = timed_next, timed_update
            return qp
        return make_calibration_questplus

    def wrap_display(self, original):
        def create_display_surface(allow_no_vsync=False):
            screen, info = original(allow_no_vsync=allow_no_vsync)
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
        cfg, plan = c["block_cfg"], c["plan"]
        label = self.edges.get(c["global_trial"], "normal")
        difficulty = plan["difficulty"] if plan["difficulty"] in ("hard", "easy") else (
            "hard" if c["delta"] < 0.04 else "easy")
        followed = None
        if task.is_aided_block(cfg):
            followed = bool(self.p.rng.random() < FOLLOW[(cfg["CONDITION"], difficulty)])
        if followed:
            chosen = c["aid_label"]
        else:
            own_correct = self.p.rng.random() < self.p.p_correct(c["delta"])
            chosen = c["stimulus"] if own_correct else ("WHITE" if c["stimulus"] == "BLACK" else "BLACK")
        km = c["keymap"]
        key = km["key_black_name"] if chosen == "BLACK" else km["key_white_name"]
        other = km["key_white_name"] if chosen == "BLACK" else km["key_black_name"]
        deadline = cfg["TRIAL_DEADLINE_MS"] / 1000.0
        rt = min(self.p.rt(difficulty), 4.5)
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
            rt = round(float(self.p.rng.uniform(0.05, 0.19)), 3) + 0.0005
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
            trial=c["trial"], global_trial=c["global_trial"], edge_case=label, difficulty=plan["difficulty"],
            condition=cfg["CONDITION"] or "", run_idx=plan.get("run_idx", ""), stimulus=c["stimulus"], delta=c["delta"], aid_label=c["aid_label"] or "",
            followed_aid="" if followed is None else followed, chosen=chosen,
            planned_key="" if planned_ts is None else key, planned_key_timestamp_s=planned_ts, planned_rt_s=rt,
            expected_onset_s=w.onset_s,
            expected_rt_s=None if response == "TIMEOUT" else planned_ts - w.onset_s,
            expected_response=response, expected_correct=response == c["stimulus"],
            expected_n_ignored=n_ignored, stall_s=timing.stall_s,
        )

    def finish_trial(self, row):
        t = self.timing
        g = self.ctx["gt"]
        t.stall_s = 0.0
        drawn = set(t.borders)                                   # border on this trial's frames
        t.borders.clear()
        names = {rgb: name for name, rgb in task.RUN_BORDER_COLOURS}
        frames_per_flip = math.ceil((DRAW_S + g["stall_s"]) / t.period - 1e-9)
        n_intervals = len(t.flips) - 1
        g.update(
            expected_onset_s=t.flips[0],                         # first flip after the queue opened
            n_flips=len(t.flips),
            expected_n_late_flips=n_intervals if frames_per_flip > 1 else 0,
            expected_max_flip_interval_s=frames_per_flip * t.period if n_intervals > 0 else None,
            n_motion_steps=t.motion_steps,
            border_colour="|".join(sorted(names[b] if b else "" for b in drawn)),
            exported=True,
        )
        self.gt.append(g)

    # ---- launches --------------------------------------------------------------------------
    def run_launch(self, argv, run_ts, launch, abort=None):
        self.launch = launch
        self.abort_pending = abort
        self.aborted = False
        args = task.parse_cli_args(argv)
        t = self.timing
        rng = self.p.rng

        def advance(seconds):
            t.t += seconds

        def intro_wait(*a, **k):
            advance(1.0)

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
                    ("make_calibration_questplus", self.wrap_questplus(task.make_calibration_questplus)),
                    ("create_display_surface", self.wrap_display(task.create_display_surface)),
                    ("run_participant_number_screen", lambda *a: {"participant": self.p.pid}),
                    ("run_instructions", intro_wait),
                    ("run_block_instructions", intro_wait),
                    ("wait_for_keypress", intro_wait),
                    ("press_any_key_screen", intro_wait),
                    ("fixation_cross_screen", lambda screen, clock, ms: advance(ms / 1000.0)),
                    ("show_feedback_screen", lambda **k: advance(0.6)),
                    ("show_block_complete_screen", lambda *a, **k: advance(1.0)),
                    ("run_slider_question_screen", lambda **k: int(rng.integers(0, 101))),
                    ("run_likert_question", lambda *a, **k: int(rng.integers(
                        task.QUESTION_SCALE_MIN, task.QUESTION_SCALE_MAX + 1))),
                    ("run_questionnaire_intro_screen", lambda *a, **k: None),
                ):
                    stack.enter_context(patch.object(task, name, value))
                stack.enter_context(patch.object(pygame.time, "Clock", return_value=t))
                stack.enter_context(patch.object(pygame.event, "set_grab"))
                stack.enter_context(patch.object(pygame.mouse, "set_visible"))
                try:
                    if args.propensity:
                        task.run_propensity_only(args)
                    else:
                        task.run_experiment(args, t)
                except SystemExit:
                    pass
        finally:
            os.chdir(cwd)
            task.set_active_border(None)
        if abort is not None:
            if not self.aborted:
                raise RuntimeError("Abort was not triggered")
            for g in self.gt[first_gt:]:
                if g["block"] == abort[0]:
                    g["exported"] = False                # partial block: only in its own block file


def abort_point(pid, pilot):
    """(block name, trial) at which the quit-and-resume participant quits."""
    block = task.build_blocks_for_participant(pid, pilot=pilot)[ABORT_SESSION_IDX - 1]
    return block["name"], block["RUN_N_TRIALS"] + ABORT_TRIAL_IN_RUN


def run_participant(pid, outdir, pilot, seed, abort, render, separate_propensity=False):
    p = Participant.make(pid, seed)
    sim = SessionSimulator(p, outdir, pilot, render=render)
    suffix = ["--pilot"] if pilot else []
    t0 = time.perf_counter()
    stamp = f"202703{1 + pid // 24:02d}_{pid % 24:02d}"
    if separate_propensity:
        sim.run_launch(suffix + ["--propensity"], f"{stamp}0000", "propensity")
    if abort:
        point = abort_point(pid, pilot)
        sim.run_launch(suffix, f"{stamp}1000", "first", abort=point)
        sim.run_launch(suffix + ["--start-block", point[0]], f"{stamp}3000", "resumed")
    else:
        sim.run_launch(suffix, f"{stamp}1000", "only")
    wall = time.perf_counter() - t0
    return sim, wall


# ---- comparison ------------------------------------------------------------------------------
def read_csv(path):
    with open(path, newline="") as f:
        return list(csv.DictReader(f))


def num(x):
    return None if x in ("", "NA", None) else float(x)


def compare(sims, outdir):
    rows = {}
    for path in sorted((Path(outdir) / "output").glob("results_p*_b00_ALL.csv")):
        for r in read_csv(path):
            rows[(int(r["participant_id"]), r["run_timestamp"], r["block"], int(r["trial"]))] = r
    problems = []
    checked = Counter()
    seen = set()

    def bad(g, msg):
        if len(problems) < 50:
            problems.append(f"p{g['participant_id']} {g['block']} t{g['trial']} ({g['edge_case']}): {msg}")
        checked["mismatches"] += 1

    # Partial blocks of an aborted launch: their own file holds every finished run.
    partial = {}
    for path in sorted((Path(outdir) / "output").glob("results_p*_b0[1-9]_*.csv")):
        if path.stem.split("_")[-1] in task.SESSION_BLOCK_NAMES:
            for r in read_csv(path):
                partial[(int(r["participant_id"]), r["run_timestamp"], r["block"], int(r["trial"]))] = r

    for sim in sims:
        for g in sim.gt:
            key = (g["participant_id"], g["run_timestamp"], g["block"], g["trial"])
            r = rows.get(key)
            if not g["exported"]:
                if r is not None:
                    bad(g, "partial block of an aborted launch was exported")
                checked["aborted_not_exported"] += 1
                saved = partial.get(key)
                if (saved is not None) != (g["run_idx"] == 1):
                    bad(g, "the aborted block's own file should hold its finished run and nothing else")
                checked["aborted_run_saved_in_block_file"] += saved is not None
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
            if (r["condition"], r["run_idx"], r["difficulty"]) != (
                    g["condition"], str(g["run_idx"]), g["difficulty"]):
                bad(g, "condition/run/difficulty differ from the trial's plan")
            if r["border_colour"] != g["border_colour"]:
                bad(g, f"border {r['border_colour']!r} != border drawn {g['border_colour']!r}")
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
            if g["edge_case"] in ("stall_8ms", "stall_20ms", "stall_50ms") and g["expected_response"] != "TIMEOUT":
                if num(r["response_readout_delay_s"]) <= 0:
                    bad(g, "stall without readout delay")
            if g["edge_case"] == "deadline_minus_eps":
                checked["deadline_eps_retrieved_after_deadline"] += int(
                    num(r["response_readout_delay_s"]) + rt_s >= float(r["trial_deadline_s"]))
    extra = set(rows) - seen
    for key in sorted(extra):
        problems.append(f"output row without ground truth: {key}")
    checked["unexpected_rows"] = len(extra)
    return problems, dict(checked)


def write_ground_truth(sims, outdir):
    path = Path(outdir) / "ground_truth.csv"
    with path.open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=GT_FIELDS)
        w.writeheader()
        for sim in sims:
            for g in sim.gt:
                w.writerow({k: ("" if g.get(k) is None else g.get(k)) for k in GT_FIELDS})
    return path


def run_step(name, cmd, cwd=ROOT, timeout=900):
    t0 = time.perf_counter()
    proc = subprocess.run([str(c) for c in cmd], cwd=cwd, capture_output=True, text=True, timeout=timeout)
    out = (proc.stdout + proc.stderr).strip()
    return {"step": name, "command": " ".join(str(c) for c in cmd), "returncode": proc.returncode,
            "seconds": round(time.perf_counter() - t0, 2), "output_tail": out[-6000:]}


def simulate(participants=DEFAULT_PARTICIPANTS, outdir="simulation_output", pilot=False, seed=2027, abort=True,
             render=False, run_r=True):
    outdir = Path(outdir).resolve()
    if outdir.exists():
        shutil.rmtree(outdir)
    (outdir / "output").mkdir(parents=True)
    pygame.init()
    sims, walls = [], {}
    try:
        for i, pid in enumerate(participants):
            do_abort = abort and i == len(participants) - 1
            sim, wall = run_participant(pid, outdir, pilot, seed, do_abort, render,
                                        separate_propensity=(i == 0))
            sims.append(sim)
            walls[pid] = wall
    finally:
        pygame.quit()
    gt_path = write_ground_truth(sims, outdir)
    problems, checked = compare(sims, outdir)

    rscript = shutil.which("Rscript")
    steps = []
    if run_r and rscript:
        data = outdir / "data"
        dmc = outdir / "dmc"
        pilot_flag = ["--include-pilot"] if pilot else []
        steps.append(run_step("collate", [rscript, ROOT / "collate_data.R", outdir / "output", data, *pilot_flag]))
        steps.append(run_step("validate_collated_data", [rscript, ROOT / "tests/validate_collated_data.R", data,
                                                         "--allow-dummy-display", *(["--expect-pilot"] if pilot else [])]))
        steps.append(run_step("prepare_dmc_trials", [sys.executable, ROOT / "analysis/prepare_dmc_trials.py",
                                                     "--input", data, "--output", dmc, *pilot_flag]))
        steps.append(run_step("check_dmc_input", [rscript, ROOT / "analysis/check_dmc_input.R", dmc / "trials.csv"]))
        steps.append(run_step("check_linear_models", [rscript, ROOT / "analysis/check_linear_models.R", data,
                                                      *(["--report-only"] if pilot else [])]))
    elif run_r:
        problems.append("Rscript not found: collation and R checks not run")

    qp = [x for s in sims for x in s.qp_times]
    qpu = [x for s in sims for x in s.qp_update_times]
    n_trials = sum(len(s.gt) for s in sims)
    report = {
        "passed": not problems and all(s["returncode"] == 0 for s in steps),
        "participants": list(participants),
        "pilot": pilot,
        "seed": seed,
        "render": render,
        "simulated_refresh_hz": SIM_REFRESH_HZ,
        "aborted_and_resumed": [participants[-1]] if abort else [],
        "trials_simulated": n_trials,
        "checks": checked,
        "problems": problems,
        "participant_parameters": [
            {"pid": s.p.pid, "alpha": s.p.alpha, "beta": s.p.beta, "lapse": s.p.lapse} for s in sims],
        "wall_seconds_per_participant": {str(k): round(v, 2) for k, v in walls.items()},
        "wall_ms_per_trial": round(1000 * sum(walls.values()) / max(1, n_trials), 3),
        "questplus_next_stim": {
            "selection": task.QP_SELECTION,
            "n_calls": len(qp),
            "mean_ms": round(1000 * float(np.mean(qp)), 3) if qp else None,
            "p95_ms": round(1000 * float(np.percentile(qp, 95)), 3) if qp else None,
            "max_ms": round(1000 * float(np.max(qp)), 3) if qp else None,
            "update_mean_ms": round(1000 * float(np.mean(qpu)), 3) if qpu else None,
            "update_max_ms": round(1000 * float(np.max(qpu)), 3) if qpu else None,
            "calls_inside_response_window": sum(s.qp_inside_window for s in sims),
            "placement": "update + next_stim run in run_single_trial after the native queue stops and after "
                         "feedback, i.e. before the next trial's queue opens and its first flip",
        },
        "ground_truth": str(gt_path),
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
    qp = report["questplus_next_stim"]
    print(f"QUEST+ next_stim ({qp['selection']}): n={qp['n_calls']}, mean {qp['mean_ms']} ms, p95 {qp['p95_ms']} ms, "
          f"max {qp['max_ms']} ms; update mean {qp['update_mean_ms']} ms; "
          f"calls inside response window: {qp['calls_inside_response_window']}")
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
    args = parser.parse_args(argv)
    report = simulate(args.participants, args.outdir, pilot=args.pilot, seed=args.seed, abort=not args.no_abort,
                      render=args.render)
    print_summary(report)
    print(f"Report: {Path(args.outdir).resolve() / 'simulation_report.json'}")
    return 0 if report["passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
