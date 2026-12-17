"""
Random Dot Classification (Bartlett & McCarley–style): human-aid error complementarity.

Session: propensity-to-trust items -> QUEST+ calibration (hard = 65%, easy = 95%
unaided accuracy) -> four counterbalanced conditions of 400 trials (manual, and
an aid whose errors are shared with, independent of or complementary to human
errors), each in alternating hard and easy runs of 50 marked by a coloured
border. See README.md.

Keys:
- D/J = classify as V-BLACK or V-WHITE, counterbalanced by participant
- Option/Alt + Q = hard quit
- ESC = quit from final completion screen
"""

import argparse
import csv
import itertools
import sys
import random
import math
import os
import pygame
import time

if __package__:
    from .response_timing import AUDIT_FIELDS, PsychtoolboxKeyboard, TimingError
    from . import questplus_np
    from . import display_timing
else:
    from response_timing import AUDIT_FIELDS, PsychtoolboxKeyboard, TimingError
    import questplus_np
    import display_timing
from datetime import datetime
from typing import Any, Dict

import numpy as np

# -----------------------------
# Run start time
# -----------------------------
run_ts = int(time.time())   # unix format
run_ts = datetime.fromtimestamp(run_ts).strftime("%Y%m%d_%H%M%S")

# =============================================================================
# Complementarity design (Semester 1 2027)
# =============================================================================
# Session: CALIBRATION (QUEST+) -> MANUAL, SHARED, INDEPENDENT, COMPLEMENTARY
# in counterbalanced order, 400 trials each.
# Calibration estimates each participant's psychometric function and inverts it
# at 65% (hard) and 95% (easy) unaided accuracy. Every later trial uses one of
# those two fixed stimulus strengths (no trial-wise jitter).
#
# Each condition is 8 runs of 50 trials, alternating hard and easy. A blue or
# orange border marks the run's difficulty in every condition, MANUAL included.
# Participants are told that the two colours differ in difficulty and that the
# aid's accuracy may differ between them, but not which colour is harder.
#
# The aided conditions differ only in where the aid's errors fall. Aid accuracy
# (hard, easy):
#   shared         .65 / .95  (aid errs where people err)
#   independent    .80 / .80
#   complementary  .95 / .65  (aid errs where people are right)
# The aid is 80% correct overall in each. Counts are exact per condition (e.g.
# shared hard runs have 33, 32, 33 and 32 of 50 aid-correct trials = 130/200).

TRIAL_DEADLINE_MS = 5000          # one deadline throughout (matches the prior data)

HARD_TARGET_ACCURACY = 0.65
EASY_TARGET_ACCURACY = 0.95
DIFFICULTY_LEVELS = ("hard", "easy")

# QUEST+ calibration
CALIBRATION_WARMUP_TRIALS = 20     # easy practice trials, excluded from the fit
CALIBRATION_FIT_TRIALS = 380       # QUEST+ trials used for the fit
CALIBRATION_WARMUP_DELTA_RANGE = (0.20, 0.08)   # descending easy deltas during warm-up
QP_SELECTION = "target_variance"   # chosen by calibration_sim ("min_entropy" = QUEST+ default)
QP_N_BEST = 3                      # random choice among the n best stimuli
QP_PRIOR_FILE = os.path.join(os.path.dirname(os.path.abspath(__file__)), "calibration_prior.json")

# Fallback stimulus strengths when no calibration exists for a participant
# (population medians from calibration_sim/fit_prior.py). Always flagged in the data.
FALLBACK_DELTA_HARD = 60 / 3600    # ~0.0167
FALLBACK_DELTA_EASY = 288 / 3600   # 0.08

RUNS_PER_BLOCK = 8                 # alternating hard/easy runs in each condition
RUN_N_TRIALS = 50
CONDITION_N_TRIALS = RUNS_PER_BLOCK * RUN_N_TRIALS

MAIN_BLOCK_NAMES = ("MANUAL", "SHARED", "INDEPENDENT", "COMPLEMENTARY")
AIDED_BLOCK_NAMES = ("SHARED", "INDEPENDENT", "COMPLEMENTARY")
CONDITION_BY_BLOCK = {name: name.lower() for name in MAIN_BLOCK_NAMES}   # data column `condition`
AID_ACCURACY = {
    # condition: aid accuracy on (hard, easy) trials
    "shared": (0.65, 0.95),
    "independent": (0.80, 0.80),
    "complementary": (0.95, 0.65),
}

# Okabe-Ito sky blue and vermillion: easy to tell apart under simulated
# protanopia, deuteranopia and tritanopia (worst case 52 dE2000, against 12 for
# blue and bluish green). Vermillion is near the INCORRECT feedback hue; the
# feedback words sit on a dark panel. The data use these names; participants see
# them called blue and orange (RUN_BORDER_LABELS).
RUN_BORDER_COLOURS = (
    ("skyblue", (86, 180, 233)),
    ("vermillion", (213, 94, 0)),
)
RUN_BORDER_LABELS = {"skyblue": "blue", "vermillion": "orange"}
RUN_BORDER_WIDTH_BASE = 14

POSTBLOCK_TRUST_ON = True          # 6-item trust questionnaire after every aided block

# Pilot mode (--pilot): short session for end-to-end checks; files and the
# run_timestamp field are suffixed with _PILOT. Runs of 10 keep the aid's
# accuracies exact (26/40 = 65%, 32/40 = 80%, 38/40 = 95%).
PILOT_SETTINGS = {
    "CALIBRATION_WARMUP_TRIALS": 10,
    "CALIBRATION_FIT_TRIALS": 50,
    "RUN_N_TRIALS": 10,
}
PILOT_SUFFIX = "_PILOT"

# ---------------- Counterbalancing ----------------------------------------
# 48-participant cycle = 24 condition orders x 2. The orders are six consecutive
# 4-row Latin squares (left cosets of the Klein four-group), as in
# pygame_aid_confidence, so every 4 participants are position-balanced.
#   keys       alternate from row to row, reversed in the second 24 rows
#              (each order is used once with each key mapping)
#   colours    change every 2 rows, starting with mapping 2 in squares 2-4, so
#              every 4 participants have each key x colour combination once
#   first run  the four blocks of a session start easy-hard-hard-easy or
#              hard-easy-easy-hard, so two conditions start hard and two easy.
#              The pattern follows the key mapping in squares 1-3 and opposes
#              it in squares 4-6.
# Over 48 rows, starting difficulty is balanced against condition, position,
# keys and colours, and within condition x position x keys and condition x
# position x colours (tests/test_response_timing.py checks every one).
COUNTERBALANCE_CYCLE_N = 48
_KLEIN_FOUR = ((0, 1, 2, 3), (1, 0, 3, 2), (2, 3, 0, 1), (3, 2, 1, 0))
_COLOUR_SHIFT_BY_SQUARE = (0, 1, 1, 1, 0, 0)
_START_SHIFT_BY_SQUARE = (0, 0, 0, 1, 1, 1)
START_DIFFICULTY_PATTERNS = (
    ("easy", "hard", "hard", "easy"),
    ("hard", "easy", "easy", "hard"),
)
COLOUR_MAPPINGS = (
    {"hard": RUN_BORDER_COLOURS[0], "easy": RUN_BORDER_COLOURS[1]},
    {"hard": RUN_BORDER_COLOURS[1], "easy": RUN_BORDER_COLOURS[0]},
)


def build_condition_orders():
    orders = []
    seen = set()
    for perm in itertools.permutations(range(len(MAIN_BLOCK_NAMES))):
        if perm in seen:
            continue
        for h in _KLEIN_FOUR:
            coset_member = tuple(h[p] for p in perm)
            seen.add(coset_member)
            orders.append(tuple(MAIN_BLOCK_NAMES[i] for i in coset_member))
    return tuple(orders)


CONDITION_ORDERS = build_condition_orders()


def build_counterbalance_table():
    rows = []
    n_orders = len(CONDITION_ORDERS)
    for i in range(COUNTERBALANCE_CYCLE_N):
        order_idx = i % n_orders
        square, row_in_square = divmod(order_idx, 4)
        key_flip = (i // n_orders + i) % 2
        rows.append({
            "counterbalance_row": i + 1,
            "condition_order_idx": order_idx + 1,
            "key_flip": bool(key_flip),
            "colour_mapping_idx": (row_in_square // 2 + _COLOUR_SHIFT_BY_SQUARE[square]) % 2 + 1,
            "start_pattern_idx": (key_flip + _START_SHIFT_BY_SQUARE[square]) % 2 + 1,
        })
    return tuple(rows)


COUNTERBALANCE_TABLE = build_counterbalance_table()
if len(CONDITION_ORDERS) != 24 or len(set(CONDITION_ORDERS)) != 24:
    raise RuntimeError("Expected 24 distinct condition orders.")


def counterbalance_allocation_for_participant(participant_id: int):
    """Counterbalance row (1-based ids), block order, colours and starting difficulties."""
    row = dict(COUNTERBALANCE_TABLE[(int(participant_id) - 1) % COUNTERBALANCE_CYCLE_N])
    order = CONDITION_ORDERS[row["condition_order_idx"] - 1]
    row["block_order"] = order
    row["block_order_str"] = "|".join(order)
    row["colour_mapping"] = COLOUR_MAPPINGS[row["colour_mapping_idx"] - 1]
    row["start_difficulties"] = START_DIFFICULTY_PATTERNS[row["start_pattern_idx"] - 1]
    return row


def run_difficulty(start_difficulty, run_idx):
    """Difficulty of run ``run_idx`` (1-based): the runs alternate from the block's first one."""
    other = DIFFICULTY_LEVELS[1 - DIFFICULTY_LEVELS.index(start_difficulty)]
    return start_difficulty if run_idx % 2 == 1 else other


def _cumulative_counts(rate, n_per_run, occurrence):
    """Integer count for this occurrence such that running totals stay exact."""
    target = rate * n_per_run
    return int(math.floor(target * (occurrence + 1) + 0.5)) - int(math.floor(target * occurrence + 0.5))


def aid_correct_counts(condition, difficulty, n_trials, n_runs=RUNS_PER_BLOCK // 2):
    """Aid-correct trials in each of a condition's runs of one difficulty (exact in total)."""
    rate = AID_ACCURACY[condition][DIFFICULTY_LEVELS.index(difficulty)]
    return tuple(_cumulative_counts(rate, n_trials, occurrence) for occurrence in range(n_runs))


def _balanced_colours(n, black_first=True):
    first, second = ("BLACK", "WHITE") if black_first else ("WHITE", "BLACK")
    return [first] * ((n + 1) // 2) + [second] * (n // 2)


def build_run_schedule(condition, difficulty, occurrence, n_trials, rng=random):
    """
    Shuffled trial plan for one run: one difficulty, BLACK/WHITE balanced. In an
    aided condition, `occurrence` (0-based, among the condition's runs of this
    difficulty) sets the exact number of aid errors, which are split over BLACK
    and WHITE as evenly as possible within the run and over the condition.
    """
    def plan(stimulus, n, aid_correct):
        return [{"difficulty": difficulty, "stimulus": stimulus, "aid_correct_planned": aid_correct}
                for _ in range(n)]

    n_by_colour = {"BLACK": (n_trials + 1) // 2, "WHITE": n_trials // 2}
    if condition == "manual":
        trials = plan("BLACK", n_by_colour["BLACK"], None) + plan("WHITE", n_by_colour["WHITE"], None)
    else:
        counts = aid_correct_counts(condition, difficulty, n_trials)
        errors_before = sum(n_trials - c for c in counts[:occurrence])
        n_errors = n_trials - counts[occurrence]
        # Odd error counts give the extra error to one colour and then the other.
        odd_colour, other_colour = ("BLACK", "WHITE") if difficulty == "hard" else ("WHITE", "BLACK")
        n_odd = (errors_before + n_errors + 1) // 2 - (errors_before + 1) // 2
        errors = {odd_colour: n_odd, other_colour: n_errors - n_odd}
        trials = []
        for stimulus, n in n_by_colour.items():
            trials += plan(stimulus, n - errors[stimulus], True) + plan(stimulus, errors[stimulus], False)
    rng.shuffle(trials)
    return trials


def build_condition_schedule(condition, start_difficulty, n_trials_per_run, n_runs=RUNS_PER_BLOCK, rng=random):
    """Trial plan for one condition: n_runs alternating runs, each with its run_idx (1-based)."""
    trials = []
    for run_idx in range(1, n_runs + 1):
        run = build_run_schedule(condition, run_difficulty(start_difficulty, run_idx), (run_idx - 1) // 2,
                                 n_trials_per_run, rng=rng)
        for item in run:
            item["run_idx"] = run_idx
        trials += run
    return trials


def build_calibration_colours(n_trials, rng=random):
    colours = _balanced_colours(n_trials, black_first=rng.random() < 0.5)
    rng.shuffle(colours)
    return colours


def calibration_warmup_deltas(n_warmup):
    if n_warmup <= 0:
        return []
    hi, lo = CALIBRATION_WARMUP_DELTA_RANGE
    if n_warmup == 1:
        values = [hi]
    else:
        values = [hi + (lo - hi) * i / (n_warmup - 1) for i in range(n_warmup)]
    return [max(1, int(round(v * N_DOTS))) / float(N_DOTS) for v in values]


# ---------------- Block templates -----------------------------------------
BLOCK_DEFAULTS = {
    "AUTOMATION_ON": False,
    "SHOW_AID_MASKED": False,
    "TRIAL_FEEDBACK_ON": True,
    "TRIAL_DEADLINE_MS": TRIAL_DEADLINE_MS,
    "BLOCK_TYPE": None,
    "CONDITION": None,
    "START_DIFFICULTY": None,
    "COLOUR_MAPPING": None,
    "AID_ACC_HARD": None,
    "AID_ACC_EASY": None,
    "N_WARMUP": 0,
    "N_RUNS": 0,
    "RUN_N_TRIALS": None,
    "RUN_IDX": None,                   # set per run by run_config()
    "BORDER_COLOUR_NAME": None,
    "BORDER_COLOUR": None,
    "PILOT": False,
    "COUNTERBALANCE_ROW": None,
    "CONDITION_ORDER_IDX": None,
    "BLOCK_ORDER": None,
    "COLOUR_MAPPING_IDX": None,
    "SESSION_IDX": None,
    "SHOW_FULL_INTRO": True,
}


def _condition_block(name):
    aided = name in AIDED_BLOCK_NAMES
    condition = CONDITION_BY_BLOCK[name]
    acc_hard, acc_easy = AID_ACCURACY.get(condition, (None, None))
    return dict(
        name=name,
        BLOCK_TYPE="AIDED" if aided else "MANUAL",
        CONDITION=condition,
        N_TRIALS=CONDITION_N_TRIALS,
        N_RUNS=RUNS_PER_BLOCK,
        RUN_N_TRIALS=RUN_N_TRIALS,
        AUTOMATION_ON=aided,
        SHOW_AID_MASKED=not aided,
        AID_ACC_HARD=acc_hard,
        AID_ACC_EASY=acc_easy,
    )


BLOCKS = [
    dict(name="CALIBRATION", BLOCK_TYPE="CALIBRATION",
         N_TRIALS=CALIBRATION_WARMUP_TRIALS + CALIBRATION_FIT_TRIALS,
         N_WARMUP=CALIBRATION_WARMUP_TRIALS),
] + [_condition_block(name) for name in MAIN_BLOCK_NAMES]
SESSION_BLOCK_NAMES = ("CALIBRATION",) + MAIN_BLOCK_NAMES

# Participants are told about trials and blocks only, never "runs" (user, 2026-12-18).
_BORDER_TEXT = (
    "Each trial has a blue or orange border. "
    "The samples on blue and orange trials differ in how difficult they are."
)
_AID_BORDER_TEXT = (
    "The automation's accuracy may also differ between blue and orange trials, "
    "and this may change from block to block."
)

BLOCK_INSTRUCTIONS = {
    "CALIBRATION": {
        # Participants see this block as a manual block, so they don't try to game the staircase.
        "title": "MANUAL BLOCK",
        "slides": [
            "You will now complete your first block of trials. There is no decision aid in this block, "
            "and no blue or orange border.\n\n"
            "You have 5 seconds to respond on each trial.",
        ],
    },
    "MANUAL": {
        "title": "MANUAL BLOCK",
        "slides": [
            "In this block, there is no advice shown at the top of the display.\n"
            "There is simply a string '#####', which you should ignore.",
            _BORDER_TEXT,
        ],
    },
    "AIDED": {
        "title": "AUTOMATED DECISION AID",
        "slides": [
            (
                "You will now be provided with an automated decision aid to assist you with this task. "
                "The automation will recommend a classification (either BLACK or WHITE) for each sample. "
                "The recommended classification will be presented at the top of the display. "
                "If the aid shows 'BLACK', this means that the automation recommends you classify "
                "that sample as V-BLACK. If it shows 'WHITE', this means that the automation "
                "recommends you classify the sample as V-WHITE."
            ),
            (
                "Although the automation is very good, it is not perfect, and it will sometimes make "
                "incorrect recommendations. You are free to agree or disagree with it on any trial. "
                "Remember that deciding whether a sample is V-BLACK or V-WHITE "
                "is your responsibility."
            ),
            f"{_BORDER_TEXT}\n\n{_AID_BORDER_TEXT}",
        ],
    },
    "AIDED_AGAIN": {                   # second and third aided blocks of a session
        "title": "AUTOMATED DECISION AID",
        "slides": [
            "In this block, you will again be assisted by the automated decision aid.\n\n"
            f"{_BORDER_TEXT}\n\n{_AID_BORDER_TEXT}",
        ],
    },
}


def copy_block_config(block_cfg):
    cfg = dict(BLOCK_DEFAULTS)
    cfg.update(block_cfg)
    return cfg


def block_type(block_cfg) -> str:
    return block_cfg.get("BLOCK_TYPE") or block_cfg["name"]


def is_aided_block(block_cfg) -> bool:
    return block_type(block_cfg) == "AIDED"


def has_runs(block_cfg) -> bool:
    return bool(block_cfg.get("N_RUNS"))


def run_config(block_cfg, run_idx):
    """The block's configuration for one of its runs: run number and border colour."""
    difficulty = run_difficulty(block_cfg["START_DIFFICULTY"], run_idx)
    colour_name, colour = block_cfg["COLOUR_MAPPING"][difficulty]
    return dict(block_cfg, RUN_IDX=run_idx, BORDER_COLOUR_NAME=colour_name, BORDER_COLOUR=colour)


def trial_deadline_ms_for_block(block_cfg):
    return block_cfg.get("TRIAL_DEADLINE_MS")


def trial_deadline_s_for_block(block_cfg):
    deadline_ms = trial_deadline_ms_for_block(block_cfg)
    if deadline_ms is None:
        return None
    return deadline_ms / 1000.0


def output_block_metadata(block_cfg):
    """Block-level design fields, written to every output file."""
    cfg = block_cfg or {}
    return {
        "pilot": int(bool(cfg.get("PILOT"))),
        "block_type": block_type(cfg) if cfg else None,
        "condition": cfg.get("CONDITION"),
        "counterbalance_row": cfg.get("COUNTERBALANCE_ROW"),
        "condition_order_idx": cfg.get("CONDITION_ORDER_IDX"),
        "block_order": cfg.get("BLOCK_ORDER"),
        "colour_mapping_idx": cfg.get("COLOUR_MAPPING_IDX"),
        "start_difficulty": cfg.get("START_DIFFICULTY"),
        "aid_acc_hard_setting": cfg.get("AID_ACC_HARD"),
        "aid_acc_easy_setting": cfg.get("AID_ACC_EASY"),
        "trial_deadline_s": trial_deadline_s_for_block(cfg) if cfg else None,
    }


def apply_pilot_settings(block_cfg):
    cfg = copy_block_config(block_cfg)
    cfg["PILOT"] = True
    if block_type(cfg) == "CALIBRATION":
        cfg["N_WARMUP"] = PILOT_SETTINGS["CALIBRATION_WARMUP_TRIALS"]
        cfg["N_TRIALS"] = cfg["N_WARMUP"] + PILOT_SETTINGS["CALIBRATION_FIT_TRIALS"]
    else:
        cfg["RUN_N_TRIALS"] = PILOT_SETTINGS["RUN_N_TRIALS"]
        cfg["N_TRIALS"] = cfg["N_RUNS"] * cfg["RUN_N_TRIALS"]
    return cfg


def build_blocks_for_participant(participant_id: int, pilot=False):
    """
    Full session for one participant: CALIBRATION, then the four conditions in
    the participant's order, each with its starting difficulty and colours.
    """
    templates = {b["name"]: copy_block_config(b) for b in BLOCKS}
    alloc = counterbalance_allocation_for_participant(participant_id)
    common = {
        "COUNTERBALANCE_ROW": alloc["counterbalance_row"],
        "CONDITION_ORDER_IDX": alloc["condition_order_idx"],
        "BLOCK_ORDER": alloc["block_order_str"],
        "COLOUR_MAPPING_IDX": alloc["colour_mapping_idx"],
    }
    blocks = [dict(templates["CALIBRATION"], **common)]
    for name, start_difficulty in zip(alloc["block_order"], alloc["start_difficulties"]):
        blocks.append(dict(templates[name], **common, START_DIFFICULTY=start_difficulty,
                           COLOUR_MAPPING=alloc["colour_mapping"]))
    for session_idx, block in enumerate(blocks, start=1):
        block["SESSION_IDX"] = session_idx
    if pilot:
        blocks = [apply_pilot_settings(b) for b in blocks]
    return blocks


# -----------------------------
# Config
# -----------------------------
FPS = 120                  # frame-rate cap when vsync is unavailable (dummy driver / override)
FULLSCREEN = True          # set False if you ever want windowed testing (window = BASE_W x BASE_H)

# Display sync (python/display_timing.py). The task window is created with
# vsync and verified at start-up; trial frames are then paced by the display
# refresh (flip blocks until vertical blank), not by clock.tick().
DISPLAY_INFO = display_timing.DisplayInfo(display_timing.SYNC_UNINITIALISED)
FRAME_RATE_CAP = FPS       # 0 (no cap) once vsync is verified

# Dot motion runs on a fixed 120 Hz step clock, independent of the refresh
# rate: all prior virus studies ran update_dots() once per frame at FPS = 120
# (no vsync), and the motion constants below are per step. With vsync on a
# 60 Hz lab monitor each frame advances 2 steps (144 Hz: 0-1 steps), so dot
# speed and wander match the earlier studies on any monitor.
MOTION_STEP_HZ = 120
MAX_MOTION_STEPS_PER_FRAME = 8   # after a long stall, drop steps rather than jump

# -----------------------------
# UI scaling
# -----------------------------
BASE_W, BASE_H = 1280, 720
# BASE_W, BASE_H = 1512, 982 # my mac
# BASE_W, BASE_H = 1920, 1080

def compute_ui_scale(actual_w, actual_h):
    # uniform scale preserves aspect / proportions
    return min(actual_w / BASE_W, actual_h / BASE_H)

def S(x):  # scale a length (px)
    return int(round(x * UI_SCALE))

def SF(x):  # scale a float (useful for speed, etc.)
    return float(x * UI_SCALE)

def SP(x):  # scale padding/spacing; keeps ints
    return int(round(x * UI_SCALE))
  
# Base geometry
DISH_RADIUS_BASE = 260
DISH_CENTER_DY_BASE = 20   # dish centre sits this far below the screen centre (base px)

# Response labels ("V-BLACK / Press D" left, "V-WHITE / Press J" right, or the
# flipped meanings): two columns at the bottom of the screen, under the dish and
# spread apart, as in pygame_virus_eye_tracking. Each column box is the widest of
# its possible texts, so the layout does not depend on the key mapping. The
# bottom margin is the eye-tracking task's 8 px plus the run border's width, so
# the labels clear the border and stay in the same place when there is none.
RESP_LABEL_BOTTOM_MARGIN_BASE = RUN_BORDER_WIDTH_BASE + 8   # label block bottom above the screen bottom (base px)
RESP_LABEL_LINE_GAP_BASE = 3        # between "V-BLACK" and "Press D" (base px)
RESP_LABEL_INNER_X_BASE = 120       # screen centre to each column's inner edge (base px)
DOT_RADIUS_BASE  = 3
N_DOTS = 3600
DOT_ALPHA = 255  # 0–255 (lower = more transparent)

# Fixation cross
FIX_SIZE_BASE      = 21
FIX_THICKNESS_BASE = 3

# Progress bar
PB_W_BASE, PB_H_BASE = 224, 16
PB_PAD_BASE          = 30   # clear of the run border

# Base font sizes
FONT_TITLE_BASE = 36
FONT_BODY_BASE  = 24
FONT_SMALL_BASE = 18
FONT_AID_LABEL_BASE = 20
FONT_AID_BASE       = 32

# Backgrounds and common colours
BG = (128, 128, 128)              # main task background
BG_INSTRUCTIONS = (40, 40, 40)    # darker instruction screen
BLACK = (0, 0, 0)
WHITE = (255, 255, 255)
LIGHT_GREY = (170, 170, 170)
DARK_GREY = (60, 60, 60)
FIX_COLOR = BLACK           # fixation cross colour (about 5:1 on the grey background)
MASKED_AID_LABEL = "#####"
MASKED_AID_COLOR = (35, 85, 125)

# V-BLACK cell colour
VBLACK = BLACK         # black

# V-WHITE cell colour
VWHITE = WHITE    # white

# Dish colour
DISH_FILL = (128, 128, 128)   # neutral mid-grey (halfway between black/white)
DISH_RING = BLACK     # outer ring
DISH_EDGE = BLACK     # thin edge

# Automated aid onset (relative to dot stimulus onset)
# 0   = aid appears simultaneously with dot stimulus
# >0  = aid delayed (ms after dot onset)
# <0  = aid advanced (ms before dot onset)
AID_ONSET_MS = 0

# -----------------------------
# Stimulus strength bounds (delta = |proportion BLACK - 0.5|)
# -----------------------------
DELTA_MIN  = 1/N_DOTS        # hardest allowed (one dot of imbalance)
DELTA_MAX  = 0.25            # easiest allowed (75/25 split)

# -----------------------------
# Feedback screen (post-trial)
# -----------------------------
FEEDBACK_MS = 1000   # duration of feedback screen in ms
# Feedback words are bold, on a dark panel, so each colour is at least 4.5:1
# (WCAG contrast ratio) against it: CORRECT ~6.5:1, INCORRECT ~4.8:1, TOO SLOW ~8:1.
FEEDBACK_CORRECT_COLOR = (0, 200, 0)
FEEDBACK_ERROR_COLOR   = (255, 90, 90)
FEEDBACK_SLOW_COLOR    = (200, 200, 0)
FEEDBACK_PANEL_COLOR   = BG_INSTRUCTIONS
FEEDBACK_PANEL_PAD_X_BASE = 40
FEEDBACK_PANEL_PAD_Y_BASE = 20

# Trial timing
FIXATION_DURATION_MS = 750

# Brownian motion for dots (per-frame random walk)
BROWNIAN_STEP_MEAN = 0.001   # pixels per frame (typical step)
BROWNIAN_STEP_SD   = 0.60   # variability in step length

# Floaty motion params (BASE units; will be scaled after UI_SCALE is known)
VEL_WANDER_SD_BASE  = 0.008   # velocity jitter per frame (px/frame)
VEL_DAMPING         = 0.99    # unitless (do NOT scale)
VEL_MAX_BASE        = 0.16    # max speed (px/frame)
VEL_INIT_RANGE_BASE = 0.5    # px/frame (base)
COLLISION_DAMPING   = 0.9     # unitless (do NOT scale)

# Fonts
FONT_LIGHT = "Roboto-Light.ttf"
FONT_BOLD = "Roboto-Bold.ttf"
FONT_DIR_CANDIDATES = [
    os.path.join(os.sep, "python", "fonts"),  # /python/fonts
    os.path.join("python", "fonts"),          # python/fonts
    os.path.join(".", "python", "fonts"),     # ./python/fonts
    os.path.join("fonts"),                    # fonts (fallback)
]

# -----------------------------
# Text coloring toggles
# -----------------------------
TEXT_COLORING_UI_ON = False      # instructions + bottom prompt ("D = BLACK", "J = WHITE")
TEXT_COLORING_AID_ON = True      # automated recommendation stays coloured

RAW_COLOR_TOKENS = {"BLACK": VBLACK, "WHITE": VWHITE}

COLOR_TOKENS_UI  = RAW_COLOR_TOKENS if TEXT_COLORING_UI_ON  else {}
COLOR_TOKENS_AID = RAW_COLOR_TOKENS if TEXT_COLORING_AID_ON else {}

# ---------------- Post-block slider questions -----------------------------

ENABLE_POSTBLOCK_SLIDERS = True

# Question, label and questionnaire wording is identical in all four Semester 1
# 2027 tasks (confidence, complementarity, ATC and virus eye tracking). Own
# accuracy is asked after manual blocks only (decided 2026-12-15).
ACCURACY_SLIDER_ANCHORS = [
    (0, "All incorrect"),
    (50, "Half correct and half incorrect\n(guessing at random)"),
    (100, "All correct"),
]

SLIDER_ITEMS_MANUAL = [
    {
        "key": "perc_self_correct",
        "question": "For your responses, what percentage do you think were correct in the preceding block of trials?",
        "italic": ("your",),
    },
]

# The last two items show whether the participant noticed where the aid errs.
# `border_colour` names the runs an item asks about (blank for the whole block).
# On screen, the words in `italic` are in italics and the trials' colour word is
# bold in its border colour (slider_word_styles); `question` is saved as plain text.
SLIDER_ITEMS_AIDED = [
    {
        "key": "perc_auto_correct",
        "question": "For the automation's recommendations, what percentage do you think were correct in the preceding block of trials?",
        "italic": ("automation's",),
    },
    {
        "key": "perc_auto_correct_blue",
        "question": "For the automation's recommendations, what percentage do you think were correct on the blue trials of the preceding block?",
        "italic": ("automation's",),
        "border_colour": "skyblue",
    },
    {
        "key": "perc_auto_correct_orange",
        "question": "For the automation's recommendations, what percentage do you think were correct on the orange trials of the preceding block?",
        "italic": ("automation's",),
        "border_colour": "vermillion",
    },
]


def slider_word_styles(item):
    """Words of a slider question drawn in another style: word -> {"italic"/"bold": True, "colour": rgb}."""
    styles = {word: {"italic": True} for word in item.get("italic", ())}
    colour_name = item.get("border_colour")
    if colour_name:
        styles[RUN_BORDER_LABELS[colour_name]] = {"bold": True, "colour": dict(RUN_BORDER_COLOURS)[colour_name]}
    return styles

# ---------------- Questionnaire settings ---------------------------------

ENABLE_POSTBLOCK_QUESTIONS = True

QUESTION_SCALE_MIN = 1
QUESTION_SCALE_MAX = 5

QUESTION_ITEMS = [
    {
        "question": "I believe the automated decision aid is a competent performer.",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
    {
        "question": "I trust the automated decision aid.",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
    {
        "question": "I have confidence in the advice given by the automated decision aid. ",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
    {
        "question": "I can depend on the automated decision aid.",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
    {
        "question": "I can rely on the automated decision aid to behave in consistent ways.",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
    {
        "question": "I can rely on the automated decision aid to do its best every time I take its advice.",
        "left_anchor": "Strongly disagree",
        "right_anchor": "Strongly agree",
    },
]
TRUST_INTRO_TITLE = "AUTOMATED DECISION AID"
TRUST_INTRO_BODY = (
    "The following questionnaire relates to your trust in the Automated Decision Aid. "
    "For each item, the scale ranges from strongly disagree to strongly agree. "
    "Please indicate how much you agree or disagree with the following statements "
    "by dragging the slider."
)

# ---------------- Propensity to trust (once, before the task) ------------
# Merritt et al. (2013), six items, 1-5 agreement, fixed order. Higher scored
# values mean a higher propensity to trust machines; reverse-scored items are
# recoded in response_scored. Keep identical in pygame_aid_confidence.
PROPENSITY_ITEMS = [
    {"key": "ptt_usually_trust", "reverse": False,
     "question": "I usually trust machines until there is a reason not to."},
    {"key": "ptt_distrust", "reverse": True,
     "question": "For the most part, I distrust machines."},
    {"key": "ptt_rely", "reverse": False,
     "question": "In general, I would rely on a machine to assist me."},
    {"key": "ptt_tendency", "reverse": False,
     "question": "My tendency to trust machines is high."},
    {"key": "ptt_easy", "reverse": False,
     "question": "It is easy for me to trust machines to do their job."},
    {"key": "ptt_little_knowledge", "reverse": False,
     "question": "I am likely to trust a machine even when I have little knowledge about it."},
]
PROPENSITY_INTRO_TITLE = "TRUST IN MACHINES"
PROPENSITY_INTRO_BODY = (
    "Before you begin, please tell us how you feel about machines in general. "
    "For each item, the scale ranges from strongly disagree to strongly agree. "
    "Please indicate how much you agree or disagree with the following statements "
    "by dragging the slider."
)
PROPENSITY_FILE_SUFFIX = "_PROPENSITY.csv"

def run_likert_question(
    screen,
    clock,
    font,
    item,
    scale_min=QUESTION_SCALE_MIN,
    scale_max=QUESTION_SCALE_MAX,
    min_show_ms=250,
):
    """
    Slider-style Likert question screen.

    - Uses the same general style as run_slider_question_screen()
    - Slider snaps to 5 ordered anchor statements
    - Continue button is disabled until slider moved at least once
    - Returns chosen numeric value (1..5) or {"quit": True}
    """
    t0 = pygame.time.get_ticks()

    question = item["question"]

    valid_values = list(range(scale_min, scale_max + 1))
    anchor_labels = [
        "Strongly disagree",
        "Disagree",
        "Neither agree nor disagree",
        "Agree",
        "Strongly agree",
    ]

    if len(valid_values) != len(anchor_labels):
        raise ValueError("anchor_labels length must match number of scale values")

    # Start in the middle, but do NOT count that as a response until moved
    current_idx = len(valid_values) // 2
    dragging = False
    slider_moved = False

    # --- Layout ---
    content_w = WIDTH - S(240)
    content_x = S(120)

    cx = WIDTH // 2

    # Slider geometry
    track_w = min(S(760), content_w)
    track_h = max(2, S(8))
    knob_r  = max(6, S(12))

    track_x = cx - track_w // 2
    track_y = HEIGHT // 2

    # Snap points for the 5 response options
    if len(valid_values) == 1:
        tick_xs = [track_x + track_w // 2]
    else:
        tick_xs = [
            track_x + int(round(i * track_w / (len(valid_values) - 1)))
            for i in range(len(valid_values))
        ]

    # Continue button
    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(cx - btn_w // 2, track_y + S(170), btn_w, btn_h)

    # Question text position
    q_rect = (content_x, track_y - S(220), content_w, S(180))

    def idx_to_value(idx):
        idx = _clamp_int(idx, 0, len(valid_values) - 1)
        return valid_values[idx]

    def idx_to_x(idx):
        idx = _clamp_int(idx, 0, len(tick_xs) - 1)
        return tick_xs[idx]

    def x_to_idx(mx):
        # snap to nearest anchor position
        return min(range(len(tick_xs)), key=lambda i: abs(mx - tick_xs[i]))

    while True:
        clock.tick(FPS)

        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass

            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    return {"quit": True}

            if ev.type == pygame.MOUSEBUTTONDOWN and ev.button == 1:
                mx, my = ev.pos
                elapsed = pygame.time.get_ticks() - t0

                # Continue button
                if btn_rect.collidepoint(mx, my) and slider_moved and elapsed >= min_show_ms:
                    return int(idx_to_value(current_idx))

                # Track / knob hitbox
                track_hit = pygame.Rect(track_x, track_y - S(20), track_w, track_h + S(40))
                knob_hit = pygame.Rect(
                    idx_to_x(current_idx) - knob_r - S(8),
                    track_y + track_h // 2 - knob_r - S(8),
                    2 * (knob_r + S(8)),
                    2 * (knob_r + S(8)),
                )

                if track_hit.collidepoint(mx, my) or knob_hit.collidepoint(mx, my):
                    current_idx = x_to_idx(mx)
                    dragging = True
                    slider_moved = True

            if ev.type == pygame.MOUSEBUTTONUP and ev.button == 1:
                dragging = False

            if ev.type == pygame.MOUSEMOTION and dragging:
                mx, my = ev.pos
                current_idx = x_to_idx(mx)
                slider_moved = True

        # --- Draw ---
        screen.fill(BG_INSTRUCTIONS)

        # Question
        draw_rich_text_centered(
            surface=screen,
            text=question,
            font=font,
            base_color=WHITE,
            rect=q_rect,
            line_spacing=S(10),
            blank_spacing=S(18),
            vert_center=True,
        )

        # Current selected anchor label above slider
        current_label = anchor_labels[current_idx]
        label_font = load_font(FONT_LIGHT, max(10, S(FONT_BODY_BASE)))
        draw_rich_text_centered(
            surface=screen,
            text=current_label,
            font=label_font,
            base_color=WHITE,
            rect=(content_x, track_y - S(85), content_w, S(40)),
            line_spacing=S(4),
            blank_spacing=S(8),
            vert_center=True,
        )

        # Track
        track_rect = pygame.Rect(track_x, track_y, track_w, track_h)
        pygame.draw.rect(screen, LIGHT_GREY, track_rect, border_radius=max(1, S(6)))

        # Fill to current point
        knob_x = idx_to_x(current_idx)
        fill_w = knob_x - track_x
        if fill_w > 0:
            fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
            pygame.draw.rect(screen, WHITE, fill_rect, border_radius=max(1, S(6)))

        # Tick marks
        for tx in tick_xs:
            pygame.draw.line(
                screen,
                WHITE,
                (tx, track_y - S(10)),
                (tx, track_y + track_h + S(10)),
                max(1, S(2))
            )

        # Knob
        knob_y = track_y + track_h // 2
        pygame.draw.circle(screen, WHITE, (knob_x, knob_y), knob_r)

        # Endpoint labels under the slider
        end_label_font = load_font(FONT_LIGHT, max(9, S(FONT_SMALL_BASE)))
        left_lab = anchor_labels[0]
        right_lab = anchor_labels[-1]

        left_img = end_label_font.render(left_lab, True, WHITE)
        right_img = end_label_font.render(right_lab, True, WHITE)

        labels_y = track_y + S(26)
        screen.blit(left_img, (track_x, labels_y))
        screen.blit(right_img, (track_x + track_w - right_img.get_width(), labels_y))

        # # All anchor labels under each tick
        # label_font = load_font(FONT_LIGHT, max(9, S(FONT_SMALL_BASE)))
        # labels_y = track_y + S(26)
        # 
        # for lab, tx in zip(anchor_labels, tick_xs):
        #     draw_rich_text_centered(
        #         surface=screen,
        #         text=lab,
        #         font=label_font,
        #         base_color=WHITE,
        #         rect=(tx - S(90), labels_y, S(180), S(80)),
        #         line_spacing=S(4),
        #         blank_spacing=S(6),
        #         vert_center=False,
        #     )
    
        # Hint between slider and button
        hint = "Drag the slider to respond"
        hint_y = track_y + S(120)
        draw_text(screen, font, hint, WHITE, (cx, hint_y))

        # Continue button
        elapsed = pygame.time.get_ticks() - t0
        enabled = slider_moved and elapsed >= min_show_ms
        draw_button(screen, btn_rect, "Continue", font, enabled=enabled)

        flip_display()
        
def run_questionnaire_intro_screen(screen, clock, font_title, font_body, min_show_ms=250,
                                   title=TRUST_INTRO_TITLE, body=TRUST_INTRO_BODY):
    """Title, body and "press any key" before a set of Likert items."""
    draw_questionnaire_intro_screen_state(screen, font_title, font_body, title=title, body=body)
    flip_display()
    wait_for_keypress(clock, min_show_ms=min_show_ms)


def run_postblock_questionnaire(
    screen,
    clock,
    font,
    participant_id=None,
    run_timestamp=None,
    block_name=None,
    block_idx=None,
    block_cfg=None,
):
    """
    Present all post-block QUESTION_ITEMS if enabled.
    Returns: list of response dicts, or {"quit": True}
    """
    if not ENABLE_POSTBLOCK_QUESTIONS or not QUESTION_ITEMS:
        return []

    responses = []

    for idx, item in enumerate(QUESTION_ITEMS, start=1):
        resp = run_likert_question(
            screen,
            clock,
            font,
            item,
            scale_min=QUESTION_SCALE_MIN,
            scale_max=QUESTION_SCALE_MAX,
        )

        if isinstance(resp, dict) and resp.get("quit"):
            return {"quit": True}

        responses.append({
            "participant_id": participant_id,
            "run_timestamp": run_timestamp,
            "block": block_name,
            "block_idx": block_idx,
            **output_block_metadata(block_cfg),
            "question_idx": idx,
            "question": item["question"],
            "left_anchor": item["left_anchor"],
            "right_anchor": item["right_anchor"],
            "response": int(resp),
            "scale_min": QUESTION_SCALE_MIN,
            "scale_max": QUESTION_SCALE_MAX,
        })

    return responses


def propensity_file_path(output_dir, participant_id, run_timestamp):
    return os.path.join(output_dir, f"results_p{int(participant_id):03d}_{run_timestamp}{PROPENSITY_FILE_SUFFIX}")


def find_propensity_files(participant_id, output_dir="output", pilot=False):
    """This participant's saved propensity files with the same pilot status, oldest first."""
    if not os.path.isdir(output_dir):
        return []
    prefix = f"results_p{int(participant_id):03d}_"
    return sorted(
        os.path.join(output_dir, f) for f in os.listdir(output_dir)
        if f.startswith(prefix) and f.endswith(PROPENSITY_FILE_SUFFIX) and ((PILOT_SUFFIX in f) == bool(pilot))
    )


def run_propensity_questionnaire(screen, clock, fonts, participant_id, run_timestamp, pilot=False,
                                 output_dir="output"):
    """
    Propensity-to-trust items (PROPENSITY_ITEMS, fixed order) after an intro
    screen. Saved only once all six are answered; Option/Alt+Q quits.
    """
    run_questionnaire_intro_screen(screen, clock, fonts["title"], fonts["body"],
                                   title=PROPENSITY_INTRO_TITLE, body=PROPENSITY_INTRO_BODY)
    rows = []
    for idx, item in enumerate(PROPENSITY_ITEMS, start=1):
        resp = run_likert_question(screen, clock, fonts["body"], item)
        if isinstance(resp, dict) and resp.get("quit"):
            quit_clean()
        value = int(resp)
        rows.append({
            "participant_id": participant_id,
            "run_timestamp": run_timestamp,
            "pilot": int(bool(pilot)),
            "item_idx": idx,
            "item_key": item["key"],
            "question": item["question"],
            "response": value,
            "reverse_scored": int(item["reverse"]),
            "response_scored": QUESTION_SCALE_MIN + QUESTION_SCALE_MAX - value if item["reverse"] else value,
        })
    os.makedirs(output_dir, exist_ok=True)
    path = propensity_file_path(output_dir, participant_id, run_timestamp)
    write_csv_rows(path, rows)
    print(f"[PROPENSITY] Saved to: {path}")
    return rows

# -----------------------------
# Helpers
# -----------------------------
def quit_clean():
    pygame.quit()
    sys.exit(0)


# -----------------------------
# Run border (blue or orange: marks the run's difficulty)
# -----------------------------
ACTIVE_BORDER_COLOUR = None


def set_active_border(colour):
    """Set (or clear with None) the border drawn on every non-trial screen."""
    global ACTIVE_BORDER_COLOUR
    ACTIVE_BORDER_COLOUR = tuple(colour) if colour is not None else None


def draw_run_border(surface, colour=None):
    colour = ACTIVE_BORDER_COLOUR if colour is None else colour
    if surface is None or colour is None:
        return
    pygame.draw.rect(surface, colour, surface.get_rect(), width=max(2, S(RUN_BORDER_WIDTH_BASE)))


def flip_display():
    """
    Flip the display, first drawing the active run border. Used for every
    screen except the timed trial frames, which draw their border in
    draw_trial_frame() before the onset flip.
    """
    if ACTIVE_BORDER_COLOUR is not None:
        try:
            surface = pygame.display.get_surface()
        except pygame.error:
            surface = None
        draw_run_border(surface)
    pygame.display.flip()

def _find_font_path(font_filename):
    for d in FONT_DIR_CANDIDATES:
        p = os.path.join(d, font_filename)
        if os.path.exists(p):
            return p
    return None

def load_font(font_filename, size):
    path = _find_font_path(font_filename)
    if path is not None:
        return pygame.font.Font(path, size)
    return pygame.font.SysFont("arial", size)

def body_word_fonts(word_styles):
    """Word -> (font, colour) at body size for draw_rich_text_centered, from slider_word_styles()."""
    size = max(10, S(FONT_BODY_BASE))
    word_fonts = {}
    for word, style in (word_styles or {}).items():
        styled = load_font(FONT_BOLD if style.get("bold") else FONT_LIGHT, size)
        styled.italic = bool(style.get("italic"))
        word_fonts[word] = (styled, style.get("colour"))
    return word_fonts

def _word_width(word, font):
    """Advance width of a word. An italic word's slant overhangs into the next space, as in real italics."""
    if not font.italic:
        return font.size(word)[0]
    font.italic = False
    width = font.size(word)[0]
    font.italic = True
    return width

def _token_width(token, font, word_fonts):
    word, punct = split_token_word_punct(token)
    word_font = word_fonts.get(word, (font, None))[0]
    return (_word_width(word, word_font) if word else 0) + (font.size(punct)[0] if punct else 0)

def _wrap_words_to_width(words, font, max_width, word_fonts=None):
    space_w = font.size(" ")[0]
    lines = []
    current = []
    current_w = 0

    for word in words:
        w = _token_width(word, font, word_fonts) if word_fonts else font.size(word)[0]
        if not current:
            current = [word]
            current_w = w
        else:
            if current_w + space_w + w <= max_width:
                current.append(word)
                current_w += space_w + w
            else:
                lines.append(current)
                current = [word]
                current_w = w

    if current:
        lines.append(current)
    return lines

def layout_rich_text_blocks(text, font, max_width, word_fonts=None):
    raw_lines = text.split("\n")
    laid_out = []

    for raw in raw_lines:
        if raw.strip() == "":
            laid_out.append(None)
            continue

        tokens = raw.split(" ")
        wrapped = _wrap_words_to_width(tokens, font, max_width=max_width, word_fonts=word_fonts)
        laid_out.extend(wrapped)

    return laid_out

def measure_rich_block_height(items, font, line_spacing=8, blank_spacing=16):
    line_h = font.get_height()
    total = 0
    for it in items:
        if it is None:
            total += blank_spacing
        else:
            total += line_h + line_spacing

    if items and items[-1] is not None:
        total -= line_spacing
    return max(0, total)

def _measure_wrapped_height(text, font, max_width, line_spacing, blank_spacing):
    items = layout_rich_text_blocks(text, font, max_width=max_width)
    return measure_rich_block_height(
        items, font, line_spacing=line_spacing, blank_spacing=blank_spacing
    )

def _draw_wrapped_at(surface, text, font, color, rect, y_start, line_spacing, blank_spacing):
    # Uses your existing wrapper (top-aligned), returns y after drawing.
    return draw_wrapped_block_centered(
        surface, text, font, color, rect, y_start=y_start,
        line_spacing=line_spacing, blank_spacing=blank_spacing
    )
    
def split_token_word_punct(token):
    i = len(token)
    while i > 0 and token[i - 1] in ".,;:!?)]}\"'":
        i -= 1
    return token[:i], token[i:]

def wait_for_keypress(clock, min_show_ms=250, require_key=None):
    """
    Block until a keypress occurs, but ignore keypresses that happen before min_show_ms.
    - require_key: pygame key constant (e.g., pygame.K_SPACE) to require a specific key.
    Hard-quit (Option/Alt+Q) still works.
    Window close is ignored.
    """
    t0 = pygame.time.get_ticks()

    while True:
        clock.tick(FPS)
        elapsed = pygame.time.get_ticks() - t0

        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass  # ignore window close button

            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    quit_clean()

                if elapsed < min_show_ms:
                    continue

                if require_key is None:
                    return
                else:
                    if ev.key == require_key:
                        return
                      
def draw_text(screen, font, text, color, center, antialias=True):
    surf = font.render(text, antialias, color)
    rect = surf.get_rect(center=center)
    screen.blit(surf, rect)
    
def draw_rich_text_centered(
    surface,
    text,
    font,
    base_color,
    rect,
    line_spacing=8,
    blank_spacing=16,
    color_tokens=None,
    vert_center=True,
    word_fonts=None,
):
    """word_fonts maps a word to (font, colour) to draw it in another font; colour None keeps the usual colour."""
    if color_tokens is None:
        color_tokens = {}
    if word_fonts is None:
        word_fonts = {}

    x, y, w, h = rect
    cx = x + w // 2
    line_h = font.get_height()

    items = layout_rich_text_blocks(text, font, max_width=w, word_fonts=word_fonts)
    total_h = measure_rich_block_height(items, font, line_spacing=line_spacing, blank_spacing=blank_spacing)
    start_y = y + (h - total_h) // 2 if vert_center else y

    space_w = font.size(" ")[0]
    yy = start_y

    for it in items:
        if it is None:
            yy += blank_spacing
            continue

        token_widths = [_token_width(tok, font, word_fonts) for tok in it]

        line_w = sum(token_widths) + space_w * (len(it) - 1)
        xx = cx - line_w // 2

        for idx, tok in enumerate(it):
            word, punct = split_token_word_punct(tok)

            if word:
                word_font, word_colour = word_fonts.get(word, (font, None))
                col_word = word_colour or color_tokens.get(word, base_color)
                img_word = word_font.render(word, True, col_word)
                # On the line's baseline (Roboto Bold rises higher than Light).
                surface.blit(img_word, (xx, yy + font.get_ascent() - word_font.get_ascent()))
                xx += _word_width(word, word_font)

            if punct:
                img_p = font.render(punct, True, base_color)
                surface.blit(img_p, (xx, yy))
                xx += img_p.get_width()

            if idx < len(it) - 1:
                xx += space_w

        yy += line_h + line_spacing

def draw_wrapped_block_centered(surface, text, font, color, rect, y_start,
                                line_spacing=8, blank_spacing=22):
    """
    Draw wrapped text starting at y_start (top-aligned), centered horizontally.
    Returns the y position after drawing.
    """
    x, y, w, h = rect
    cx = x + w // 2
    items = layout_rich_text_blocks(text, font, max_width=w)

    space_w = font.size(" ")[0]
    yy = y_start

    for it in items:
        if it is None:
            yy += blank_spacing
            continue

        token_widths = []
        for tok in it:
            word, punct = split_token_word_punct(tok)
            w_word = font.size(word)[0] if word else 0
            w_punct = font.size(punct)[0] if punct else 0
            token_widths.append(w_word + w_punct)

        line_w = sum(token_widths) + space_w * (len(it) - 1)
        xx = cx - line_w // 2

        for idx, tok in enumerate(it):
            word, punct = split_token_word_punct(tok)

            if word:
                img_word = font.render(word, True, color)
                surface.blit(img_word, (xx, yy))
                xx += img_word.get_width()

            if punct:
                img_p = font.render(punct, True, color)
                surface.blit(img_p, (xx, yy))
                xx += img_p.get_width()

            if idx < len(it) - 1:
                xx += space_w

        yy += font.get_height() + line_spacing

    return yy
  
def is_hard_quit_event(event) -> bool:
    """
    Hard quit shortcut:
      - Option + Q (macOS)
      - Alt + Q (Windows/Linux)

    ESC is ignored entirely.
    """
    if event.type != pygame.KEYDOWN:
        return False

    # must press Q
    if event.key != pygame.K_q:
        return False

    mods = event.mod

    # Option on Mac == Alt in pygame
    return bool(mods & (pygame.KMOD_ALT | pygame.KMOD_LALT | pygame.KMOD_RALT))
  
def key_mapping_for_participant(participant_id: int):
    """
    Flip key mapping within the 48-participant counterbalancing cycle:
      - standard  (D->BLACK, J->WHITE)
      - flipped   (J->BLACK, D->WHITE)
    """
    flip = counterbalance_allocation_for_participant(participant_id)["key_flip"]

    if not flip:
        key_black = pygame.K_d
        key_white = pygame.K_j
        key_black_name = "D"
        key_white_name = "J"
    else:
        key_black = pygame.K_j
        key_white = pygame.K_d
        key_black_name = "J"
        key_white_name = "D"

    return {
        "flip": flip,
        "key_black": key_black,
        "key_white": key_white,
        "key_black_name": key_black_name,
        "key_white_name": key_white_name,
    }

def draw_countdown_timer(surface, font, ms_left, x, y, color=WHITE):
    """
    Draws a countdown timer (seconds remaining) at (x,y) top-left anchored.
    """
    sec_left = max(0.0, ms_left / 1000.0)
    txt = f"{sec_left:4.1f}s"
    img = font.render(txt, True, color)
    surface.blit(img, (x, y))
    
def draw_fixation_cross(surface, center, size, color, thickness=2):
    cx, cy = center
    pygame.draw.line(
        surface, color,
        (cx - size, cy),
        (cx + size, cy),
        thickness
    )
    pygame.draw.line(
        surface, color,
        (cx, cy - size),
        (cx, cy + size),
        thickness
    )

def draw_center_lines(surface, lines, font, color, rect, line_spacing=12, vert_center=True):
    x, y, w, h = rect
    cx = x + w // 2
    line_h = font.get_height()
    total_h = len(lines) * line_h + max(0, len(lines) - 1) * line_spacing
    start_y = y + (h - total_h) // 2 if vert_center else y

    yy = start_y
    for line in lines:
        img = font.render(line, True, color)
        surface.blit(img, (cx - img.get_width() // 2, yy))
        yy += line_h + line_spacing

def _clamp_int(x, lo, hi):
    return lo if x < lo else hi if x > hi else x

def draw_button(surface, rect, label, font, enabled=True,
                fill_enabled=(50, 50, 50), fill_disabled=(35, 35, 35),
                border_enabled=WHITE, border_disabled=(110, 110, 110),
                text_enabled=WHITE, text_disabled=(140, 140, 140)):
    """
    Simple centered label button. Returns nothing (draw-only).
    """
    if enabled:
        pygame.draw.rect(surface, fill_enabled, rect, 0, border_radius=max(1, S(10)))
        pygame.draw.rect(surface, border_enabled, rect, max(1, S(3)), border_radius=max(1, S(10)))
        col = text_enabled
    else:
        pygame.draw.rect(surface, fill_disabled, rect, 0, border_radius=max(1, S(10)))
        pygame.draw.rect(surface, border_disabled, rect, max(1, S(2)), border_radius=max(1, S(10)))
        col = text_disabled

    img = font.render(label, True, col)
    surface.blit(img, (rect.centerx - img.get_width() // 2, rect.centery - img.get_height() // 2))


def draw_samples_left_label(surface, font, trials_left):
    label = f"Samples left: {trials_left}"
    image = font.render(label, True, WHITE)
    surface.blit(image, (WIDTH - PB_PAD - PB_W, PB_PAD + PB_H + 6))


def write_csv_rows(path, rows):
    if not rows:
        return

    with open(path, "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=rows[0].keys())
        writer.writeheader()
        writer.writerows(rows)


def run_slider_question_screen(
    screen,
    clock,
    font_title,
    font_body,
    question: str,
    initial_value: int = 50,
    min_show_ms: int = 250,
    anchors=None,
    word_styles=None,
):
    """
    One-screen slider question:
      - slider ranges 0..100
      - shows current % above slider
      - shows 0/50/100 anchor ticks + labels below slider
      - requires clicking 'Continue' to proceed
    Returns: int (0..100) OR {"quit": True}
    """
    t0 = pygame.time.get_ticks()

    if anchors is None:
        anchors = ACCURACY_SLIDER_ANCHORS
    word_fonts = body_word_fonts(word_styles)

    value = _clamp_int(int(initial_value), 0, 100)
    dragging = False
    slider_moved = False

    # --- Layout ---
    content_w = WIDTH - S(240)
    content_x = S(120)

    # Slider geometry
    track_w = min(S(760), content_w)
    track_h = max(2, S(8))
    knob_r  = max(6, S(12))

    cx = WIDTH // 2
    track_x = cx - track_w // 2
    track_y = HEIGHT // 2

    track_rect = pygame.Rect(track_x, track_y, track_w, track_h)

    # Continue button
    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(cx - btn_w // 2, track_y + S(240), btn_w, btn_h)

    # Question text position
    q_rect = (content_x, track_y - S(240), content_w, S(180))

    def value_to_x(v):
        return track_x + int(round((v / 100.0) * track_w))

    def x_to_value(mx):
        frac = (mx - track_x) / float(track_w)
        return _clamp_int(int(round(frac * 100.0)), 0, 100)

    tick_positions = [value_to_x(v) for v, _ in anchors]

    while True:
        clock.tick(FPS)

        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass

            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    return {"quit": True}

            if ev.type == pygame.MOUSEBUTTONDOWN and ev.button == 1:
                mx, my = ev.pos

                # Button click
                elapsed = pygame.time.get_ticks() - t0
                if btn_rect.collidepoint(mx, my) and slider_moved and elapsed >= min_show_ms:
                    return int(value)

                # Click on/near track starts dragging and sets value
                hit = track_rect.inflate(0, S(40))
                if hit.collidepoint(mx, my):
                    value = x_to_value(mx)
                    dragging = True
                    slider_moved = True

            if ev.type == pygame.MOUSEBUTTONUP and ev.button == 1:
                dragging = False

            if ev.type == pygame.MOUSEMOTION and dragging:
                mx, my = ev.pos
                value = x_to_value(mx)
                slider_moved = True

        # --- Draw ---
        screen.fill(BG_INSTRUCTIONS)

        # Question
        draw_rich_text_centered(
            surface=screen,
            text=question,
            font=font_body,
            base_color=WHITE,
            rect=q_rect,
            line_spacing=S(10),
            blank_spacing=S(18),
            vert_center=True,
            word_fonts=word_fonts,
        )

        # Current value label
        val_txt = f"{value}%"
        val_img = font_title.render(val_txt, True, WHITE)
        screen.blit(val_img, (cx - val_img.get_width() // 2, track_y - S(80)))

        # Track
        pygame.draw.rect(screen, LIGHT_GREY, track_rect, border_radius=max(1, S(6)))

        # Fill up to knob
        fill_w = value_to_x(value) - track_x
        if fill_w > 0:
            fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
            pygame.draw.rect(screen, WHITE, fill_rect, border_radius=max(1, S(6)))

        # Tick marks
        for tx in tick_positions:
            pygame.draw.line(
                screen,
                WHITE,
                (tx, track_y - S(10)),
                (tx, track_y + track_h + S(10)),
                max(1, S(2))
            )

        # Knob
        knob_x = value_to_x(value)
        knob_y = track_y + track_h // 2
        pygame.draw.circle(screen, WHITE, (knob_x, knob_y), knob_r)

        # Anchor labels under slider
        label_font = load_font(FONT_LIGHT, max(8, S(FONT_SMALL_BASE)))
        label_y = track_y + S(34)

        for (val, text), tx in zip(anchors, tick_positions):
            draw_rich_text_centered(
                surface=screen,
                text=text,
                font=label_font,
                base_color=WHITE,
                rect=(tx - S(140), label_y, S(280), S(110)),
                line_spacing=S(4),
                blank_spacing=S(8),
                vert_center=False,
            )

        # Instruction line between labels and button
        hint = "Drag the slider to respond"
        hint_y = track_y + S(170)
        draw_text(screen, font_body, hint, WHITE, (cx, hint_y))

        # Continue button
        elapsed = pygame.time.get_ticks() - t0
        enabled = slider_moved and elapsed >= min_show_ms
        draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

        flip_display()
        

def slider_items_for_block(block_name, block_cfg=None):
    btype = block_type(block_cfg) if block_cfg else infer_block_type(block_name)
    return SLIDER_ITEMS_AIDED if btype == "AIDED" else SLIDER_ITEMS_MANUAL


def slider_item_run_fields(item, block_cfg):
    """Border colour and difficulty of the runs an item asks about (blank for the whole block)."""
    colour_name = item.get("border_colour")
    mapping = (block_cfg or {}).get("COLOUR_MAPPING") or {}
    difficulty = next((d for d, (name, _) in mapping.items() if name == colour_name), None)
    return {"border_colour": colour_name, "difficulty": difficulty}


def run_postblock_slider_questions(
    screen,
    clock,
    font_title,
    font_body,
    participant_id,
    run_ts,
    block_name,
    block_idx,
    block_cfg=None,
    output_dir="output",
):
    """
    Runs the appropriate set of slider questions for a block.
    Returns: list of dict rows OR {"quit": True} OR [] (if disabled)
    """
    if not ENABLE_POSTBLOCK_SLIDERS:
        return []

    items = slider_items_for_block(block_name, block_cfg)
    if not items:
        return []

    rows = []
    for i, it in enumerate(items, start=1):
        resp = run_slider_question_screen(
            screen=screen,
            clock=clock,
            font_title=font_title,
            font_body=font_body,
            question=it["question"],
            initial_value=50,
            min_show_ms=250,
            anchors=ACCURACY_SLIDER_ANCHORS,
            word_styles=slider_word_styles(it),
        )

        if isinstance(resp, dict) and resp.get("quit"):
            return {"quit": True}

        rows.append({
            "participant_id": participant_id,
            "run_timestamp": run_ts,
            "block": block_name,
            "block_idx": block_idx,
            **output_block_metadata(block_cfg),
            "question_idx": i,
            "question_key": it["key"],
            "question": it["question"],
            **slider_item_run_fields(it, block_cfg),
            "response_percent": int(resp),
        })

    # Save per-block sliders CSV
    if rows:
        os.makedirs(output_dir, exist_ok=True)
        path = os.path.join(
            output_dir,
            f"results_p{participant_id:03d}_{run_ts}_b{block_idx:02d}_{block_name}_POSTBLOCK_SLIDERS.csv"
        )
        write_csv_rows(path, rows)
        print(f"[{block_name}] Post-block slider responses saved to: {path}")

    return rows

def sample_points_in_circle(n, center, radius):
    cx, cy = center
    pts = []
    for _ in range(n):
        ang = random.random() * 2.0 * math.pi
        rr = radius * math.sqrt(random.random())
        x = cx + rr * math.cos(ang)
        y = cy + rr * math.sin(ang)
        pts.append((x, y))
    return pts

def make_trial_dots(n_dots, vblack_prop, center, radius):
    n_vblack = int(round(n_dots * vblack_prop))
    n_vwhite = n_dots - n_vblack

    pts = sample_points_in_circle(n_dots, center, radius)
    random.shuffle(pts)

    dots = []
    for i in range(n_dots):
        col = VBLACK if i < n_vblack else VWHITE
        vx = random.uniform(-VEL_INIT_RANGE, VEL_INIT_RANGE)
        vy = random.uniform(-VEL_INIT_RANGE, VEL_INIT_RANGE)
        dots.append({"x": pts[i][0], "y": pts[i][1], "vx": vx, "vy": vy, "col": col})

    random.shuffle(dots)
    return dots, n_vblack, n_vwhite

def calibration_summary_path(output_dir, participant_id, run_timestamp):
    return os.path.join(output_dir, f"calibration_p{int(participant_id):03d}_{run_timestamp}_PF.csv")


def find_latest_calibration_file(participant_id, output_dir="output", pilot=False):
    """
    Most recent calibration_pNNN_<timestamp>_PF.csv for this participant.
    Pilot sessions only see pilot calibrations and vice versa.
    """
    if not os.path.isdir(output_dir):
        return None
    prefix = f"calibration_p{int(participant_id):03d}_"
    files = [
        f for f in os.listdir(output_dir)
        if f.startswith(prefix) and f.endswith("_PF.csv") and ((PILOT_SUFFIX in f) == bool(pilot))
    ]
    if not files:
        return None
    files.sort()   # YYYYMMDD_HHMMSS timestamps sort chronologically
    return os.path.join(output_dir, files[-1])


def load_calibration_summary(csv_path):
    with open(csv_path, "r", newline="") as handle:
        row = next(csv.DictReader(handle), None)
    if not row:
        raise ValueError(f"Calibration file is empty: {csv_path}")
    calibration = {
        "delta_hard": float(row["delta_hard"]),
        "delta_easy": float(row["delta_easy"]),
        "easy_capped": int(float(row["easy_capped"])),
        "source": "file",
        "path": csv_path,
    }
    for key in ("delta_hard", "delta_easy"):
        if not (DELTA_MIN - 1e-12 <= calibration[key] <= DELTA_MAX + 1e-12):
            raise ValueError(f"{key}={calibration[key]} outside [{DELTA_MIN}, {DELTA_MAX}] in {csv_path}")
    return calibration


def resolve_saved_calibration(participant_id, output_dir="output", pilot=False):
    """
    Calibration for sessions that do not start with CALIBRATION (restarts and
    single-block runs). Falls back to population medians, flagged in the data
    as calibration_source = "fallback".
    """
    path = find_latest_calibration_file(participant_id, output_dir=output_dir, pilot=pilot)
    if path is not None:
        calibration = load_calibration_summary(path)
        print(
            f"[CALIBRATION] Loaded participant {participant_id} levels from {path}: "
            f"hard={calibration['delta_hard']:.4f}, easy={calibration['delta_easy']:.4f}, "
            f"easy_capped={calibration['easy_capped']}"
        )
        return calibration
    print(
        f"[CALIBRATION WARNING] No calibration file for participant {participant_id}"
        f"{' (pilot)' if pilot else ''} in {output_dir}; using population fallback levels "
        f"hard={FALLBACK_DELTA_HARD:.4f}, easy={FALLBACK_DELTA_EASY:.4f}."
    )
    return {
        "delta_hard": FALLBACK_DELTA_HARD,
        "delta_easy": FALLBACK_DELTA_EASY,
        "easy_capped": None,
        "source": "fallback",
        "path": None,
    }


def make_calibration_questplus(prior_file=None, seed=None):
    prior_file = QP_PRIOR_FILE if prior_file is None else prior_file
    if os.path.exists(prior_file):
        alphas, betas, lapses, prior, _meta = questplus_np.load_prior(prior_file)
        prior_source = os.path.basename(prior_file)
    else:
        print(f"[CALIBRATION WARNING] Prior file {prior_file} not found; using the diffuse prior.")
        alphas, betas, lapses = questplus_np.default_param_grids()
        prior = questplus_np.diffuse_prior(alphas, betas, lapses)
        prior_source = "diffuse"
    qp = questplus_np.QuestPlus(
        alphas=alphas,
        betas=betas,
        lapses=lapses,
        prior=prior,
        selection=QP_SELECTION,
        n_best=QP_N_BEST,
        targets=(HARD_TARGET_ACCURACY, EASY_TARGET_ACCURACY),
        rng=np.random.default_rng(seed),
    )
    qp.prior_source = prior_source
    return qp
  
  
def clamp(x, lo, hi):
    return lo if x < lo else hi if x > hi else x

def pick_vblack_prop_from_delta(delta, stimulus=None):
    """
    V-BLACK proportion 0.5 +/- delta. The sign follows the planned stimulus
    (BLACK -> more black dots); with no plan it is random.
    """
    delta = clamp(delta, DELTA_MIN, DELTA_MAX)
    if stimulus is None:
        sign = 1 if random.random() < 0.5 else -1
    else:
        sign = 1 if stimulus == "BLACK" else -1
    return clamp(0.5 + sign * delta, 0.001, 0.999)

# Smooth Brownian motion update for dots
def update_dots(dots, center, radius):
    cx, cy = center
    r_inner = radius - DOT_RADIUS

    for d in dots:
        # 1) gently perturb velocity (adds "Brownian" wandering but smooth)
        d["vx"] += random.gauss(0.0, VEL_WANDER_SD)
        d["vy"] += random.gauss(0.0, VEL_WANDER_SD)

        # 2) apply damping (inertia / low-pass filter)
        d["vx"] *= VEL_DAMPING
        d["vy"] *= VEL_DAMPING

        # 3) clamp speed to keep things stable
        speed = math.hypot(d["vx"], d["vy"])
        if speed > VEL_MAX:
            s = VEL_MAX / speed
            d["vx"] *= s
            d["vy"] *= s

        # 4) move
        d["x"] += d["vx"]
        d["y"] += d["vy"]

        # 5) keep inside circle (reflect velocity off boundary)
        dx = d["x"] - cx
        dy = d["y"] - cy
        dist = math.hypot(dx, dy)

        if dist > r_inner:
            # outward normal
            nx = dx / dist
            ny = dy / dist

            # put on boundary
            d["x"] = cx + nx * r_inner
            d["y"] = cy + ny * r_inner

            # reflect velocity: v' = v - 2*(v·n)*n
            vdotn = d["vx"] * nx + d["vy"] * ny
            d["vx"] -= 2.0 * vdotn * nx
            d["vy"] -= 2.0 * vdotn * ny

            # optional extra damping on collision to prevent "rattling"
            d["vx"] *= COLLISION_DAMPING
            d["vy"] *= COLLISION_DAMPING

def draw_petri_dish(surface, center, radius):
    # Fill: neutral mid-grey
    pygame.draw.circle(surface, DISH_FILL, center, radius, width=0)

    # Rings/edges: 
    pygame.draw.circle(surface, DISH_RING, center, radius + 3, width=3)
    pygame.draw.circle(surface, DISH_EDGE, center, radius + 1, width=1)

def draw_progress_bar(surface, trials_left, total_trials):
    x = WIDTH - PB_PAD - PB_W
    y = PB_PAD
    pygame.draw.rect(
        surface,
        LIGHT_GREY,
        (x, y, PB_W, PB_H),
        width=max(1, S(2)),
        border_radius=max(1, S(6)),
    )
    frac_done = (total_trials - trials_left) / float(total_trials)
    fill_w = int(PB_W * frac_done)
    if fill_w > 0:
        pygame.draw.rect(surface, WHITE, (x, y, fill_w, PB_H), border_radius=max(1, S(6)))

def run_participant_number_screen(screen, clock, font) -> Dict[str, Any]:
    """
    Initial screen before instructions.
    Requires numeric participant number input before continuing.
    Clickable "Continue" button is disabled until a number is entered.

    Returns:
      {"quit": True}                          on hard quit
      {"quit": False, "participant": <int>}   on success
    """
    prompt = "Enter participant number:"
    entry = ""
    active = True  # input box focused by default

    base_h = font.get_linesize()
    gap = int(base_h * 1.2)

    # Layout
    input_w = S(260)
    input_h = int(base_h * 1.6)          # already follows font size, keep
    btn_w   = S(180)
    btn_h   = int(base_h * 1.8)          # already follows font size, keep

    cx = WIDTH // 2
    cy = HEIGHT // 2

    prompt_y = cy - 2 * gap
    input_rect = pygame.Rect(cx - input_w // 2, cy - input_h // 2, input_w, input_h)
    btn_rect = pygame.Rect(cx - btn_w // 2, input_rect.bottom + gap, btn_w, btn_h)

    # Simple blink cursor
    blink_period = 0.55
    last_blink = time.perf_counter()
    cursor_on = True

    while True:
        clock.tick(FPS)

        now = time.perf_counter()
        if (now - last_blink) >= blink_period:
            cursor_on = not cursor_on
            last_blink = now

        for event in pygame.event.get():
            if event.type == pygame.QUIT:
                pass  # ignore window close button

            if event.type == pygame.KEYDOWN:
                if is_hard_quit_event(event):
                    return {"quit": True}

                # Allow Enter as a convenience *only if* valid
                if event.key in (pygame.K_RETURN, pygame.K_KP_ENTER):
                    if entry.isdigit() and len(entry) > 0:
                        return {"quit": False, "participant": int(entry)}
                    continue

                if active:
                    if event.key == pygame.K_BACKSPACE:
                        entry = entry[:-1]
                    else:
                        # digits only
                        ch = event.unicode
                        if ch.isdigit():
                            entry += ch

            if event.type == pygame.MOUSEBUTTONDOWN and event.button == 1:
                mx, my = event.pos

                # click input box toggles focus
                if input_rect.collidepoint(mx, my):
                    active = True
                else:
                    active = False

                # click Continue if enabled
                if btn_rect.collidepoint(mx, my):
                    if entry.isdigit() and len(entry) > 0:
                        return {"quit": False, "participant": int(entry)}

        # --- Draw ---
        screen.fill(BG_INSTRUCTIONS)

        # Prompt
        draw_text(screen, font, prompt, WHITE, (cx, prompt_y))

        # Input box
        border_col = WHITE if active else (140, 140, 140)
        pygame.draw.rect(screen, border_col, input_rect, max(1, S(2)))

        # Render entry + cursor
        show = entry
        if active and cursor_on:
            show = entry + "|"

        # keep text inside the box (simple left padding)
        pad_x   = S(10)
        text_surf = font.render(show, True, WHITE)
        text_pos = (input_rect.left + pad_x, input_rect.centery - text_surf.get_height() // 2)
        screen.blit(text_surf, text_pos)

        # Continue button (disabled until valid)
        enabled = entry.isdigit() and len(entry) > 0

        if enabled:
            pygame.draw.rect(screen, (50, 50, 50), btn_rect, 0)
            pygame.draw.rect(screen, WHITE, btn_rect, max(1, S(3)))
            label_col = WHITE
        else:
            pygame.draw.rect(screen, (35, 35, 35), btn_rect, 0)
            pygame.draw.rect(screen, (110, 110, 110), btn_rect, max(1, S(2)))
            label_col = (140, 140, 140)

        draw_text(screen, font, "Continue", label_col, btn_rect.center)

        flip_display()


def draw_participant_number_screen_state(screen, font, entry="", active=True, cursor_on=True):
    prompt = "Enter participant number:"

    base_h = font.get_linesize()
    gap = int(base_h * 1.2)

    input_w = S(260)
    input_h = int(base_h * 1.6)
    btn_w = S(180)
    btn_h = int(base_h * 1.8)

    cx = WIDTH // 2
    cy = HEIGHT // 2

    prompt_y = cy - 2 * gap
    input_rect = pygame.Rect(cx - input_w // 2, cy - input_h // 2, input_w, input_h)
    btn_rect = pygame.Rect(cx - btn_w // 2, input_rect.bottom + gap, btn_w, btn_h)

    screen.fill(BG_INSTRUCTIONS)
    draw_text(screen, font, prompt, WHITE, (cx, prompt_y))

    border_col = WHITE if active else (140, 140, 140)
    pygame.draw.rect(screen, border_col, input_rect, max(1, S(2)))

    show = entry
    if active and cursor_on:
        show = entry + "|"

    pad_x = S(10)
    text_surf = font.render(show, True, WHITE)
    text_pos = (input_rect.left + pad_x, input_rect.centery - text_surf.get_height() // 2)
    screen.blit(text_surf, text_pos)

    enabled = entry.isdigit() and len(entry) > 0
    if enabled:
        pygame.draw.rect(screen, (50, 50, 50), btn_rect, 0)
        pygame.draw.rect(screen, WHITE, btn_rect, max(1, S(3)))
        label_col = WHITE
    else:
        pygame.draw.rect(screen, (35, 35, 35), btn_rect, 0)
        pygame.draw.rect(screen, (110, 110, 110), btn_rect, max(1, S(2)))
        label_col = (140, 140, 140)

    draw_text(screen, font, "Continue", label_col, btn_rect.center)
    return {"input_rect": input_rect, "button_rect": btn_rect}


def draw_main_instruction_screen_state(
    screen,
    font_title,
    font_body,
    font_body_bold,
    key_black_name: str,
    key_white_name: str,
    button_enabled=True,
):
    title = "VIRUS DETECTION TASK"

    intro = (
        "As a reminder, we have identified two dangerous viruses. Unfortunately, the two strains are "
        "difficult to tell apart. Both are speckled BLACK and WHITE. The only difference "
        "visually is that one strain tends to have a little more BLACK, and the other "
        "tends to have a little more WHITE. For simplicity, we will call them V-BLACK and V-WHITE. "
        "You'll be shown a similar number of V-BLACK and V-WHITE samples. \n"
        "Your job is to evaluate the following samples to determine which virus is present.\n"
    )

    press1 = f"Press {key_black_name} if the sample looks more BLACK overall (V-BLACK)"
    press2 = f"Press {key_white_name} if the sample looks more WHITE overall (V-WHITE)"
    speed = "Try to respond as quickly and accurately as possible\n"

    content_x = S(120)
    content_w = WIDTH - S(240)

    line_spacing = S(10)
    blank_spacing = S(30)

    gap_title_to_body = S(30)
    gap_between_blocks = S(12)
    gap_before_speed = S(30)
    gap_body_to_button = S(40)

    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(WIDTH // 2 - btn_w // 2, 0, btn_w, btn_h)

    title_h = font_title.get_height()
    intro_h = _measure_wrapped_height(intro, font_body, content_w, line_spacing, blank_spacing)
    press1_h = _measure_wrapped_height(press1, font_body_bold, content_w, line_spacing, blank_spacing)
    press2_h = _measure_wrapped_height(press2, font_body_bold, content_w, line_spacing, blank_spacing)
    speed_h = _measure_wrapped_height(speed, font_body, content_w, line_spacing, blank_spacing)

    total_h = (
        title_h
        + gap_title_to_body
        + intro_h
        + gap_between_blocks + press1_h
        + gap_between_blocks + press2_h
        + gap_before_speed + speed_h
        + gap_body_to_button
        + btn_h
    )

    start_y = HEIGHT // 2 - total_h // 2
    btn_rect.y = start_y + total_h - btn_h

    screen.fill(BG_INSTRUCTIONS)

    y = start_y
    title_img = font_title.render(title, True, WHITE)
    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y))

    body_rect = (content_x, 0, content_w, HEIGHT)

    y += title_h + gap_title_to_body
    y = _draw_wrapped_at(screen, intro, font_body, WHITE, body_rect, y, line_spacing, blank_spacing)
    y += gap_between_blocks
    y = _draw_wrapped_at(screen, press1, font_body_bold, WHITE, body_rect, y, line_spacing, blank_spacing)
    y += gap_between_blocks
    y = _draw_wrapped_at(screen, press2, font_body_bold, WHITE, body_rect, y, line_spacing, blank_spacing)
    y += gap_before_speed
    _draw_wrapped_at(screen, speed, font_body, WHITE, body_rect, y, line_spacing, blank_spacing)

    draw_button(screen, btn_rect, "Continue", font_body, enabled=button_enabled)
    return {"button_rect": btn_rect}


def draw_block_instruction_slide_state(
    screen,
    font_title,
    font_body,
    block_name: str,
    block_cfg=None,
    slide_idx=0,
    button_enabled=True,
):
    payload = get_block_instruction_payload(block_name, block_cfg=block_cfg)
    title = payload["title"]
    slides = payload["slides"]
    body = slides[slide_idx]

    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(WIDTH // 2 - btn_w // 2, 0, btn_w, btn_h)

    content_x = S(120)
    content_w = WIDTH - S(240)

    line_spacing = S(10)
    blank_spacing = S(30)

    gap_title_to_body = S(26)
    gap_body_to_button = S(32)

    title_h = font_title.get_height() if slide_idx == 0 else 0
    body_h = _measure_wrapped_height(body, font_body, content_w, line_spacing, blank_spacing)

    total_h = title_h + gap_title_to_body + body_h + gap_body_to_button + btn_h
    start_y = HEIGHT // 2 - total_h // 2

    y = start_y
    if slide_idx == 0:
        y += title_h + gap_title_to_body

    button_y = y + body_h + gap_body_to_button
    btn_rect.y = int(button_y)

    screen.fill(BG_INSTRUCTIONS)

    y_draw = start_y
    if slide_idx == 0:
        title_img = font_title.render(title, True, WHITE)
        screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y_draw))
        y_draw += title_h + gap_title_to_body

    body_rect = (content_x, 0, content_w, HEIGHT)
    _draw_wrapped_at(
        screen,
        body,
        font_body,
        WHITE,
        body_rect,
        y_draw,
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
    )

    draw_button(screen, btn_rect, "Continue", font_body, enabled=button_enabled)
    return {"button_rect": btn_rect}


def draw_begin_block_screen_state(screen, font_body, block_cfg):
    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        [block_title(block_cfg["name"], block_cfg=block_cfg), "Press any key to begin"],
        font_body,
        WHITE,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )


def run_start_lines(run_cfg):
    """Text of the screen before each run: the block's trial range, since participants never see "run"."""
    n_run = run_cfg["RUN_N_TRIALS"]
    first = (run_cfg["RUN_IDX"] - 1) * n_run + 1
    return [f"TRIALS {first}\u2013{first + n_run - 1} OF {run_cfg['N_RUNS'] * n_run}", "Press any key to continue"]


def draw_run_start_screen_state(screen, font_body, run_cfg):
    """Trial range shown before each run of a condition; flip_display() adds the run's border."""
    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        run_start_lines(run_cfg),
        font_body,
        WHITE,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )


def dish_center():
    """Centre of the sample dish; the fixation cross is drawn here too."""
    return (WIDTH // 2, HEIGHT // 2 + S(DISH_CENTER_DY_BASE))


def draw_fixation_screen_state(screen):
    screen.fill(BG)
    draw_fixation_cross(
        screen,
        center=dish_center(),
        size=FIX_SIZE,
        color=FIX_COLOR,
        thickness=FIX_THICKNESS,
    )


def draw_feedback_screen_state(
    screen,
    font,
    msg,
    bg_color=BG,
    text_color=WHITE,
    prompt_text="Press any key to continue",
    prompt_font=None,
    prompt_color=WHITE,
):
    """Feedback word and prompt, centred on a dark panel so the coloured word is easy to read."""
    if prompt_font is None:
        prompt_font = font

    screen.fill(bg_color)

    img = font.render(msg, True, text_color)
    pimg = prompt_font.render(prompt_text, True, prompt_color)
    gap = S(16)
    content_w = max(img.get_width(), pimg.get_width())
    content_h = img.get_height() + gap + pimg.get_height()

    panel = pygame.Rect(0, 0, content_w + 2 * S(FEEDBACK_PANEL_PAD_X_BASE),
                        content_h + 2 * S(FEEDBACK_PANEL_PAD_Y_BASE))
    panel.center = (WIDTH // 2, HEIGHT // 2)
    pygame.draw.rect(screen, FEEDBACK_PANEL_COLOR, panel, border_radius=S(10))

    top = panel.top + S(FEEDBACK_PANEL_PAD_Y_BASE)
    screen.blit(img, (WIDTH // 2 - img.get_width() // 2, top))
    screen.blit(pimg, (WIDTH // 2 - pimg.get_width() // 2, top + img.get_height() + gap))


def draw_block_complete_screen_state(screen, font_body, block_name, block_cfg=None):
    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        [
            f"{block_title(block_name, block_cfg=block_cfg)} COMPLETE",
            "Press any key to continue",
        ],
        font_body,
        WHITE,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )


def draw_questionnaire_intro_screen_state(screen, font_title, font_body,
                                          title=TRUST_INTRO_TITLE, body=TRUST_INTRO_BODY):
    prompt = "Press any key to continue"

    screen.fill(BG_INSTRUCTIONS)

    content_width = WIDTH - S(240)
    content_x = S(120)

    line_spacing = S(10)
    blank_spacing = S(24)

    body_items = layout_rich_text_blocks(body, font_body, max_width=content_width)
    body_height = measure_rich_block_height(
        body_items,
        font_body,
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
    )

    title_height = font_title.get_height()
    prompt_height = font_body.get_height()
    block_gap = S(30)

    total_height = title_height + block_gap + body_height + block_gap + prompt_height
    start_y = HEIGHT // 2 - total_height // 2

    title_img = font_title.render(title, True, WHITE)
    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, start_y))

    body_y = start_y + title_height + block_gap
    draw_rich_text_centered(
        surface=screen,
        text=body,
        font=font_body,
        base_color=WHITE,
        rect=(content_x, body_y, content_width, body_height),
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
        vert_center=False,
    )

    prompt_y = body_y + body_height + block_gap
    draw_text(screen, font_body, prompt, WHITE, (WIDTH // 2, prompt_y + prompt_height // 2))


def draw_likert_question_screen_state(
    screen,
    font,
    item,
    scale_min=QUESTION_SCALE_MIN,
    scale_max=QUESTION_SCALE_MAX,
    current_idx=None,
    slider_moved=False,
    button_enabled=False,
):
    question = item["question"]
    valid_values = list(range(scale_min, scale_max + 1))
    anchor_labels = [
        "Strongly disagree",
        "Disagree",
        "Neither agree nor disagree",
        "Agree",
        "Strongly agree",
    ]

    if current_idx is None:
        current_idx = len(valid_values) // 2
    current_idx = _clamp_int(current_idx, 0, len(valid_values) - 1)

    content_w = WIDTH - S(240)
    content_x = S(120)
    cx = WIDTH // 2

    track_w = min(S(760), content_w)
    track_h = max(2, S(8))
    knob_r = max(6, S(12))

    track_x = cx - track_w // 2
    track_y = HEIGHT // 2

    if len(valid_values) == 1:
        tick_xs = [track_x + track_w // 2]
    else:
        tick_xs = [
            track_x + int(round(i * track_w / (len(valid_values) - 1)))
            for i in range(len(valid_values))
        ]

    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(cx - btn_w // 2, track_y + S(170), btn_w, btn_h)
    q_rect = (content_x, track_y - S(220), content_w, S(180))

    screen.fill(BG_INSTRUCTIONS)

    draw_rich_text_centered(
        surface=screen,
        text=question,
        font=font,
        base_color=WHITE,
        rect=q_rect,
        line_spacing=S(10),
        blank_spacing=S(18),
        vert_center=True,
    )

    current_label = anchor_labels[current_idx]
    label_font = load_font(FONT_LIGHT, max(10, S(FONT_BODY_BASE)))
    draw_rich_text_centered(
        surface=screen,
        text=current_label,
        font=label_font,
        base_color=WHITE,
        rect=(content_x, track_y - S(85), content_w, S(40)),
        line_spacing=S(4),
        blank_spacing=S(8),
        vert_center=True,
    )

    track_rect = pygame.Rect(track_x, track_y, track_w, track_h)
    pygame.draw.rect(screen, LIGHT_GREY, track_rect, border_radius=max(1, S(6)))

    knob_x = tick_xs[current_idx]
    fill_w = knob_x - track_x
    if fill_w > 0:
        fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
        pygame.draw.rect(screen, WHITE, fill_rect, border_radius=max(1, S(6)))

    for tx in tick_xs:
        pygame.draw.line(
            screen,
            WHITE,
            (tx, track_y - S(10)),
            (tx, track_y + track_h + S(10)),
            max(1, S(2)),
        )

    knob_y = track_y + track_h // 2
    pygame.draw.circle(screen, WHITE, (knob_x, knob_y), knob_r)

    end_label_font = load_font(FONT_LIGHT, max(9, S(FONT_SMALL_BASE)))
    left_img = end_label_font.render(anchor_labels[0], True, WHITE)
    right_img = end_label_font.render(anchor_labels[-1], True, WHITE)
    labels_y = track_y + S(26)
    screen.blit(left_img, (track_x, labels_y))
    screen.blit(right_img, (track_x + track_w - right_img.get_width(), labels_y))

    hint_y = track_y + S(120)
    draw_text(screen, font, "Drag the slider to respond", WHITE, (cx, hint_y))

    draw_button(screen, btn_rect, "Continue", font, enabled=slider_moved and button_enabled)
    return {"button_rect": btn_rect}


def draw_slider_question_screen_state(
    screen,
    font_title,
    font_body,
    question: str,
    initial_value: int = 50,
    anchors=None,
    slider_moved=False,
    button_enabled=False,
    word_styles=None,
):
    if anchors is None:
        anchors = ACCURACY_SLIDER_ANCHORS

    value = _clamp_int(int(initial_value), 0, 100)

    content_w = WIDTH - S(240)
    content_x = S(120)

    track_w = min(S(760), content_w)
    track_h = max(2, S(8))
    knob_r = max(6, S(12))

    cx = WIDTH // 2
    track_x = cx - track_w // 2
    track_y = HEIGHT // 2
    track_rect = pygame.Rect(track_x, track_y, track_w, track_h)

    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(cx - btn_w // 2, track_y + S(240), btn_w, btn_h)
    q_rect = (content_x, track_y - S(240), content_w, S(180))

    def value_to_x(v):
        return track_x + int(round((v / 100.0) * track_w))

    tick_positions = [value_to_x(v) for v, _ in anchors]

    screen.fill(BG_INSTRUCTIONS)

    draw_rich_text_centered(
        surface=screen,
        text=question,
        font=font_body,
        base_color=WHITE,
        rect=q_rect,
        line_spacing=S(10),
        blank_spacing=S(18),
        vert_center=True,
        word_fonts=body_word_fonts(word_styles),
    )

    val_txt = f"{value}%"
    val_img = font_title.render(val_txt, True, WHITE)
    screen.blit(val_img, (cx - val_img.get_width() // 2, track_y - S(80)))

    pygame.draw.rect(screen, LIGHT_GREY, track_rect, border_radius=max(1, S(6)))

    fill_w = value_to_x(value) - track_x
    if fill_w > 0:
        fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
        pygame.draw.rect(screen, WHITE, fill_rect, border_radius=max(1, S(6)))

    for tx in tick_positions:
        pygame.draw.line(
            screen,
            WHITE,
            (tx, track_y - S(10)),
            (tx, track_y + track_h + S(10)),
            max(1, S(2)),
        )

    knob_x = value_to_x(value)
    knob_y = track_y + track_h // 2
    pygame.draw.circle(screen, WHITE, (knob_x, knob_y), knob_r)

    label_font = load_font(FONT_LIGHT, max(8, S(FONT_SMALL_BASE)))
    label_y = track_y + S(34)
    for (_val, text), tx in zip(anchors, tick_positions):
        draw_rich_text_centered(
            surface=screen,
            text=text,
            font=label_font,
            base_color=WHITE,
            rect=(tx - S(140), label_y, S(280), S(110)),
            line_spacing=S(4),
            blank_spacing=S(8),
            vert_center=False,
        )

    hint_y = track_y + S(170)
    draw_text(screen, font_body, "Drag the slider to respond", WHITE, (cx, hint_y))

    draw_button(screen, btn_rect, "Continue", font_body, enabled=slider_moved and button_enabled)
    return {"button_rect": btn_rect}


def draw_final_complete_screen_state(screen, font_body, perf_score=80.0):
    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        [
            "EXPERIMENT COMPLETE",
            f"Performance score: {perf_score:.1f}% correct",
            "Please alert the experimenter now",
        ],
        font_body,
        WHITE,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )


def run_instructions(screen, font_title, font_body, font_body_bold, clock,
                     key_black_name: str, key_white_name: str,
                     min_show_ms=250):

    title = "VIRUS DETECTION TASK"

    intro = (
        "As a reminder, we have identified two dangerous viruses. Unfortunately, the two strains are "
        "difficult to tell apart. Both are speckled BLACK and WHITE. The only difference "
        "visually is that one strain tends to have a little more BLACK, and the other "
        "tends to have a little more WHITE. For simplicity, we will call them V-BLACK and V-WHITE. "
        "You'll be shown a similar number of V-BLACK and V-WHITE samples. \n"
        "Your job is to evaluate the following samples to determine which virus is present.\n"
    )

    press1 = f"Press {key_black_name} if the sample looks more BLACK overall (V-BLACK)"
    press2 = f"Press {key_white_name} if the sample looks more WHITE overall (V-WHITE)"
    speed  = "Try to respond as quickly and accurately as possible\n"

    # ---- Layout constants ----
    content_x = S(120)
    content_w = WIDTH - S(240)

    line_spacing  = S(10)
    blank_spacing = S(30)

    gap_title_to_body = S(30)
    gap_between_blocks = S(12)
    gap_before_speed = S(30)
    gap_body_to_button = S(40)

    # Continue button
    btn_w = S(220)
    btn_h = S(64)
    btn_rect = pygame.Rect(WIDTH // 2 - btn_w // 2, 0, btn_w, btn_h)

    # ---- Measure heights ----
    title_h = font_title.get_height()

    intro_h  = _measure_wrapped_height(intro,  font_body,      content_w, line_spacing, blank_spacing)
    press1_h = _measure_wrapped_height(press1, font_body_bold, content_w, line_spacing, blank_spacing)
    press2_h = _measure_wrapped_height(press2, font_body_bold, content_w, line_spacing, blank_spacing)
    speed_h  = _measure_wrapped_height(speed,  font_body,      content_w, line_spacing, blank_spacing)

    total_h = (
        title_h
        + gap_title_to_body
        + intro_h
        + gap_between_blocks + press1_h
        + gap_between_blocks + press2_h
        + gap_before_speed + speed_h
        + gap_body_to_button
        + btn_h
    )

    start_y = HEIGHT // 2 - total_h // 2

    # Button position
    btn_rect.y = start_y + total_h - btn_h

    t0 = pygame.time.get_ticks()

    while True:
        clock.tick(FPS)
        elapsed = pygame.time.get_ticks() - t0
        enabled = elapsed >= min_show_ms

        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass

            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    quit_clean()

            if ev.type == pygame.MOUSEBUTTONDOWN and ev.button == 1:
                if enabled and btn_rect.collidepoint(ev.pos):
                    return

        screen.fill(BG_INSTRUCTIONS)

        # ---- Draw title ----
        y = start_y
        title_img = font_title.render(title, True, WHITE)
        screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y))

        body_rect = (content_x, 0, content_w, HEIGHT)

        y += title_h + gap_title_to_body
        y = _draw_wrapped_at(screen, intro,  font_body,      WHITE, body_rect, y, line_spacing, blank_spacing)
        y += gap_between_blocks
        y = _draw_wrapped_at(screen, press1, font_body_bold, WHITE, body_rect, y, line_spacing, blank_spacing)
        y += gap_between_blocks
        y = _draw_wrapped_at(screen, press2, font_body_bold, WHITE, body_rect, y, line_spacing, blank_spacing)
        y += gap_before_speed
        _draw_wrapped_at(screen, speed, font_body, WHITE, body_rect, y, line_spacing, blank_spacing)

        draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

        flip_display()
  
  
def infer_block_type(block_name: str) -> str:
    return "AIDED" if block_name in AIDED_BLOCK_NAMES else block_name


def get_block_instruction_payload(block_name: str, block_cfg=None) -> dict:
    """
    Returns {"title": str, "slides": list[str]}. Aided blocks after the first
    (SHOW_FULL_INTRO False) get the one-slide AIDED_AGAIN reminder.
    """
    key = block_type(block_cfg) if block_cfg else infer_block_type(block_name)
    if key == "AIDED" and block_cfg and not block_cfg.get("SHOW_FULL_INTRO", True):
        key = "AIDED_AGAIN"
    payload = BLOCK_INSTRUCTIONS[key]
    return {"title": payload["title"], "slides": list(payload["slides"])}


def block_title(block_name: str, block_cfg=None) -> str:
    """Neutral title for the begin and block-complete screens."""
    btype = block_type(block_cfg) if block_cfg else infer_block_type(block_name)
    return "AIDED BLOCK" if btype == "AIDED" else "MANUAL BLOCK"


def run_block_instructions(
    screen,
    font_title,
    font_body,
    clock,
    block_name: str,
    block_cfg=None,
    min_show_ms=250
):
    payload = get_block_instruction_payload(block_name, block_cfg=block_cfg)
    title = payload["title"]
    slides = payload["slides"]

    for slide_idx, body in enumerate(slides):
        btn_w = S(220)
        btn_h = S(64)
        btn_rect = pygame.Rect(
            WIDTH // 2 - btn_w // 2,
            0,   # set after layout
            btn_w,
            btn_h
        )

        content_x = S(120)
        content_w = WIDTH - S(240)

        line_spacing  = S(10)
        blank_spacing = S(30)

        gap_title_to_body   = S(26)
        gap_body_to_button  = S(32)

        title_h = font_title.get_height() if slide_idx == 0 else 0
        body_h  = _measure_wrapped_height(body, font_body, content_w, line_spacing, blank_spacing)

        total_h = title_h + gap_title_to_body + body_h + gap_body_to_button + btn_h
        start_y = HEIGHT // 2 - total_h // 2

        # Position button after layout is known
        y = start_y
        if slide_idx == 0:
            y += title_h + gap_title_to_body

        button_y = y + body_h + gap_body_to_button
        btn_rect.y = int(button_y)

        t0 = pygame.time.get_ticks()

        while True:
            clock.tick(FPS)
            elapsed = pygame.time.get_ticks() - t0
            enabled = elapsed >= min_show_ms

            for ev in pygame.event.get():
                if ev.type == pygame.QUIT:
                    pass

                if ev.type == pygame.KEYDOWN:
                    if is_hard_quit_event(ev):
                        quit_clean()

                if ev.type == pygame.MOUSEBUTTONDOWN and ev.button == 1:
                    if enabled and btn_rect.collidepoint(ev.pos):
                        break
            else:
                screen.fill(BG_INSTRUCTIONS)

                y_draw = start_y

                # Draw title only on first slide
                if slide_idx == 0:
                    title_img = font_title.render(title, True, WHITE)
                    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y_draw))
                    y_draw += title_h + gap_title_to_body

                body_rect = (content_x, 0, content_w, HEIGHT)

                _draw_wrapped_at(
                    screen,
                    body,
                    font_body,
                    WHITE,
                    body_rect,
                    y_draw,
                    line_spacing=line_spacing,
                    blank_spacing=blank_spacing
                )

                draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

                flip_display()
                continue

            break
        
    
def show_feedback_screen(
    screen,
    clock,
    font,
    msg,
    bg_color=BG,
    text_color=(255, 255, 255),
    prompt_text="Press any key to continue",
    prompt_font=None,
    prompt_color=WHITE,
    min_show_ms=250,   # prevents accidental carry-through from the response key
):
    """
    Shows feedback text + prompt, and waits until ANY keypress.
    Window close ignored; hard-quit (Option/Alt+Q) still works.
    """
    if prompt_font is None:
        prompt_font = font

    t0 = pygame.time.get_ticks()

    while True:
        clock.tick(FPS)
        elapsed = pygame.time.get_ticks() - t0

        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass  # ignore window close button
            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    quit_clean()
                if elapsed >= min_show_ms:
                    return  # any key continues

        draw_feedback_screen_state(
            screen, font, msg, bg_color=bg_color, text_color=text_color,
            prompt_text=prompt_text, prompt_font=prompt_font, prompt_color=prompt_color,
        )

        flip_display()


def press_any_key_screen(
    screen,
    clock,
    font,
    msg="Press any key to continue",
    bg_color=BG_INSTRUCTIONS,
    text_color=WHITE,
    min_show_ms=250,
):
    """
    Blocking inter-trial screen: shows centered text and waits for any keypress.
    Window close button ignored; hard-quit (Option/Alt+Q) still works.
    """
    screen.fill(bg_color)
    draw_text(screen, font, msg, text_color, (WIDTH // 2, HEIGHT // 2))
    flip_display()

    wait_for_keypress(clock, min_show_ms=min_show_ms)


def fixation_cross_screen(screen, clock, ms):
    t0 = pygame.time.get_ticks()
    center = dish_center()

    while pygame.time.get_ticks() - t0 < ms:
        clock.tick(FPS)
        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass
            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    quit_clean()

        screen.fill(BG)

        # Fixation cross at the dish centre, where the sample appears
        draw_fixation_cross(
            screen,
            center=center,
            size=FIX_SIZE,
            color=FIX_COLOR,
            thickness=FIX_THICKNESS
        )

        flip_display()


def response_label_layout(font_small):
    """The two response-label columns: {"D": rect, "J": rect, "line_gap": px}.

    D's column is always on the left and J's on the right, at the bottom of the
    screen inside the run border, each the width of its widest possible text
    (V-BLACK, V-WHITE, Press D, Press J), as in pygame_virus_eye_tracking.
    """
    line_gap = max(1, S(RESP_LABEL_LINE_GAP_BASE))
    col_w = max(font_small.size(t)[0] for t in ("V-BLACK", "V-WHITE", "Press D", "Press J"))
    block_h = 2 * font_small.get_height() + line_gap
    top = HEIGHT - S(RESP_LABEL_BOTTOM_MARGIN_BASE) - block_h
    inner = S(RESP_LABEL_INNER_X_BASE)
    cx = WIDTH // 2
    return {
        "D": pygame.Rect(cx - inner - col_w, top, col_w, block_h),
        "J": pygame.Rect(cx + inner, top, col_w, block_h),
        "line_gap": line_gap,
    }


def draw_trial_prompt_stacked(screen, font_small, key_black_name: str, key_white_name: str):
    """
    Response labels, always laid out as:

        (LEFT COLUMN, key D)          (RIGHT COLUMN, key J)
        meaning (V-BLACK / V-WHITE)   meaning
        Press D                       Press J

    at the positions of response_label_layout(). The meaning (V-BLACK vs
    V-WHITE) and the text colour (black vs white) follow the participant's key
    mapping. Returns the layout.
    """
    lay = response_label_layout(font_small)
    meaning_by_key = {key_black_name: "BLACK", key_white_name: "WHITE"}
    for key in ("D", "J"):
        black = meaning_by_key.get(key, "WHITE") == "BLACK"
        colour = BLACK if black else WHITE
        rect = lay[key]
        top_img = font_small.render("V-BLACK" if black else "V-WHITE", True, colour)
        bottom_img = font_small.render(f"Press {key}", True, colour)
        screen.blit(top_img, top_img.get_rect(midtop=(rect.centerx, rect.top)))
        screen.blit(bottom_img, bottom_img.get_rect(
            midtop=(rect.centerx, rect.top + font_small.get_height() + lay["line_gap"])))
    return lay

def make_aid_recommendation(stimulus, aid_correct):
    """Aid label for a trial whose correctness was fixed by the run schedule."""
    if aid_correct:
        return stimulus, True
    other = "WHITE" if stimulus == "BLACK" else "BLACK"
    return other, False


def draw_aid_recommendation_top_center(
    screen,
    font_label,   # small font for "AID JUDGES:"
    font_main,    # large font for recommendation
    rec_label,
    show_value=True,
    dish_top_limit=None,
):
    cx = WIDTH // 2
    top_padding = S(RUN_BORDER_WIDTH_BASE + 12)   # clear of the run border
    line_gap = max(1, S(4))

    img_label = font_label.render("AID JUDGES:", True, WHITE)
    img_main = None
    if show_value:
        col = MASKED_AID_COLOR if rec_label == MASKED_AID_LABEL else COLOR_TOKENS_AID.get(rec_label, WHITE)
        img_main = font_main.render(f"{rec_label}", True, col)

    total_height = img_label.get_height()
    if img_main is not None:
        total_height += line_gap + img_main.get_height()

    y0 = top_padding
    if dish_top_limit is not None:
        max_bottom = dish_top_limit - S(18)
        y0 = min(y0, max_bottom - total_height)
        y0 = max(S(4), y0)

    screen.blit(img_label, (cx - img_label.get_width() // 2, y0))

    value_rect = None
    if img_main is not None:
        value_rect = img_main.get_rect(midtop=(cx, y0 + img_label.get_height() + line_gap))
        screen.blit(img_main, value_rect)

    return {
        "label_rect": img_label.get_rect(midtop=(cx, y0)),
        "value_rect": value_rect,
        "detail_rects": [],
    }


def parse_cli_args(argv=None):
    parser = argparse.ArgumentParser(
        description="Virus detection task: QUEST+ calibration, then one manual and three aided conditions.",
    )
    parser.add_argument(
        "--block",
        type=str,
        default=None,
        help="Run only this block of the participant's session: "
             f"{', '.join(SESSION_BLOCK_NAMES)}.",
    )
    parser.add_argument(
        "--start-block",
        type=str,
        default=None,
        help="Resume the participant's session from this block (inclusive) after a crash, e.g. SHARED. "
             "The block restarts from its first run.",
    )
    parser.add_argument(
        "--pilot",
        action="store_true",
        help="Short end-to-end session (60 calibration trials, runs of 10 trials); "
             f"output files are suffixed {PILOT_SUFFIX}.",
    )
    parser.add_argument(
        "--propensity",
        action="store_true",
        help="Ask the propensity-to-trust items only (before the instruction slides), save them and exit. "
             "No trials run, so display timing is not verified.",
    )
    parser.add_argument(
        "--allow-no-vsync",
        action="store_true",
        help="DEVELOPMENT ONLY: continue if vsync cannot be verified (recorded as display_sync="
             "'unverified_override'). Never use for data collection.",
    )
    args = parser.parse_args(argv)

    for attr in ("block", "start_block"):
        value = getattr(args, attr)
        if value is not None:
            value = value.upper()
            if value not in SESSION_BLOCK_NAMES:
                parser.error(f"--{attr.replace('_', '-')} must be one of: {', '.join(SESSION_BLOCK_NAMES)}")
            setattr(args, attr, value)
    if args.block is not None and args.start_block is not None:
        parser.error("use either --block or --start-block, not both")
    if args.propensity and (args.block is not None or args.start_block is not None):
        parser.error("--propensity runs no blocks; do not combine it with --block or --start-block")
    return args
  

def session_trial_offset(participant_id: int, block_name, pilot=False):
    """Number of designed session trials before ``block_name`` (for global_trial)."""
    total = 0
    for block in build_blocks_for_participant(participant_id, pilot=pilot):
        if block["name"] == block_name:
            return total
        total += int(block["N_TRIALS"])
    raise ValueError(f"Unknown block {block_name}")


def select_session_blocks(participant_id: int, block=None, start_block=None, pilot=False):
    """The participant's session, optionally one block or from a resume point."""
    blocks = build_blocks_for_participant(participant_id, pilot=pilot)
    names = [b["name"] for b in blocks]
    if block is not None:
        return [blocks[names.index(block)]]
    if start_block is not None:
        return blocks[names.index(start_block):]
    return blocks


def set_display_info(info):
    """Record the launch's display sync; trial frames are uncapped once vsync is verified."""
    global DISPLAY_INFO, FRAME_RATE_CAP
    DISPLAY_INFO = info
    FRAME_RATE_CAP = 0 if info.sync_mode == display_timing.SYNC_VERIFIED else FPS


def create_display_surface(allow_no_vsync=False):
    """
    Create the task window once: vsync-locked SCALED window at the desktop size
    (fullscreen) or BASE_W x BASE_H (windowed), verified before the session
    starts. Raises display_timing.DisplayTimingError if vsync cannot be
    verified, unless allow_no_vsync (development only; recorded in the data).
    """
    screen, info = display_timing.create_task_display(
        fullscreen=FULLSCREEN,
        windowed_size=(BASE_W, BASE_H),
        allow_no_vsync=allow_no_vsync,
    )
    set_display_info(info)
    return screen, info


def display_trial_fields():
    return {
        "display_sync": DISPLAY_INFO.sync_mode,
        "display_refresh_hz": DISPLAY_INFO.refresh_hz,
    }


def write_display_check(output_dir, participant_id, run_timestamp, info=None):
    """One row per launch: results_pNNN_<ts>_DISPLAY_CHECK.csv."""
    info = DISPLAY_INFO if info is None else info
    os.makedirs(output_dir, exist_ok=True)
    path = os.path.join(output_dir, f"results_p{participant_id:03d}_{run_timestamp}_DISPLAY_CHECK.csv")
    write_csv_rows(path, [{"participant_id": participant_id, "run_timestamp": run_timestamp, **info.as_row()}])
    print(f"[DISPLAY] Check saved to: {path}")
    return path


def initialize_ui_metrics(screen):
    global WIDTH, HEIGHT
    WIDTH, HEIGHT = screen.get_size()

    global UI_SCALE
    UI_SCALE = compute_ui_scale(WIDTH, HEIGHT)
    print("[UI_SCALE]", UI_SCALE, "for", WIDTH, "x", HEIGHT)

    global DISH_RADIUS, DOT_RADIUS, VEL_WANDER_SD, VEL_MAX, VEL_INIT_RANGE
    DISH_RADIUS = S(DISH_RADIUS_BASE)
    DOT_RADIUS = max(1, S(DOT_RADIUS_BASE))
    VEL_WANDER_SD = SF(VEL_WANDER_SD_BASE)
    VEL_MAX = SF(VEL_MAX_BASE)
    VEL_INIT_RANGE = SF(VEL_INIT_RANGE_BASE)

    global FIX_SIZE, FIX_THICKNESS, PB_W, PB_H, PB_PAD
    FIX_SIZE = S(FIX_SIZE_BASE)
    FIX_THICKNESS = max(1, S(FIX_THICKNESS_BASE))
    PB_W = S(PB_W_BASE)
    PB_H = S(PB_H_BASE)
    PB_PAD = S(PB_PAD_BASE)


def load_ui_fonts():
    return {
        "title": load_font(FONT_LIGHT, max(12, S(FONT_TITLE_BASE))),
        "body": load_font(FONT_LIGHT, max(10, S(FONT_BODY_BASE))),
        "body_bold": load_font(FONT_BOLD, max(10, S(FONT_BODY_BASE))),
        "small": load_font(FONT_LIGHT, max(9, S(FONT_SMALL_BASE))),
        "aid_label": load_font(FONT_LIGHT, max(9, S(FONT_AID_LABEL_BASE))),
        "aid": load_font(FONT_BOLD, max(10, S(FONT_AID_BASE))),
        "feedback": load_font(FONT_BOLD, max(12, S(FONT_TITLE_BASE))),
    }


def choose_blocks_to_run(args, participant_id):
    blocks_to_run = select_session_blocks(
        participant_id,
        block=getattr(args, "block", None),
        start_block=getattr(args, "start_block", None),
        pilot=bool(getattr(args, "pilot", False)),
    )
    alloc = counterbalance_allocation_for_participant(participant_id)
    colours = ", ".join(f"{d}={alloc['colour_mapping'][d][0]}" for d in DIFFICULTY_LEVELS)
    starts = ", ".join(f"{name} ({start} first)"
                       for name, start in zip(alloc["block_order"], alloc["start_difficulties"]))
    print(
        "[SESSION]",
        participant_id,
        f"counterbalance row {alloc['counterbalance_row']}/{COUNTERBALANCE_CYCLE_N}:",
        f"{starts}; {colours}",
        "(pilot)" if getattr(args, "pilot", False) else "",
    )
    print("[BLOCK ORDER]", [b["name"] for b in blocks_to_run])
    return blocks_to_run


def prepare_block_state(block_cfg, calibration=None, rng=random, qp_seed=None):
    """
    Trial plan for one block. Every plan entry has difficulty, stimulus,
    is_warmup, delta and aid_correct_planned, plus run_idx in the conditions.
    CALIBRATION deltas after the warm-up are chosen trial by trial by QUEST+
    (block_state["next_delta"]).
    """
    btype = block_type(block_cfg)
    n_trials = int(block_cfg["N_TRIALS"])
    state = {
        "block_type": btype,
        "calibration": calibration,
        "qp": None,
        "next_delta": None,
        "n_fit_trials": 0,
        "fit_correct": [],
        "trial_plan": None,
    }

    if btype == "CALIBRATION":
        n_warmup = min(int(block_cfg.get("N_WARMUP") or 0), n_trials)
        warmup = calibration_warmup_deltas(n_warmup)
        colours = build_calibration_colours(n_trials, rng=rng)
        state["trial_plan"] = [
            {
                "difficulty": "warmup" if i < n_warmup else "calibration",
                "stimulus": colours[i],
                "is_warmup": i < n_warmup,
                "delta": warmup[i] if i < n_warmup else None,
                "aid_correct_planned": None,
            }
            for i in range(n_trials)
        ]
        state["qp"] = make_calibration_questplus(seed=qp_seed)
        state["next_delta"] = state["qp"].next_stim()
        return state

    if calibration is None:
        raise ValueError(f"Block {block_cfg['name']} needs calibrated hard/easy levels.")
    deltas = {"hard": calibration["delta_hard"], "easy": calibration["delta_easy"]}
    plan = build_condition_schedule(block_cfg["CONDITION"], block_cfg["START_DIFFICULTY"],
                                    block_cfg["RUN_N_TRIALS"], n_runs=block_cfg["N_RUNS"], rng=rng)
    for item in plan:
        item["is_warmup"] = False
        item["delta"] = deltas[item["difficulty"]]
    state["trial_plan"] = plan
    return state


def show_block_intro(screen, clock, fonts, block_cfg, key_black_name, key_white_name):
    """
    Full task reminder when block_cfg["SHOW_FULL_INTRO"] (first block of a
    launch, CALIBRATION and the first aided block), then the block's slides.
    CALIBRATION, which has no runs, ends with a begin screen; the conditions
    go on to the screen of their first run (show_run_start).
    """
    if block_cfg.get("SHOW_FULL_INTRO", True):
        run_instructions(
            screen,
            fonts["title"],
            fonts["body"],
            fonts["body_bold"],
            clock,
            key_black_name,
            key_white_name,
            min_show_ms=250,
        )
    run_block_instructions(
        screen=screen,
        font_title=fonts["title"],
        font_body=fonts["body"],
        clock=clock,
        block_name=block_cfg["name"],
        block_cfg=block_cfg,
        min_show_ms=250,
    )
    if not has_runs(block_cfg):
        draw_begin_block_screen_state(screen, fonts["body"], block_cfg)
        flip_display()
        wait_for_keypress(clock, min_show_ms=250)


def show_run_start(screen, clock, fonts, run_cfg):
    """Switch to the run's border and show its trial range until a key is pressed."""
    set_active_border(run_cfg["BORDER_COLOUR"])
    draw_run_start_screen_state(screen, fonts["body"], run_cfg)
    flip_display()
    wait_for_keypress(clock, min_show_ms=250)


def pick_trial_vblack_prop(block_state, trial_index):
    """Returns (vblack_prop, delta_used) for this trial of the block plan."""
    item = block_state["trial_plan"][trial_index]
    if block_state["block_type"] == "CALIBRATION" and not item["is_warmup"]:
        item["delta"] = block_state["next_delta"]
    delta = item["delta"]
    return pick_vblack_prop_from_delta(delta, item["stimulus"]), delta


def draw_trial_frame(screen, dot_layer, dots, center, aid_payload, ui_payload, ms_left=None):
    fonts = ui_payload["fonts"]
    key_names = ui_payload["key_names"]

    screen.fill(BG)
    if ms_left is not None:
        draw_countdown_timer(
            surface=screen,
            font=fonts["body"],
            ms_left=ms_left,
            x=PB_PAD,
            y=PB_PAD,
            color=WHITE,
        )

    draw_progress_bar(screen, trials_left=ui_payload["trials_left"], total_trials=ui_payload["n_trials"])
    draw_samples_left_label(screen, fonts["small"], ui_payload["trials_left"])
    draw_petri_dish(screen, center, DISH_RADIUS)

    dot_layer.fill((0, 0, 0, 0))
    for dot in dots:
        x = int(dot["x"])
        y = int(dot["y"])
        r, g, b = dot["col"]
        pygame.draw.circle(dot_layer, (r, g, b, DOT_ALPHA), (x, y), DOT_RADIUS)
    screen.blit(dot_layer, (0, 0))

    draw_trial_prompt_stacked(screen, fonts["small"], key_names["black"], key_names["white"])

    if aid_payload["mode"] == "automation":
        draw_aid_recommendation_top_center(
            screen,
            fonts["aid_label"],
            fonts["aid"],
            aid_payload["label"],
            show_value=aid_payload["visible"],
            dish_top_limit=center[1] - DISH_RADIUS,
        )
    elif aid_payload["mode"] == "masked":
        draw_aid_recommendation_top_center(
            screen,
            fonts["aid_label"],
            fonts["aid"],
            rec_label=MASKED_AID_LABEL,
            show_value=True,
            dish_top_limit=center[1] - DISH_RADIUS,
        )

    if ui_payload.get("border_colour") is not None:
        draw_run_border(screen, ui_payload["border_colour"])


def maybe_run_advanced_aid_phase(screen, clock, aid_payload, ui_payload, aid_onset_ms, now):
    if aid_onset_ms is None or aid_onset_ms >= 0:
        return False, None

    pre_ms = abs(aid_onset_ms)
    pre_aid_onset_perf = None

    while pre_aid_onset_perf is None or (now() - pre_aid_onset_perf) * 1000.0 < pre_ms:
        clock.tick(FPS)
        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass
            if ev.type == pygame.KEYDOWN and is_hard_quit_event(ev):
                quit_clean()

        screen.fill(BG)
        draw_progress_bar(screen, trials_left=ui_payload["trials_left"], total_trials=ui_payload["n_trials"])
        draw_samples_left_label(screen, ui_payload["fonts"]["small"], ui_payload["trials_left"])
        draw_aid_recommendation_top_center(
            screen,
            ui_payload["fonts"]["aid_label"],
            ui_payload["fonts"]["aid"],
            aid_payload["label"],
            show_value=True,
        )
        if ui_payload.get("border_colour") is not None:
            draw_run_border(screen, ui_payload["border_colour"])

        pygame.display.flip()
        if pre_aid_onset_perf is None:
            pre_aid_onset_perf = now()

    return True, pre_aid_onset_perf


def update_calibration_state(block_state, trial_index, delta_used, correct):
    """
    QUEST+ update after a CALIBRATION trial (outside the response-timing
    window). Warm-up trials are not fitted. Timeouts count as errors.
    """
    if block_state["block_type"] != "CALIBRATION":
        return
    if block_state["trial_plan"][trial_index]["is_warmup"]:
        return
    block_state["qp"].update(delta_used, bool(correct))
    block_state["n_fit_trials"] += 1
    block_state["fit_correct"].append(bool(correct))
    block_state["next_delta"] = block_state["qp"].next_stim()


def build_trial_row(participant_id, run_timestamp, keymap, block_name, block_idx, trial_number,
                    global_trial_index, block_cfg, block_state, trial_data, feedback_msg, delta_used):
    response = trial_data["response"]
    plan_item = block_state["trial_plan"][trial_number - 1]
    calibration = block_state.get("calibration") or {}
    is_calibration = block_state["block_type"] == "CALIBRATION"

    return {
        "participant_id": participant_id,
        "run_timestamp": run_timestamp,
        "key_black": keymap["key_black_name"],
        "key_white": keymap["key_white_name"],
        "keymap_flip": keymap["flip"],
        "block": block_name,
        "block_idx": block_idx,
        **output_block_metadata(block_cfg),
        "run_idx": block_cfg.get("RUN_IDX"),
        "border_colour": block_cfg.get("BORDER_COLOUR_NAME"),
        "trial": trial_number,
        "global_trial": global_trial_index,
        "difficulty": plan_item["difficulty"],
        "delta_used": delta_used,
        "delta_hard": None if is_calibration else calibration.get("delta_hard"),
        "delta_easy": None if is_calibration else calibration.get("delta_easy"),
        "easy_capped": None if is_calibration else calibration.get("easy_capped"),
        "calibration_source": None if is_calibration else calibration.get("source"),
        "qp_is_warmup": int(plan_item["is_warmup"]) if is_calibration else None,
        "qp_delta_chosen": delta_used if is_calibration and not plan_item["is_warmup"] else None,
        "vblack_prop": trial_data["vblack_prop"],
        "n_vblack": trial_data["n_vblack"],
        "n_vwhite": trial_data["n_vwhite"],
        "auto_on": 1 if block_cfg["AUTOMATION_ON"] else 0,
        "aid_correct_planned": plan_item.get("aid_correct_planned"),
        "stimulus": trial_data["stimulus"],
        "aid_label": trial_data["aid_label"],
        "aid_correct": trial_data["aid_correct"],
        "aid_onset_ms": AID_ONSET_MS,
        "aid_onset_ms_rel": trial_data["aid_onset_ms_rel"],
        "response": response,
        # Timeouts count as incorrect (rt_s is NA for them).
        "correct": response == trial_data["stimulus"],
        "feedback": feedback_msg if block_cfg["TRIAL_FEEDBACK_ON"] else None,
        "rt_s": trial_data["rt_s"],
        **{field: trial_data[field] for field in AUDIT_FIELDS},
        **display_trial_fields(),
        "n_late_flips": trial_data["n_late_flips"],
        "max_flip_interval_s": trial_data["max_flip_interval_s"],
        "n_motion_steps": trial_data["n_motion_steps"],
    }


def maybe_show_feedback(screen, clock, fonts, response, correct, feedback_on):
    if not feedback_on:
        return None

    if response == "TIMEOUT":
        feedback_msg = "TOO SLOW"
        feedback_color = FEEDBACK_SLOW_COLOR
    elif correct:
        feedback_msg = "CORRECT"
        feedback_color = FEEDBACK_CORRECT_COLOR
    else:
        feedback_msg = "INCORRECT"
        feedback_color = FEEDBACK_ERROR_COLOR

    show_feedback_screen(
        screen=screen,
        clock=clock,
        font=fonts.get("feedback", fonts["title"]),
        msg=feedback_msg,
        bg_color=BG,
        text_color=feedback_color,
        prompt_text="Press any key to continue",
        prompt_font=fonts["body"],
        prompt_color=WHITE,
        min_show_ms=250,
    )
    return feedback_msg


def motion_steps_due(elapsed_s, steps_done):
    """
    Motion steps to run before drawing the frame at ``elapsed_s`` after onset:
    the fixed MOTION_STEP_HZ step clock (step 0 is drawn at onset), capped at
    MAX_MOTION_STEPS_PER_FRAME so a stall never makes the dots jump.
    """
    # (+1e-6 step absorbs float error in vblank-locked timestamps.)
    due = int(math.floor(max(0.0, elapsed_s) * MOTION_STEP_HZ + 1e-6)) + 1
    return max(0, min(due - steps_done, MAX_MOTION_STEPS_PER_FRAME))


def present_trial(screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
                  trials_left, trial_number, timing, responses):
    """Prepare/present one stimulus while the native keyboard queue records."""
    vblack_prop, delta_used = pick_trial_vblack_prop(block_state, trial_number - 1)
    dots, n_vblack, n_vwhite = make_trial_dots(N_DOTS, vblack_prop, center, DISH_RADIUS)
    stimulus = "BLACK" if n_vblack > n_vwhite else "WHITE"

    if block_cfg["AUTOMATION_ON"]:
        planned = block_state["trial_plan"][trial_number - 1]["aid_correct_planned"]
        aid_label, aid_correct = make_aid_recommendation(stimulus, planned)
    else:
        aid_label, aid_correct = None, None

    ui_payload = {
        "fonts": fonts,
        "key_names": {"black": keymap["key_black_name"], "white": keymap["key_white_name"]},
        "trials_left": trials_left,
        "n_trials": block_cfg["N_TRIALS"],
        "border_colour": block_cfg.get("BORDER_COLOUR"),
    }
    aid_render_payload = {
        "label": aid_label,
        "visible": False,
    }

    aid_visible = False
    aid_onset_ms = AID_ONSET_MS
    pre_aid_onset_perf = None
    if block_cfg["AUTOMATION_ON"]:
        aid_visible, pre_aid_onset_perf = maybe_run_advanced_aid_phase(
            screen,
            clock,
            aid_render_payload,
            ui_payload,
            aid_onset_ms,
            timing.now,
        )

    # Simultaneous advice must be drawn on the very first stimulus frame.
    if block_cfg["AUTOMATION_ON"] and aid_onset_ms == 0:
        aid_visible = True
    aid_mode = "automation" if block_cfg["AUTOMATION_ON"] else (
        "masked" if block_cfg.get("SHOW_AID_MASKED", False) else "none"
    )
    aid_render_payload.update(mode=aid_mode, visible=aid_visible)
    trial_deadline_ms = trial_deadline_ms_for_block(block_cfg)

    def handle_control_events():
        # Native PTB events alone select D/J responses. Pygame still owns UI
        # controls; window close remains ignored, as elsewhere in the task.
        for ev in pygame.event.get():
            if ev.type == pygame.KEYDOWN and is_hard_quit_event(ev):
                quit_clean()

    def draw_frame(ms_left):
        draw_trial_frame(
            screen, dot_layer, dots, center, aid_render_payload, ui_payload,
            ms_left=ms_left,
        )
        pygame.display.flip()

    handle_control_events()
    update_dots(dots, center, DISH_RADIUS)       # motion step 0 (the onset frame)
    draw_frame(trial_deadline_ms)
    # With vsync the flip returns at the vertical blank, so this is the frame's
    # refresh time (plus constant, unmeasured display latency).
    responses.mark_onset(timing.now(), trial_deadline_s_for_block(block_cfg))
    frame_period_s = display_timing.nominal_period_s(DISPLAY_INFO, FPS)
    flips = display_timing.FlipStats(frame_period_s)
    flips.record(responses.onset_s)
    motion_steps = 1
    aid_onset_s = pre_aid_onset_perf
    if aid_visible and aid_onset_s is None:
        aid_onset_s = responses.onset_s
    # No post-flip keyboard flush: filter by original timestamps instead.
    while responses.response is None:
        handle_control_events()
        # Establish an expiry fence BEFORE draining. This gives pre-deadline
        # queued events precedence even if this frame runs after the deadline.
        now_s = timing.now()
        responses.consume(timing.drain())
        responses.expire(now_s)
        if responses.response is not None:
            break

        # Paces frames only without vsync; PTB acquisition is asynchronous.
        clock.tick(FRAME_RATE_CAP)
        now_s = timing.now()
        elapsed_s = now_s - responses.onset_s
        elapsed_ms = elapsed_s * 1000.0
        if block_cfg["AUTOMATION_ON"] and aid_onset_ms is not None and aid_onset_ms > 0:
            aid_render_payload["visible"] = elapsed_ms >= aid_onset_ms
        ms_left = None if trial_deadline_ms is None else max(0.0, trial_deadline_ms - elapsed_ms)
        # This frame appears at the next vblank, about one period from now.
        steps = motion_steps_due(elapsed_s + frame_period_s, motion_steps)
        for _ in range(steps):
            update_dots(dots, center, DISH_RADIUS)
        motion_steps += steps
        draw_frame(ms_left)
        flips.record(timing.now())
        if aid_render_payload["visible"] and aid_onset_s is None:
            aid_onset_s = flips.stamps[-1]

    return {
        "vblack_prop": vblack_prop,
        "n_vblack": n_vblack,
        "n_vwhite": n_vwhite,
        "stimulus": stimulus,
        "aid_label": aid_label,
        "aid_correct": aid_correct,
        "aid_onset_ms_rel": (None if aid_onset_s is None else
                             (aid_onset_s - responses.onset_s) * 1000.0),
        "n_motion_steps": motion_steps,
        **flips.summary(),
        **responses.result(),
    }, delta_used


def run_single_trial(screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
                     trials_left, trial_number, global_trial_index, run_timestamp, timing):
    # Start acquisition before any trial preparation; stop it before feedback.
    with timing.trial(keymap) as responses:
        trial_data, delta_used = present_trial(
            screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
            trials_left, trial_number, timing, responses,
        )

    response = trial_data["response"]
    correct = response == trial_data["stimulus"]
    trial_data["correct"] = correct
    feedback_msg = maybe_show_feedback(screen, clock, fonts, response, correct, block_cfg["TRIAL_FEEDBACK_ON"])
    # QUEST+ update + next stimulus choice happen here, outside the timing window.
    update_calibration_state(block_state, trial_number - 1, delta_used, correct)

    return build_trial_row(
        participant_id=block_cfg["participant_id"],
        run_timestamp=run_timestamp,
        keymap=keymap,
        block_name=block_cfg["name"],
        block_idx=block_cfg["block_idx"],
        trial_number=trial_number,
        global_trial_index=global_trial_index,
        block_cfg=block_cfg,
        block_state=block_state,
        trial_data=trial_data,
        feedback_msg=feedback_msg,
        delta_used=delta_used,
    )


def write_calibration_summary(output_dir, participant_id, run_timestamp, block_cfg, block_state):
    """
    Fit summary + hard/easy levels from the finished QUEST+ calibration.
    Writes calibration_pNNN_<timestamp>_PF.csv (reloaded on restart).
    """
    qp = block_state["qp"]
    targets = qp.target_deltas(HARD_TARGET_ACCURACY, EASY_TARGET_ACCURACY)
    fit_correct = block_state["fit_correct"]
    row = {
        "participant_id": participant_id,
        "run_timestamp": run_timestamp,
        "block": block_cfg["name"],
        "block_idx": block_cfg.get("block_idx"),
        **output_block_metadata(block_cfg),
        "n_warmup_trials": sum(1 for item in block_state["trial_plan"] if item["is_warmup"]),
        "n_fit_trials": block_state["n_fit_trials"],
        "fit_accuracy": (sum(fit_correct) / len(fit_correct)) if fit_correct else None,
        "qp_selection": QP_SELECTION,
        "qp_n_best": QP_N_BEST,
        "qp_prior": getattr(qp, "prior_source", None),
        **qp.param_summary(),
        **targets,
        "calibration_degenerate": int(targets["delta_hard"] >= targets["delta_easy"]),
    }
    os.makedirs(output_dir, exist_ok=True)
    path = calibration_summary_path(output_dir, participant_id, run_timestamp)
    write_csv_rows(path, [row])

    flag = " ** EASY LEVEL CAPPED: 95% looks unreachable for this participant **" if targets["easy_capped"] else ""
    print(
        f"[CALIBRATION] Saved {path}: hard delta={targets['delta_hard']:.4f} "
        f"(pred {targets['predicted_acc_hard']:.3f}), easy delta={targets['delta_easy']:.4f} "
        f"(pred {targets['predicted_acc_easy']:.3f}){flag}"
    )
    if row["calibration_degenerate"]:
        print("[CALIBRATION WARNING] Hard and easy levels coincide; check this participant.")

    return {
        "delta_hard": targets["delta_hard"],
        "delta_easy": targets["delta_easy"],
        "easy_capped": targets["easy_capped"],
        "source": "current",
        "path": path,
    }


def summarise_manual_check(block_results):
    rows = []
    for difficulty in DIFFICULTY_LEVELS:
        trials = [r for r in block_results if r["difficulty"] == difficulty]
        n_correct = sum(1 for r in trials if r["correct"] is True)
        rows.append({
            "difficulty": difficulty,
            "target_accuracy": HARD_TARGET_ACCURACY if difficulty == "hard" else EASY_TARGET_ACCURACY,
            "delta_used": trials[0]["delta_used"] if trials else None,
            "n_trials": len(trials),
            "n_correct": n_correct,
            "n_timeouts": sum(1 for r in trials if r["response"] == "TIMEOUT"),
            "accuracy": (n_correct / len(trials)) if trials else None,
        })
    return rows


def write_manual_check_summary(output_dir, participant_id, run_timestamp, block_cfg, block_results, calibration):
    """Accuracy by difficulty in the MANUAL condition, against the calibration targets."""
    rows = [
        {
            "participant_id": participant_id,
            "run_timestamp": run_timestamp,
            "block": block_cfg["name"],
            "block_idx": block_cfg.get("block_idx"),
            **output_block_metadata(block_cfg),
            "easy_capped": (calibration or {}).get("easy_capped"),
            "calibration_source": (calibration or {}).get("source"),
            **summary,
        }
        for summary in summarise_manual_check(block_results)
    ]
    os.makedirs(output_dir, exist_ok=True)
    path = os.path.join(
        output_dir,
        f"results_p{participant_id:03d}_{run_timestamp}_b{block_cfg['block_idx']:02d}_MANUAL_CHECK.csv",
    )
    write_csv_rows(path, rows)
    text = ", ".join(
        f"{r['difficulty']} {r['accuracy']:.2f} (target {r['target_accuracy']:.2f})"
        for r in rows if r["accuracy"] is not None
    )
    print(f"[{block_cfg['name']}] Manual check accuracy: {text}; saved to {path}")
    return rows


def show_block_complete_screen(screen, clock, font_body, block_name, block_cfg=None):
    draw_block_complete_screen_state(screen, font_body, block_name, block_cfg=block_cfg)
    flip_display()
    wait_for_keypress(clock, min_show_ms=250)


def run_post_block_measures(screen, clock, fonts, participant_id, run_timestamp, block_cfg, output_dir,
                            all_postblock_slider_rows, all_questionnaire_rows):
    """Sliders after every block; the trust questionnaire after every aided block."""
    block_name = block_cfg["name"]
    block_idx = block_cfg["block_idx"]

    if ENABLE_POSTBLOCK_SLIDERS and slider_items_for_block(block_name, block_cfg):
        slider_rows = run_postblock_slider_questions(
            screen=screen,
            clock=clock,
            font_title=fonts["title"],
            font_body=fonts["body"],
            participant_id=participant_id,
            run_ts=run_timestamp,
            block_name=block_name,
            block_idx=block_idx,
            block_cfg=block_cfg,
            output_dir=output_dir,
        )
        if isinstance(slider_rows, dict) and slider_rows.get("quit"):
            quit_clean()
        if slider_rows:
            all_postblock_slider_rows.extend(slider_rows)

    if is_aided_block(block_cfg) and POSTBLOCK_TRUST_ON and ENABLE_POSTBLOCK_QUESTIONS:
        run_questionnaire_intro_screen(
            screen=screen,
            clock=clock,
            font_title=fonts["title"],
            font_body=fonts["body"],
            min_show_ms=250,
        )

        questionnaire_rows = run_postblock_questionnaire(
            screen,
            clock,
            fonts["body"],
            participant_id=participant_id,
            run_timestamp=run_timestamp,
            block_name=block_name,
            block_idx=block_idx,
            block_cfg=block_cfg,
        )
        if isinstance(questionnaire_rows, dict) and questionnaire_rows.get("quit"):
            quit_clean()
        if questionnaire_rows:
            q_path = os.path.join(
                output_dir,
                f"results_p{participant_id:03d}_{run_timestamp}_b{block_idx:02d}_{block_name}_POSTBLOCK.csv"
            )
            write_csv_rows(q_path, questionnaire_rows)
            print(f"[{block_name}] Questionnaire saved to: {q_path}")
            all_questionnaire_rows.extend(questionnaire_rows)


def save_combined_outputs(output_dir, participant_id, run_timestamp, all_results,
                          all_postblock_slider_rows, all_questionnaire_rows):
    os.makedirs(output_dir, exist_ok=True)

    if all_postblock_slider_rows:
        sliders_all_path = os.path.join(
            output_dir,
            f"results_p{participant_id:03d}_{run_timestamp}_b00_POSTBLOCK_SLIDERS_ALL.csv"
        )
        write_csv_rows(sliders_all_path, all_postblock_slider_rows)
        print(f"[ALL] Post-block sliders saved to: {sliders_all_path}")

    all_csv_path = os.path.join(output_dir, f"results_p{participant_id:03d}_{run_timestamp}_b00_ALL.csv")
    write_csv_rows(all_csv_path, all_results)
    print(f"[ALL] Results saved to: {all_csv_path}")

    if all_questionnaire_rows:
        q_all_path = os.path.join(output_dir, f"results_p{participant_id:03d}_{run_timestamp}_b00_POSTBLOCK_ALL.csv")
        write_csv_rows(q_all_path, all_questionnaire_rows)
        print(f"[ALL] Questionnaire saved to: {q_all_path}")


def compute_performance_score(all_results):
    scored_trials = [row for row in all_results if row.get("block_type") in ("MANUAL", "AIDED")]
    if not scored_trials:
        return 0.0

    n_correct = sum(1 for row in scored_trials if row["correct"] is True)
    return (n_correct / len(scored_trials)) * 100.0
  
  
# -----------------------------
# Main experiment
# -----------------------------
def main():
    args = parse_cli_args()
    pygame.init()
    pygame.key.set_repeat()  # Trial holds/repeats are also checked in the native stream.
    try:
        if args.propensity:
            run_propensity_only(args)    # no trials: no native keyboard, no display check
            return
        with PsychtoolboxKeyboard() as timing:
            run_experiment(args, timing)
    except TimingError as exc:
        print(f"[TIMING ERROR] {exc}", file=sys.stderr)
        raise SystemExit(1) from exc
    except display_timing.DisplayTimingError as exc:
        print(f"[DISPLAY TIMING ERROR] {exc}", file=sys.stderr)
        raise SystemExit(1) from exc
    finally:
        pygame.quit()


def create_plain_display_surface():
    """Ordinary window for screens that record no response times (as instructions.py)."""
    if FULLSCREEN:
        return pygame.display.set_mode((0, 0), pygame.FULLSCREEN)
    return pygame.display.set_mode((BASE_W, BASE_H))


def launch_timestamp(pilot=False):
    return run_ts + (PILOT_SUFFIX if pilot else "")


def run_propensity_only(args):
    """--propensity: participant number, the propensity items, then exit (no trials)."""
    pygame.display.set_caption("Virus Detection Task")
    screen = create_plain_display_surface()
    initialize_ui_metrics(screen)
    fonts = load_ui_fonts()
    clock = pygame.time.Clock()
    res = run_participant_number_screen(screen, clock, fonts["body"])
    if res.get("quit", False):
        quit_clean()
    pilot = bool(getattr(args, "pilot", False))
    run_propensity_questionnaire(screen, clock, fonts, res["participant"], launch_timestamp(pilot), pilot=pilot)


def run_experiment(args, timing):
    pygame.display.set_caption("Virus Detection Task")
    screen, display_info = create_display_surface(allow_no_vsync=bool(getattr(args, "allow_no_vsync", False)))

    # Hide mouse cursor
    pygame.event.set_grab(True)
    pygame.mouse.set_visible(True)  # Set 'False' to hide cursor
    initialize_ui_metrics(screen)
    fonts = load_ui_fonts()

    # Alpha dot layer (draw dots here, then blit to screen)
    dot_layer = pygame.Surface((WIDTH, HEIGHT), pygame.SRCALPHA)

    clock = pygame.time.Clock()

    # ---- Participant ID screen (BEFORE instructions) ----
    res = run_participant_number_screen(screen, clock, fonts["body"])
    if res.get("quit", False):
        quit_clean()

    participant_id = res["participant"]
    pilot = bool(getattr(args, "pilot", False))
    run_timestamp = launch_timestamp(pilot)
    output_dir = "output"

    # ---- key counterbalancing (within the 48-participant design cycle) ----
    km = key_mapping_for_participant(participant_id)
    KEY_BLACK_NAME = km["key_black_name"]
    KEY_WHITE_NAME = km["key_white_name"]

    print("[KEYMAP]", participant_id, "->",
          f"{KEY_BLACK_NAME}=BLACK, {KEY_WHITE_NAME}=WHITE",
          "(reversed)" if km["flip"] else "(standard)")

    blocks_to_run = choose_blocks_to_run(args, participant_id)
    write_display_check(output_dir, participant_id, run_timestamp, display_info)

    # Normally answered before the instruction slides (--propensity); asked here
    # if a session starts from its first block without saved answers.
    if (getattr(args, "block", None) is None and blocks_to_run[0]["SESSION_IDX"] == 1
            and not find_propensity_files(participant_id, output_dir=output_dir, pilot=pilot)):
        run_propensity_questionnaire(screen, clock, fonts, participant_id, run_timestamp, pilot=pilot,
                                     output_dir=output_dir)

    # Sessions that skip CALIBRATION (restarts, single blocks) reuse the latest saved calibration.
    calibration = None
    if not any(block_type(b) == "CALIBRATION" for b in blocks_to_run):
        calibration = resolve_saved_calibration(participant_id, output_dir=output_dir, pilot=pilot)

    center = dish_center()
    all_results = []
    all_postblock_slider_rows = []
    all_questionnaire_rows = []
    # global_trial = position in the participant's designed session, so a
    # resumed launch (--start-block / --block) continues the numbering.
    global_trial_index = session_trial_offset(participant_id, blocks_to_run[0]["name"], pilot=pilot)
    first_aided_shown = False

    for position, blk in enumerate(blocks_to_run):
        block_cfg = copy_block_config(blk)
        block_cfg["block_idx"] = block_cfg.get("SESSION_IDX") or (position + 1)
        block_cfg["participant_id"] = participant_id
        btype = block_type(block_cfg)
        block_cfg["SHOW_FULL_INTRO"] = (
            position == 0 or btype == "CALIBRATION" or (btype == "AIDED" and not first_aided_shown)
        )
        if btype == "AIDED":
            first_aided_shown = True

        os.makedirs(output_dir, exist_ok=True)
        block_csv_path = os.path.join(
            output_dir,
            f"results_p{participant_id:03d}_{run_timestamp}_b{block_cfg['block_idx']:02d}_{block_cfg['name']}.csv"
        )

        # Build the trial plan (and QUEST+ grid) before the intro, so no set-up
        # work falls between the fixation cross and the first stimulus.
        block_state = prepare_block_state(block_cfg, calibration=calibration)
        show_block_intro(screen, clock, fonts, block_cfg, KEY_BLACK_NAME, KEY_WHITE_NAME)
        block_results = []
        trial_cfg = block_cfg
        for t in range(block_cfg["N_TRIALS"]):
            if has_runs(block_cfg) and t % block_cfg["RUN_N_TRIALS"] == 0:
                # New run. The block file is refreshed first, so a crash loses at most one run.
                write_csv_rows(block_csv_path, block_results)
                trial_cfg = run_config(block_cfg, t // block_cfg["RUN_N_TRIALS"] + 1)
                show_run_start(screen, clock, fonts, trial_cfg)
            fixation_cross_screen(screen, clock, FIXATION_DURATION_MS)

            trial_number = t + 1
            trials_left = block_cfg["N_TRIALS"] - t
            global_trial_index += 1
            row = run_single_trial(
                screen,
                clock,
                dot_layer,
                center,
                fonts,
                km,
                trial_cfg,
                block_state,
                trials_left,
                trial_number,
                global_trial_index,
                run_timestamp,
                timing,
            )
            block_results.append(row)
            all_results.append(row)

            if t != block_cfg["N_TRIALS"] - 1 and not block_cfg["TRIAL_FEEDBACK_ON"]:
                press_any_key_screen(
                    screen=screen,
                    clock=clock,
                    font=fonts["body"],
                    msg="Press any key to continue",
                    bg_color=BG_INSTRUCTIONS,
                    text_color=WHITE,
                )

        # The last run's border would be misleading on the end-of-block screens,
        # which ask about blue and orange runs.
        set_active_border(None)
        write_csv_rows(block_csv_path, block_results)
        print(f"[{block_cfg['name']}] Results saved to: {block_csv_path}")

        if btype == "CALIBRATION":
            calibration = write_calibration_summary(output_dir, participant_id, run_timestamp, block_cfg, block_state)
        elif btype == "MANUAL":
            write_manual_check_summary(output_dir, participant_id, run_timestamp, block_cfg, block_results, calibration)

        show_block_complete_screen(screen, clock, fonts["body"], block_cfg["name"], block_cfg=block_cfg)
        run_post_block_measures(
            screen,
            clock,
            fonts,
            participant_id,
            run_timestamp,
            block_cfg,
            output_dir,
            all_postblock_slider_rows,
            all_questionnaire_rows,
        )
        # Refresh the launch-level exports after every block so a crash keeps
        # complete files for all finished blocks (collate_data.R reads these).
        save_combined_outputs(
            output_dir,
            participant_id,
            run_timestamp,
            all_results,
            all_postblock_slider_rows,
            all_questionnaire_rows,
        )

    perf_score = compute_performance_score(all_results)
    
    # Final end screen (ESC allowed ONLY here)
    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        [
            "EXPERIMENT COMPLETE",
            f"Performance score: {perf_score:.1f}% correct",
            "Please alert the experimenter now"
        ],
        fonts["body"],
        WHITE,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )
    flip_display()

    # gate ESC only (hard quit still works inside wait_for_keypress)
    wait_for_keypress(clock, min_show_ms=250, require_key=pygame.K_ESCAPE)
    quit_clean()


if __name__ == "__main__":
    main()
