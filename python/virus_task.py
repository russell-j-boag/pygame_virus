"""
Random Dot Classification (Bartlett & McCarley–style): eye-tracking version.

Session: CALIBRATION (300 trials, staircase to 80%; not eye-tracked) then
MANUAL (masked aid), AUTOMATION1 (95% aid) and AUTOMATION2 (65% aid), 400
trials each run as two consecutive 200-trial parts with a break between them,
in the participant's counterbalanced order. See README.md.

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
from datetime import datetime, timezone
from typing import Any, Dict

if __package__:
    from .response_timing import AUDIT_FIELDS, PsychtoolboxKeyboard, TimingError
    from . import display_timing
    from .eyetracker import (ET_BLOCK_FIELDS, ET_MODES, ET_TRIAL_FIELDS, EyeTrackerError, NullTracker,
                             RECOMMENDED_AVG_ERR_DEG, RECOMMENDED_MAX_ERR_DEG, edf_host_name, make_tracker,
                             pixels_per_degree)
else:
    from response_timing import AUDIT_FIELDS, PsychtoolboxKeyboard, TimingError
    import display_timing
    from eyetracker import (ET_BLOCK_FIELDS, ET_MODES, ET_TRIAL_FIELDS, EyeTrackerError, NullTracker,
                            RECOMMENDED_AVG_ERR_DEG, RECOMMENDED_MAX_ERR_DEG, edf_host_name, make_tracker,
                            pixels_per_degree)

# -----------------------------
# Run start time
# -----------------------------
run_ts = int(time.time())   # unix format
run_ts = datetime.fromtimestamp(run_ts).strftime("%Y%m%d_%H%M%S")

# -----------------------------
# Experiment design
# -----------------------------
#
# The original pygame_virus Manual / 95% aid / 65% aid design, as in the ATC
# eye-tracking task:
#   CALIBRATION  300 trials, unaided, delta staircase targeting 80% (not eye-tracked)
#   MANUAL       400 trials, no aid (masked banner "#####")
#   AUTOMATION1  400 trials, aid 95% correct (high reliability)
#   AUTOMATION2  400 trials, aid 65% correct (low reliability)
# MANUAL / AUTOMATION1 / AUTOMATION2 (the conditions) follow CALIBRATION in the
# participant's counterbalanced order. Each condition runs as N_PARTS
# consecutive parts of PART_N_TRIALS trials with a break between them; every
# part has its own trial file and EDF (..._bNN_<BLOCK>_P<part>; block_idx stays
# the block's session position) and its own exact schedule: exactly half V-BLACK
# samples, and exact aid-correct counts within each sample class
# (build_block_schedule), so condition totals are exact too.

CALIBRATION_N_TRIALS = 300
N_PARTS = 2                     # parts per condition (one-line change for another split)
PART_N_TRIALS = 200             # trials per part
MAIN_BLOCK_N_TRIALS = N_PARTS * PART_N_TRIALS   # trials per condition (400)
AID_ACCURACY_HIGH = 0.95
AID_ACCURACY_LOW = 0.65

# --pilot shortens the session for end-to-end checks (schedules stay exact per part).
PILOT_CALIBRATION_N_TRIALS = 40
PILOT_PART_N_TRIALS = 20
PILOT_MAIN_BLOCK_N_TRIALS = N_PARTS * PILOT_PART_N_TRIALS
PILOT_BURNIN_TRIALS = 10
PILOT_CALIB_SUMMARY_LAST_N = 20
# Pilot launches are tagged in run_timestamp, so every output file name and row
# carries _PILOT; collate_data.R skips them unless --include-pilot is given.
PILOT_SUFFIX = "_PILOT"

MAIN_BLOCK_NAMES = ("MANUAL", "AUTOMATION1", "AUTOMATION2")
SESSION_BLOCK_NAMES = ("CALIBRATION",) + MAIN_BLOCK_NAMES
# The staircase is run without the eye tracker (no EDF, no tracker set-up; its
# rows say et_mode = none): participants do the instructions and CALIBRATION
# without the chin rest, then move to it. The first tracker set-up (camera,
# calibration, validation) is at the start of part 1 of the first condition.
EYE_TRACKED_BLOCKS = MAIN_BLOCK_NAMES
if not (N_PARTS >= 1 and PART_N_TRIALS >= 1 and len(EYE_TRACKED_BLOCKS) * N_PARTS <= 26):
    # One Host PC EDF name letter per recorded part (eyetracker.edf_host_name): at most 26 per launch.
    raise RuntimeError("N_PARTS and PART_N_TRIALS must be >= 1, with at most 26 recorded parts per session.")
AID_ACCURACY_BY_BLOCK = {"MANUAL": None, "AUTOMATION1": AID_ACCURACY_HIGH, "AUTOMATION2": AID_ACCURACY_LOW}

# -----------------------------
# Counterbalancing
# -----------------------------
#
# Reproduces the original pygame_virus allocation exactly as a 12-row table:
# participant 1 -> (MANUAL, AUTOMATION1, AUTOMATION2), cycling through the six
# orders below, and the key mapping flips every six participants: rows 1-6
# D = V-BLACK, rows 7-12 J = V-BLACK. Participant p uses row ((p - 1) mod 12) + 1.

COUNTERBALANCE_CYCLE_N = 12
CONDITION_ORDERS = (
    ("MANUAL",      "AUTOMATION1", "AUTOMATION2"),
    ("MANUAL",      "AUTOMATION2", "AUTOMATION1"),
    ("AUTOMATION1", "MANUAL",      "AUTOMATION2"),
    ("AUTOMATION1", "AUTOMATION2", "MANUAL"),
    ("AUTOMATION2", "MANUAL",      "AUTOMATION1"),
    ("AUTOMATION2", "AUTOMATION1", "MANUAL"),
)


def build_counterbalance_table():
    n_orders = len(CONDITION_ORDERS)
    return tuple(
        {
            "counterbalance_row": i + 1,
            "condition_order_idx": (i % n_orders) + 1,
            "key_flip": bool((i // n_orders) % 2 == 1),
        }
        for i in range(COUNTERBALANCE_CYCLE_N)
    )


COUNTERBALANCE_TABLE = build_counterbalance_table()
if tuple(CONDITION_ORDERS) != tuple(itertools.permutations(MAIN_BLOCK_NAMES)):
    raise RuntimeError("CONDITION_ORDERS must be the six orders of MAIN_BLOCK_NAMES, in the original order.")


def counterbalance_allocation_for_participant(participant_id: int) -> Dict[str, Any]:
    """The counterbalance row (1-based ids), block order and key flip for a participant."""
    pid = int(participant_id)
    if pid < 1:
        raise ValueError("participant_id must be a positive integer")
    row = dict(COUNTERBALANCE_TABLE[(pid - 1) % COUNTERBALANCE_CYCLE_N])
    order = CONDITION_ORDERS[row["condition_order_idx"] - 1]
    row["block_order"] = order
    row["block_order_str"] = "|".join(order)
    return row


# -----------------------------
# Block definitions
# -----------------------------
BLOCKS = [
    # dict(
    #     name="TRAINING",
    #     N_TRIALS=1,
    #     AUTOMATION_ON=False,      # automation off
    #     AID_ACCURACY=0.90,        # not used (automation off), but harmless
    #     STAIRCASE_ON=True,        # staircase on
    #     TARGET_ACC=0.80,          # target accuracy for adaptive staircase
    #     FIXED_DELTA_ON=False,     # fixed delta off because using staircase
    #     FIXED_DELTA_VALUE=0.10,   # not used here, but harmless
    #     TRIAL_FEEDBACK_ON=True,
    # ),
    dict(
        name="CALIBRATION",
        N_TRIALS=CALIBRATION_N_TRIALS,
        AUTOMATION_ON=False,      # automation off
        AID_ACCURACY=0.90,        # not used (automation off), but harmless
        STAIRCASE_ON=True,        # staircase on
        TARGET_ACC=0.80,          # target accuracy for adaptive staircase
        FIXED_DELTA_ON=False,     # fixed delta off because using staircase
        FIXED_DELTA_VALUE=0.10,   # not used here, but harmless
        TRIAL_FEEDBACK_ON=True,
    ),
    dict(
        name="MANUAL",
        N_TRIALS=PART_N_TRIALS,   # per part
        N_PARTS=N_PARTS,
        AUTOMATION_ON=False,      # automation off
        AID_ACCURACY=0.90,        # not used (automation off), but harmless
        STAIRCASE_ON=False,       # staircase off
        TARGET_ACC=0.80,          # not used (staircase off), but harmless
        FIXED_DELTA_ON=True,
        FIXED_DELTA_VALUE=0.10,   # not used here, but harmless
        TRIAL_FEEDBACK_ON=True,
        SHOW_AID_MASKED=True,
    ),
    dict(
        name="AUTOMATION1",
        N_TRIALS=PART_N_TRIALS,   # per part
        N_PARTS=N_PARTS,
        AUTOMATION_ON=True,       # automation on
        AID_ACCURACY=AID_ACCURACY_HIGH,   # high reliability block
        AID_TRANSPARENCY="none",
        STAIRCASE_ON=False,       # staircase off
        TARGET_ACC=0.80,          # not used (staircase off), but harmless
        FIXED_DELTA_ON=True,
        FIXED_DELTA_VALUE=0.10,   # fallback if no delta file found
        TRIAL_FEEDBACK_ON=True,
    ),
    dict(
        name="AUTOMATION2",
        N_TRIALS=PART_N_TRIALS,   # per part
        N_PARTS=N_PARTS,
        AUTOMATION_ON=True,       # automation on
        AID_ACCURACY=AID_ACCURACY_LOW,    # low reliability block
        AID_TRANSPARENCY="none",
        STAIRCASE_ON=False,       # staircase off
        TARGET_ACC=0.80,          # not used (staircase off), but harmless
        FIXED_DELTA_ON=True,
        FIXED_DELTA_VALUE=0.10,   # fallback if no delta file found
        TRIAL_FEEDBACK_ON=True,
    ),
]

BLOCK_DEFAULTS = {
    "N_PARTS": 1,                 # CALIBRATION runs as one part
    "SHOW_AID_MASKED": False,
    "AID_TRANSPARENCY": "none",   # this study never shows the aid's reasons (fixed at "none")
}

BLOCK_INSTRUCTIONS = {

    "CALIBRATION": {
        "title": "MANUAL BLOCK",
        "slides": [
            "You will now begin your first block of trials."
        ],
    },

    "MANUAL": {
        "title": "MANUAL BLOCK",
        "slides": [
            "In this block, there is no special information shown at the top of the display.\nThere is simply a string '#####', which you should ignore."
        ],
    },

    "AUTOMATION1": {
        "title": "AUTOMATION BLOCK",
        "slides": [

            # Slide 1
            (
            "You will be provided with an automated decision aid to assist you with this task. "
            "The automation will recommend a classification (either BLACK or WHITE) for each sample. "
            "The recommended classification will be presented at the top of the display. "
            "If the aid shows 'BLACK', this means that the automation recommends you classify "
            "that sample as V-BLACK. If it shows 'WHITE', this means that the automation "
            "recommends you classify the sample as V-WHITE."
            ),

            # Slide 2
            (
            "In the next block, although the automation is highly reliable, it is not perfect, "
            "and automation advice errors are unlikely but still possible."
            ),

            # Slide 3
            (
            "In the event that the automation makes an incorrect recommendation, "
            "it is essential that you perform the correct action. "
            "Remember that deciding whether a sample is V-BLACK or V-WHITE "
            "is your responsibility."
            ),
        ],
    },

    "AUTOMATION2": {
        "title": "AUTOMATION BLOCK",
        "slides": [

            # Slide 1 (same as above)
            (
            "You will be provided with an automated decision aid to assist you with this task. "
            "The automation will recommend a classification (either BLACK or WHITE) for each sample. "
            "The recommended classification will be presented at the top of the display. "
            "If the aid shows 'BLACK', this means that the automation recommends you classify "
            "that sample as V-BLACK. If it shows 'WHITE', this means that the automation "
            "recommends you classify the sample as V-WHITE."
            ),

            # Slide 2 (different reliability text)
            (
            "In the next block, although the automation is reasonably reliable, it is not perfect, "
            "and automation advice errors may be relatively common."
            ),

            # Slide 3
            (
            "In the event that the automation makes an incorrect recommendation, "
            "it is essential that you perform the correct action. "
            "Remember that deciding whether a sample is V-BLACK or V-WHITE "
            "is your responsibility."
            ),
        ],
    },
}


# Between the parts of a condition (show_break_screen); then the operator's
# eye-tracker screen and the drift check. The wording assumes N_PARTS = 2
# ("first half", "second half"), as does the second EYE TRACKING slide in
# instructions.py ("after the break in the middle of each block"): change both
# if N_PARTS changes. PART_N_TRIALS needs no text change.
BREAK_TITLE = "BREAK"
BREAK_BODY = ("You have finished the first half of this block.\n"     # each sentence on its own line
              "Take a short break, then press any key to start the second half.")


def copy_block_config(block_cfg):
    cfg = dict(BLOCK_DEFAULTS)
    cfg.update(block_cfg)
    return cfg


def transparency_instruction_slide(transparency_level: str) -> str:
    if transparency_level == "none":
        return (
            "In this block, the automated decision aid will display only its recommendation. "
            "No additional explanation will be shown."
        )

    if transparency_level == "low":
        return (
            "In this block, the automated decision aid will display its recommendation and a brief reason. "
            "The reason line will state which category the available evidence favors."
        )

    if transparency_level == "high":
        return (
            "In this block, the automated decision aid will display its recommendation, a brief reason, "
            "a summary of the estimated BLACK and WHITE evidence, and the decision rule used to make the recommendation."
        )

    raise ValueError(
        f"Unsupported transparency level '{transparency_level}'. "
        f"Valid values: {sorted(AID_TRANSPARENCY_LEVELS)}"
    )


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
# rate: earlier virus studies ran update_dots() once per frame at FPS = 120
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
# The dish keeps the original position (DISH_CENTER_DY_BASE 20) but is about 5%
# smaller than the original 260 so that, at the 53 cm / 60 cm placeholder
# geometry, the aid banner and the dish are > 2 deg + 1 px apart and both AOIs
# keep the full 1 deg pad at 1920x1080 and 1280x720 (ring y 198-942 at 1080).
DISH_RADIUS_BASE = 246
DISH_CENTER_DY_BASE = 20   # dish centre this far below the screen centre (base px)

# Response labels ("V-BLACK / Press D" left, "V-WHITE / Press J" right, or the
# flipped meanings): two columns at the bottom of the screen, under the dish
# and spread apart, so each is its own AOI (RESP_D / RESP_J). Each column box
# is the widest of its possible texts, so the AOIs do not depend on the key
# mapping. At the placeholder geometry at 1920x1080 each label's 1 deg-padded
# box stays > 2 deg from the dish circle (RESP and STIM padded AOIs > 1 deg apart).
RESP_LABEL_BOTTOM_MARGIN_BASE = 8   # bottom of the label block above the screen bottom (base px)
RESP_LABEL_LINE_GAP_BASE = 3        # between "V-BLACK" and "Press D" (base px)
RESP_LABEL_INNER_X_BASE = 120       # screen centre to each column's inner edge (base px)
DOT_RADIUS_BASE  = 3
# The original 3600 dots scaled with the dish area (3600 x (246/260)^2 = 3222.6)
# to keep the dot density, rounded to the nearest EVEN count so a 50/50 sample
# exists exactly and the hardest sample (DELTA_MIN = 1/N_DOTS) differs by 2 dots.
N_DOTS = 3222
DOT_ALPHA = 255  # 0–255 (lower = more transparent)

# Fixation cross
FIX_SIZE_BASE      = 21
FIX_THICKNESS_BASE = 3

# Progress bar
PB_W_BASE, PB_H_BASE = 224, 16
PB_PAD_BASE          = 18

# Base font sizes
FONT_TITLE_BASE = 36
FONT_BODY_BASE  = 24
FONT_SMALL_BASE = 18
FONT_AID_LABEL_BASE = 20
FONT_AID_BASE       = 32

# Backgrounds and common colours
# Pupil-ready display: greyscale only (every pixel R == G == B), and every frame
# shown during a block within +/-2% of the mean luminance of a 50/50 trial frame
# (tests/test_eye_tracking_display.py). Text and markers share one dark grey;
# instruction, question and feedback screens use the task background grey.
BG = (128, 128, 128)              # main task background
BLACK = (0, 0, 0)
WHITE = (255, 255, 255)
LIGHT_GREY = (170, 170, 170)
DARK_GREY = (60, 60, 60)
ELEMENT_COLOR = (20, 20, 20)      # dark grey: about 4.7:1 on BG, 6:1 on the brightness disc
TEXT_COLOR = ELEMENT_COLOR
BG_INSTRUCTIONS = BG              # instruction / question screens share the task grey
AID_TEXT_COLOR = ELEMENT_COLOR    # aid banner: one grey for BLACK, WHITE and #####
FIX_COLOR = ELEMENT_COLOR         # fixation cross (on the brightness disc)
BUTTON_FILL = ELEMENT_COLOR       # enabled: dark button, light label
BUTTON_LABEL = (235, 235, 235)
BUTTON_DISABLED_FILL = (160, 160, 160)
BUTTON_DISABLED_EDGE = (130, 130, 130)
BUTTON_DISABLED_LABEL = (115, 115, 115)
SLIDER_TRACK_COLOR = (176, 176, 176)
INPUT_BORDER_INACTIVE = (90, 90, 90)

# V-BLACK cell colour
VBLACK = BLACK         # black

# V-WHITE cell colour
VWHITE = WHITE    # white

# Dish colour
DISH_FILL = (128, 128, 128)   # neutral mid-grey (halfway between black/white)
DISH_RING = BLACK     # outer ring
DISH_EDGE = BLACK     # thin edge

# V-BLACK cell proportions
VBLACK_PROPORTION_LEVELS = [0.40, 0.42, 0.44, 0.46, 0.48, 0.52, 0.54, 0.56, 0.58, 0.60]

# Automated aid onset (relative to dot stimulus onset)
# 0   = aid appears simultaneously with dot stimulus
# >0  = aid delayed (ms after dot onset)
# <0  = aid advanced (ms before dot onset)
AID_ONSET_MS = 0
AID_TRANSPARENCY_LEVELS = {"none", "low", "high"}

# -----------------------------
# Adaptive staircase (manual-only)
# -----------------------------
DELTA_INIT = 0.20            # starting distance from 0.5 (e.g., 0.20 -> 0.30/0.70)
DELTA_SD   = 0.01            # sampling SD for trial-wise delta in staircase mode
DELTA_MIN  = 1/N_DOTS        # hardest allowed (closest to 0.5)
DELTA_MAX  = 0.25            # easiest allowed
DELTA_STEP_DOWN = 0.01       # starting (large) down-step
DELTA_STEP_DOWN_MIN = 0.001  # target min down-step by trial 50
# Burn-in period with annealing
BURNIN_TRIALS = 50           # reach DELTA_STEP_DOWN_MIN at trial 50 (inclusive)
# Calibration summary window
# None = use all eligible trials after burn-in exclusion
# int  = use only the most recent N eligible trials after burn-in exclusion
CALIB_SUMMARY_LAST_N = 150

# -----------------------------
# Fixed-delta mode (works for automation and manual blocks)
# -----------------------------
# FIXED_DELTA_ON = False        # True = ignore staircase + fixed props, use FIXED_DELTA_VALUE
# FIXED_DELTA_VALUE = 0.10      # e.g., carry over from previous manual staircase block

# -----------------------------
# Feedback screen (post-trial)
# -----------------------------
FEEDBACK_MS = 1000   # duration of feedback screen in ms
# Feedback words are bold dark grey on the task grey (no coloured text, no panel).
FEEDBACK_CORRECT_COLOR = ELEMENT_COLOR
FEEDBACK_ERROR_COLOR   = ELEMENT_COLOR
FEEDBACK_SLOW_COLOR    = ELEMENT_COLOR

# Trial timing
FIXATION_DURATION_MS = 750

# ---------------- Eye tracking: areas of interest (AOIs) and screen geometry ----------------
# Placeholders: measure the lab screen's visible image width and the eye-to-
# screen distance at the chin rest and pass them with --screen-width-cm /
# --view-distance-cm (R: screen_width_cm / view_distance_cm). px/deg uses the
# window surface width, which is also the EyeLink screen_pixel_coords space.
SCREEN_WIDTH_CM_DEFAULT = 53.0
VIEW_DISTANCE_CM_DEFAULT = 60.0
SCREEN_WIDTH_CM = SCREEN_WIDTH_CM_DEFAULT
VIEW_DISTANCE_CM = VIEW_DISTANCE_CM_DEFAULT
# AOIs (static: nothing moves between areas during a trial): AID = the aid
# banner ("AID JUDGES:" + the widest of BLACK / WHITE / #####), STIM = the
# sample dish (a circle, IAREA ELLIPSE), TIMER = the countdown at its widest,
# PROGRESS = progress bar + "Samples left" label, RESP_D / RESP_J = the left
# (D) and right (J) response-label columns. Each is padded by AOI_PAD_DEG, or
# where that is smaller (other screen geometries) by the largest pad that keeps
# it at least AOI_MIN_SEPARATION_PX from each neighbour padded alike (exact
# shapes), so the padded AOIs never overlap. Padded boxes
# may run past the screen edge (TIMER, PROGRESS, RESP_D, RESP_J); they are
# logged unclipped.
AOI_PAD_DEG = 1.0
AOI_MIN_SEPARATION_PX = 1.0
AOI_NAMES = ("AID", "STIM", "TIMER", "PROGRESS", "RESP_D", "RESP_J")
AOI_SHAPES = {"AID": "RECTANGLE", "STIM": "ELLIPSE", "TIMER": "RECTANGLE", "PROGRESS": "RECTANGLE",
              "RESP_D": "RECTANGLE", "RESP_J": "RECTANGLE"}
# EyeLink calibration / validation target area (fraction of the screen, x y,
# centred). x keeps the EyeLink default; y is widened at launch so the target
# rows reach the centre of every AOI (aid banner at the top, response labels at
# the bottom), but the rows stay CALIBRATION_EDGE_MARGIN_DEG inside the screen
# edge: targets at the very edge are where a desktop-mount tracker loses the eye
# (eyelid at the top, corneal reflection at the bottom), and one bad target
# degrades the whole calibration. See calibration_area_proportion().
CALIBRATION_AREA_X = 0.88
CALIBRATION_AREA_Y_DEFAULT = 0.83
CALIBRATION_EDGE_MARGIN_DEG = 1.0
AOI_PARTS = ("x", "y", "w", "h", "pad")      # padded bounding box (px) and the pad used (px)
DISH_RING_OUTSET = 3                        # draw_petri_dish: the ring reaches DISH_RADIUS + 3
SHOW_AOIS = False                           # --show-aois (development only): outline the padded AOIs
AOI_LAYOUT = None                           # {name: (x, y, w, h, pad)}; set by configure_aoi_layout()
GEOMETRY_TRIAL_FIELDS = ("screen_width_px", "screen_height_px", "screen_width_cm", "view_distance_cm",
                         "px_per_deg", "aoi_pad_deg")
AOI_TRIAL_FIELDS = tuple(f"aoi_{name.lower()}_{part}" for name in AOI_NAMES for part in AOI_PARTS)
TRIAL_DEADLINE_MS = 10000   # 10 seconds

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
    os.path.join(os.path.dirname(os.path.abspath(__file__)), "fonts"),  # next to this script
    os.path.join(os.sep, "python", "fonts"),  # /python/fonts
    os.path.join("python", "fonts"),          # python/fonts
    os.path.join(".", "python", "fonts"),     # ./python/fonts
    os.path.join("fonts"),                    # fonts (fallback)
]

# -----------------------------
# Text coloring toggles
# -----------------------------
TEXT_COLORING_UI_ON = False      # instructions + bottom prompt ("D = BLACK", "J = WHITE")
TEXT_COLORING_AID_ON = False     # pupil-ready: the aid label is one grey, so it must be read (fixated)

RAW_COLOR_TOKENS = {"BLACK": VBLACK, "WHITE": VWHITE}

COLOR_TOKENS_UI  = RAW_COLOR_TOKENS if TEXT_COLORING_UI_ON  else {}
COLOR_TOKENS_AID = RAW_COLOR_TOKENS if TEXT_COLORING_AID_ON else {}

# ---------------- Post-block slider questions -----------------------------

ENABLE_POSTBLOCK_SLIDERS = True

SLIDER_ITEMS_MANUAL = [
    {
        "key": "perc_self_correct",
        "question": "For your responses, what percentage do you think were correct in the preceding block of trials?",
    },
]

SLIDER_ITEMS_AUTOMATION = [
    {
        "key": "perc_auto_correct",
        "question": "For the automation's recommendations, what percentage do you think were correct in the preceding block of trials?",
    },
    {
        "key": "perc_self_correct",
        "question": "For your responses, what percentage do you think were correct in the preceding block of trials?",
    },
]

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
            base_color=TEXT_COLOR,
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
            base_color=TEXT_COLOR,
            rect=(content_x, track_y - S(85), content_w, S(40)),
            line_spacing=S(4),
            blank_spacing=S(8),
            vert_center=True,
        )

        # Track
        track_rect = pygame.Rect(track_x, track_y, track_w, track_h)
        pygame.draw.rect(screen, SLIDER_TRACK_COLOR, track_rect, border_radius=max(1, S(6)))

        # Fill to current point
        knob_x = idx_to_x(current_idx)
        fill_w = knob_x - track_x
        if fill_w > 0:
            fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
            pygame.draw.rect(screen, TEXT_COLOR, fill_rect, border_radius=max(1, S(6)))

        # Tick marks
        for tx in tick_xs:
            pygame.draw.line(
                screen,
                TEXT_COLOR,
                (tx, track_y - S(10)),
                (tx, track_y + track_h + S(10)),
                max(1, S(2))
            )

        # Knob
        knob_y = track_y + track_h // 2
        pygame.draw.circle(screen, TEXT_COLOR, (knob_x, knob_y), knob_r)

        # Endpoint labels under the slider
        end_label_font = load_font(FONT_LIGHT, max(9, S(FONT_SMALL_BASE)))
        left_lab = anchor_labels[0]
        right_lab = anchor_labels[-1]

        left_img = end_label_font.render(left_lab, True, TEXT_COLOR)
        right_img = end_label_font.render(right_lab, True, TEXT_COLOR)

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
        #         base_color=TEXT_COLOR,
        #         rect=(tx - S(90), labels_y, S(180), S(80)),
        #         line_spacing=S(4),
        #         blank_spacing=S(6),
        #         vert_center=False,
        #     )
    
        # Hint between slider and button
        hint = "Drag the slider to respond"
        hint_y = track_y + S(120)
        draw_text(screen, font, hint, TEXT_COLOR, (cx, hint_y))

        # Continue button
        elapsed = pygame.time.get_ticks() - t0
        enabled = slider_moved and elapsed >= min_show_ms
        draw_button(screen, btn_rect, "Continue", font, enabled=enabled)

        pygame.display.flip()
        
def run_questionnaire_intro_screen(screen, clock, font_title, font_body, min_show_ms=250):
    """
    Vertically centered intro screen before post-block questionnaire.
    """
    title = "AUTOMATED DECISION AID"
    body = (
        "The following questionnaire relates to your trust in the Automated Decision Aid. "
        "For each item, the scale ranges from strongly disagree to strongly agree. "
        "Please indicate how much you agree or disagree with the following statements "
        "by dragging the slider."
    )
    prompt = "Press any key to continue"

    screen.fill(BG_INSTRUCTIONS)

    # --- Layout calculations ---
    content_width = WIDTH - S(240)
    content_x = S(120)

    line_spacing = S(10)
    blank_spacing = S(24)

    # Measure wrapped body height
    body_items = layout_rich_text_blocks(body, font_body, max_width=content_width)
    body_height = measure_rich_block_height(
        body_items,
        font_body,
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
    )

    title_height = font_title.get_height()
    prompt_height = font_body.get_height()

    block_gap = S(30)  # space between title/body/prompt

    total_height = (
        title_height
        + block_gap
        + body_height
        + block_gap
        + prompt_height
    )

    start_y = HEIGHT // 2 - total_height // 2

    # --- Draw Title ---
    title_img = font_title.render(title, True, TEXT_COLOR)
    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, start_y))

    # --- Draw Body ---
    body_y = start_y + title_height + block_gap

    draw_rich_text_centered(
        surface=screen,
        text=body,
        font=font_body,
        base_color=TEXT_COLOR,
        rect=(content_x, body_y, content_width, body_height),
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
        vert_center=False,
    )

    # --- Draw Prompt ---
    prompt_y = body_y + body_height + block_gap

    draw_text(
        screen,
        font_body,
        prompt,
        TEXT_COLOR,
        (WIDTH // 2, prompt_y + prompt_height // 2)
    )

    pygame.display.flip()

    wait_for_keypress(clock, min_show_ms=min_show_ms)
    
    
def run_postblock_questionnaire(
    screen,
    clock,
    font,
    participant_id=None,
    block_name=None,
    block_idx=None,
    run_timestamp=None,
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
            "question_idx": idx,
            "question": item["question"],
            "left_anchor": item["left_anchor"],
            "right_anchor": item["right_anchor"],
            "response": int(resp),
            "scale_min": QUESTION_SCALE_MIN,
            "scale_max": QUESTION_SCALE_MAX,
        })

    return responses

# -----------------------------
# Helpers
# -----------------------------
def quit_clean():
    pygame.quit()
    sys.exit()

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

def _wrap_words_to_width(words, font, max_width):
    space_w = font.size(" ")[0]
    lines = []
    current = []
    current_w = 0

    for word in words:
        w = font.size(word)[0]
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

def layout_rich_text_blocks(text, font, max_width):
    raw_lines = text.split("\n")
    laid_out = []

    for raw in raw_lines:
        if raw.strip() == "":
            laid_out.append(None)
            continue

        tokens = raw.split(" ")
        wrapped = _wrap_words_to_width(tokens, font, max_width=max_width)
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
):
    if color_tokens is None:
        color_tokens = {}

    x, y, w, h = rect
    cx = x + w // 2
    line_h = font.get_height()

    items = layout_rich_text_blocks(text, font, max_width=w)
    total_h = measure_rich_block_height(items, font, line_spacing=line_spacing, blank_spacing=blank_spacing)
    start_y = y + (h - total_h) // 2 if vert_center else y

    space_w = font.size(" ")[0]
    yy = start_y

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
                col_word = color_tokens.get(word, base_color)
                img_word = font.render(word, True, col_word)
                surface.blit(img_word, (xx, yy))
                xx += img_word.get_width()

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
  
def apply_pilot_settings(block_cfg):
    """--pilot: 40 calibration trials (burn-in 10, summary over the last 20), 20 per part of each condition."""
    cfg = dict(block_cfg)
    if cfg["name"] == "CALIBRATION":
        cfg.update(N_TRIALS=PILOT_CALIBRATION_N_TRIALS, BURNIN_TRIALS=PILOT_BURNIN_TRIALS,
                   CALIB_SUMMARY_LAST_N=PILOT_CALIB_SUMMARY_LAST_N)
    else:
        cfg["N_TRIALS"] = PILOT_PART_N_TRIALS
    return cfg


def block_is_eye_tracked(block_name) -> bool:
    """True for the conditions (each part gets an EDF); False for the CALIBRATION staircase."""
    return str(block_name).upper() in EYE_TRACKED_BLOCKS


def part_tag(block_cfg) -> str:
    """File-name tag of a part: "_P1", "_P2" for blocks run in parts, "" for CALIBRATION (one part)."""
    return f"_P{int(block_cfg.get('PART', 1))}" if int(block_cfg.get("N_PARTS", 1)) > 1 else ""


def part_trialid(block_idx, part, trial_number) -> str:
    """Tracker trial id: B<block_idx>P<part>T<trial>, unique within the session (as in the ATC task)."""
    return f"B{int(block_idx)}P{int(part)}T{int(trial_number)}"


def build_blocks_for_participant(participant_id: int, blocks_template=None, pilot=False):
    """
    The participant's designed session, one entry per part: CALIBRATION (one
    part), then MANUAL / AUTOMATION1 / AUTOMATION2 in the order of their
    counterbalance row (counterbalance_allocation_for_participant), each as
    N_PARTS consecutive parts of N_TRIALS trials. Each part carries its block's
    1-based position in the session (SESSION_IDX, used as block_idx and in file
    names; the same for every part of a block), PART (1-based) and N_PARTS,
    PART_TRIAL_OFFSET (trials of the same block before it, for block_trial_idx),
    BLOCK_TOTAL_N_TRIALS, and the allocation fields.
    """
    blocks_template = BLOCKS if blocks_template is None else blocks_template
    by_name = {b["name"]: copy_block_config(b) for b in blocks_template}
    allocation = counterbalance_allocation_for_participant(participant_id)
    session = [by_name["CALIBRATION"]] + [by_name[name] for name in allocation["block_order"]]
    out = []
    for idx, cfg in enumerate(session, start=1):
        if pilot:
            cfg = apply_pilot_settings(cfg)
        n_parts = int(cfg.get("N_PARTS", 1))
        n_trials = int(cfg["N_TRIALS"])
        for part in range(1, n_parts + 1):
            part_cfg = dict(cfg)
            part_cfg.update(
                SESSION_IDX=idx,
                PART=part,
                N_PARTS=n_parts,
                PART_TRIAL_OFFSET=(part - 1) * n_trials,
                BLOCK_TOTAL_N_TRIALS=n_parts * n_trials,
                PILOT=bool(pilot),
                COUNTERBALANCE_ROW=allocation["counterbalance_row"],
                CONDITION_ORDER_IDX=allocation["condition_order_idx"],
                BLOCK_ORDER=allocation["block_order_str"],
            )
            out.append(part_cfg)
    return out

def key_mapping_for_participant(participant_id: int):
    """
    Key mapping from the participant's counterbalance row (flips in 6-participant chunks):
      - p 1-6:   standard  (D->BLACK, J->WHITE)
      - p 7-12:  flipped   (J->BLACK, D->WHITE)
      - p 13-18: standard
      - p 19-24: flipped
      ... etc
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
                fill_enabled=BUTTON_FILL, fill_disabled=BUTTON_DISABLED_FILL,
                border_enabled=BUTTON_FILL, border_disabled=BUTTON_DISABLED_EDGE,
                text_enabled=BUTTON_LABEL, text_disabled=BUTTON_DISABLED_LABEL):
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
        anchors = [
            (0, "All incorrect"),
            (50, "Half correct and half incorrect"),
            (100, "All correct"),
        ]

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
            base_color=TEXT_COLOR,
            rect=q_rect,
            line_spacing=S(10),
            blank_spacing=S(18),
            vert_center=True,
        )

        # Current value label
        val_txt = f"{value}%"
        val_img = font_title.render(val_txt, True, TEXT_COLOR)
        screen.blit(val_img, (cx - val_img.get_width() // 2, track_y - S(80)))

        # Track
        pygame.draw.rect(screen, SLIDER_TRACK_COLOR, track_rect, border_radius=max(1, S(6)))

        # Fill up to knob
        fill_w = value_to_x(value) - track_x
        if fill_w > 0:
            fill_rect = pygame.Rect(track_x, track_y, fill_w, track_h)
            pygame.draw.rect(screen, TEXT_COLOR, fill_rect, border_radius=max(1, S(6)))

        # Tick marks
        for tx in tick_positions:
            pygame.draw.line(
                screen,
                TEXT_COLOR,
                (tx, track_y - S(10)),
                (tx, track_y + track_h + S(10)),
                max(1, S(2))
            )

        # Knob
        knob_x = value_to_x(value)
        knob_y = track_y + track_h // 2
        pygame.draw.circle(screen, TEXT_COLOR, (knob_x, knob_y), knob_r)

        # Anchor labels under slider
        label_font = load_font(FONT_LIGHT, max(8, S(FONT_SMALL_BASE)))
        label_y = track_y + S(34)

        for (val, text), tx in zip(anchors, tick_positions):
            draw_rich_text_centered(
                surface=screen,
                text=text,
                font=label_font,
                base_color=TEXT_COLOR,
                rect=(tx - S(140), label_y, S(280), S(110)),
                line_spacing=S(4),
                blank_spacing=S(8),
                vert_center=False,
            )

        # Instruction line between labels and button
        hint = "Drag the slider to respond"
        hint_y = track_y + S(170)
        draw_text(screen, font_body, hint, TEXT_COLOR, (cx, hint_y))

        # Continue button
        elapsed = pygame.time.get_ticks() - t0
        enabled = slider_moved and elapsed >= min_show_ms
        draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

        pygame.display.flip()
        

def run_postblock_slider_questions(
    screen,
    clock,
    font_title,
    font_body,
    participant_id,
    run_ts,
    block_name,
    block_idx,
    output_dir="output",
):
    """
    Runs the appropriate set of slider questions for a block.
    Returns: list of dict rows OR {"quit": True} OR [] (if disabled)
    """
    if not ENABLE_POSTBLOCK_SLIDERS:
        return []

    if block_name in ("CALIBRATION", "MANUAL"):
        items = SLIDER_ITEMS_MANUAL
    elif block_name in ("AUTOMATION1", "AUTOMATION2"):
        items = SLIDER_ITEMS_AUTOMATION
    else:
        return []  # no sliders for other blocks

    rows = []
    for i, it in enumerate(items, start=1):
        if it["key"] == "perc_self_correct":
            anchors = [
                (0, "All incorrect"),
                (50, "Half correct and half incorrect"),
                (100, "All correct"),
            ]
        else:
            anchors = [
                (0, "All incorrect"),
                (50, "Half correct and half incorrect"),
                (100, "All correct"),
            ]

        resp = run_slider_question_screen(
            screen=screen,
            clock=clock,
            font_title=font_title,
            font_body=font_body,
            question=it["question"],
            initial_value=50,
            min_show_ms=250,
            anchors=anchors,
        )

        if isinstance(resp, dict) and resp.get("quit"):
            return {"quit": True}

        rows.append({
            "participant_id": participant_id,
            "run_timestamp": run_ts,
            "block": block_name,
            "block_idx": block_idx,
            "question_idx": i,
            "question_key": it["key"],
            "question": it["question"],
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

def _latest_delta_csv(output_dir="output", participant_id=None, block_name=None, pilot=False):
    """
    Returns path to most recent delta_*.csv in output_dir.

    Optional filters:
      - participant_id: only files starting with f"delta_p{participant_id:03d}_"
      - block_name: only files containing _{block_name}.csv (e.g., "_CALIBRATION.csv")
      - pilot: pilot (_PILOT) and real calibrations are never mixed
    """
    if not os.path.isdir(output_dir):
        return None

    files = [
        f for f in os.listdir(output_dir)
        if f.startswith("delta_") and f.endswith(".csv")
    ]

    if participant_id is not None:
        prefix = f"delta_p{int(participant_id):03d}_"
        files = [f for f in files if f.startswith(prefix)]

    if block_name is not None:
        files = [f for f in files if f"_{block_name}.csv" in f]

    files = [f for f in files if (PILOT_SUFFIX + "_") in f] if pilot else [f for f in files if PILOT_SUFFIX not in f]

    if not files:
        return None

    # Timestamp is YYYYMMDD_HHMMSS so lexicographic sort == chronological
    files.sort()
    return os.path.join(output_dir, files[-1])

def load_delta_distribution_from_csv(csv_path):
    """
    Reads delta_block_mean and delta_block_sd from a delta_*.csv file.
    Returns (mean, sd) as floats, or (None, None) if not available.
    """
    try:
        with open(csv_path, "r", newline="") as f:
            reader = csv.DictReader(f)
            row = next(reader, None)
            if not row:
                return None, None

            m = row.get("delta_block_mean", None) # observed mean over trials in calibration block
            s = row.get("delta_block_sd", None) # observed sd over trials in calibration block
            # s = row.get("delta_sd_setting", None) # use fixed sd (true value used in calibration blocks)

            m = float(m) if m not in (None, "", "None") else None
            s = float(s) if s not in (None, "", "None") else None

            return m, s
    except Exception:
        return None, None


def get_latest_calibration_delta_for_participant(participant_id, output_dir="output", pilot=False):
    """
    Load the most recent CALIBRATION delta summary for this participant,
    regardless of timestamp.

    Returns:
        (delta_mean, delta_sd, path)
    where mean/sd may be None if no usable file exists.
    """
    latest_path = _latest_delta_csv(
        output_dir=output_dir,
        participant_id=participant_id,
        block_name="CALIBRATION",
        pilot=pilot,
    )

    if latest_path is None:
        return None, None, None

    delta_mean, delta_sd = load_delta_distribution_from_csv(latest_path)
    return delta_mean, delta_sd, latest_path
  
  
def clamp(x, lo, hi):
    return lo if x < lo else hi if x > hi else x

def sample_delta_from_mean(delta_mean, delta_sd):
    d = random.gauss(delta_mean, delta_sd)
    return clamp(d, DELTA_MIN, DELTA_MAX)

def pick_vblack_prop_from_delta(delta, planned_class=None):
    """
    Returns V-BLACK proportion (BLACK) as 0.5 +/- delta: + for a scheduled
    V-BLACK sample, - for V-WHITE (random sign without a schedule).
    """
    if planned_class is None:
        sign = 1 if random.random() < 0.5 else -1
    else:
        sign = 1 if planned_class == "BLACK" else -1
    p = 0.5 + sign * delta
    # keep safely away from 0/1 boundaries
    return clamp(p, 0.001, 0.999)

def burnin_step_down(trial_in_block_1based, step_start, step_min, burnin_trials):
    """
    Linearly decreases step_start -> step_min over trials 1..burnin_trials.
    From trial burnin_trials onward, returns step_min.
    """
    if burnin_trials <= 1:
        return step_min

    t = max(1, int(trial_in_block_1based))
    if t >= burnin_trials:
        return step_min

    frac = (t - 1) / (burnin_trials - 1)   # 0 at trial 1, 1 at trial burnin_trials
    return step_start + frac * (step_min - step_start)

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

def dish_center():
    """Centre of the sample dish; the fixation cross is drawn here too."""
    return (WIDTH // 2, HEIGHT // 2 + S(DISH_CENTER_DY_BASE))


# -----------------------------
# Brightness disc and stimulus luminance (pupil-ready display)
# -----------------------------
#
# A trial frame's dish (N_DOTS black and white dots over the mid-grey fill) is
# brighter than the plain grey fill: at 50/50 the dish mean is about
# 0.30 linear luminance vs 0.22 for grey 128. Between samples (fixation,
# feedback, the drift check) the dish area is therefore drawn as a uniform
# "brightness disc" whose grey matches the mean linear luminance of 50/50 dish
# renders at the launch's actual geometry (dot size rounding makes the match
# resolution dependent: grey ~148-156). The measurement uses the real dot
# drawing, so dot overlap is included.
#
# Each trial also logs the luminance of its own sample at onset: V-BLACK
# samples are darker than V-WHITE ones (about +/-24% of the dish, +/-6% of the
# whole screen, at the largest delta 0.25; about +/-1% of the screen at a
# typical calibrated delta of 0.03). Analyses of pupil size should control for
# stim_mean_lum / screen_lum_diff_pct.

LUM_REFERENCE_N_FIELDS = 6         # 50/50 dot fields averaged for the disc grey
LUM_REFERENCE_SEED = 20270301      # fixed: the global random stream is not touched
BRIGHTNESS_DISC_COLOR = DISH_FILL  # set by calibrate_brightness_disc() for the launch geometry
LUM_REF_DISH = None                # mean linear luminance of a 50/50 dish (reference)
LUM_REF_SCREEN = None              # whole-screen reference (dish at LUM_REF_DISH, rest BG)
_DISH_MASK_CACHE = {}


def srgb_to_linear(v):
    """sRGB channel value (0-255) -> linear-light value (0-1)."""
    c = float(v) / 255.0
    return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4


def grey_luminance(level):
    """Relative luminance (Rec.709, linear) of the grey (level, level, level)."""
    return srgb_to_linear(level)


def nearest_grey_for_luminance(lum):
    return min(range(256), key=lambda g: abs(grey_luminance(g) - lum))


def _dish_measure_surfaces(radius):
    """(dot layer, dish mask, dish pixel count) for a dish-sized local surface (cached per radius)."""
    if radius not in _DISH_MASK_CACHE:
        size = 2 * radius + 2
        disc = pygame.Surface((size, size), pygame.SRCALPHA)
        disc.fill((0, 0, 0, 0))
        pygame.draw.circle(disc, (255, 255, 255, 255), (radius + 1, radius + 1), radius, width=0)
        dish_mask = pygame.mask.from_surface(disc, 127)
        _DISH_MASK_CACHE[radius] = (pygame.Surface((size, size), pygame.SRCALPHA), dish_mask, dish_mask.count())
    return _DISH_MASK_CACHE[radius]


def measure_dish_luminance(dots, center, radius=None):
    """
    Mean linear luminance of the dish fill area as drawn at onset: the dots
    (opaque, later dots covering earlier ones, as in draw_trial_frame) over
    DISH_FILL. Exact for DOT_ALPHA = 255 (circles are not antialiased, so every
    pixel is black, white or fill): pixel counts come from C masks restricted
    to the dish disc (about 10 ms at 1920x1080, during trial preparation).
    """
    radius = DISH_RADIUS if radius is None else radius
    layer, dish_mask, n_dish = _dish_measure_surfaces(radius)
    layer.fill((0, 0, 0, 0))
    ox, oy = center[0] - radius - 1, center[1] - radius - 1
    for dot in dots:
        r, g, b = dot["col"]
        pygame.draw.circle(layer, (r, g, b, 255), (int(dot["x"]) - ox, int(dot["y"]) - oy), DOT_RADIUS)
    n_covered = pygame.mask.from_surface(layer, 127).overlap_area(dish_mask, (0, 0))
    n_white = pygame.mask.from_threshold(layer, (255, 255, 255, 255), (1, 1, 1, 255)).overlap_area(dish_mask, (0, 0))
    n_black = n_covered - n_white
    n_fill = n_dish - n_covered
    return (n_white * grey_luminance(VWHITE[0]) + n_black * grey_luminance(VBLACK[0])
            + n_fill * grey_luminance(DISH_FILL[0])) / n_dish


def calibrate_brightness_disc():
    """Set BRIGHTNESS_DISC_COLOR / LUM_REF_* from 50/50 dot fields at the current geometry."""
    global BRIGHTNESS_DISC_COLOR, LUM_REF_DISH, LUM_REF_SCREEN
    state = random.getstate()
    try:
        random.seed(LUM_REFERENCE_SEED)
        center = dish_center()
        lums = []
        for _ in range(LUM_REFERENCE_N_FIELDS):
            dots, _, _ = make_trial_dots(N_DOTS, 0.5, center, DISH_RADIUS)
            lums.append(measure_dish_luminance(dots, center))
    finally:
        random.setstate(state)
    LUM_REF_DISH = sum(lums) / len(lums)
    grey = nearest_grey_for_luminance(LUM_REF_DISH)
    BRIGHTNESS_DISC_COLOR = (grey, grey, grey)
    _, _, n_dish = _dish_measure_surfaces(DISH_RADIUS)
    frac = n_dish / float(WIDTH * HEIGHT)
    LUM_REF_SCREEN = LUM_REF_DISH * frac + grey_luminance(BG[0]) * (1.0 - frac)
    print(f"[DISPLAY] brightness disc grey {grey} (50/50 dish luminance {LUM_REF_DISH:.5f}, "
          f"disc {grey_luminance(grey):.5f})")
    return BRIGHTNESS_DISC_COLOR


def stimulus_luminance_fields(dots, center):
    """
    Per-trial luminance columns for the sample shown at onset (see README,
    Display). Empty until calibrate_brightness_disc() has run for the launch
    geometry (run_experiment does this; bare trial-loop tests do not).
    """
    if LUM_REF_DISH is None:
        return dict.fromkeys(LUMINANCE_FIELDS)
    lum = measure_dish_luminance(dots, center)
    _, _, n_dish = _dish_measure_surfaces(DISH_RADIUS)
    frac = n_dish / float(WIDTH * HEIGHT)
    return {
        "stim_mean_lum": round(lum, 6),
        "stim_lum_diff_pct": round(100.0 * (lum / LUM_REF_DISH - 1.0), 4),
        "screen_lum_diff_pct": round(100.0 * (lum - LUM_REF_DISH) * frac / LUM_REF_SCREEN, 4),
        "lum_ref_5050": round(LUM_REF_DISH, 6),
        "brightness_disc_grey": BRIGHTNESS_DISC_COLOR[0],
    }


def draw_brightness_disc(surface, center=None):
    """The dish drawn empty, filled with the brightness-disc grey (between samples)."""
    draw_petri_dish(surface, dish_center() if center is None else center, DISH_RADIUS,
                    fill=BRIGHTNESS_DISC_COLOR)


def draw_petri_dish(surface, center, radius, fill=DISH_FILL):
    # Fill: neutral mid-grey (the brightness-disc grey between samples)
    pygame.draw.circle(surface, fill, center, radius, width=0)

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
        draw_text(screen, font, prompt, TEXT_COLOR, (cx, prompt_y))

        # Input box
        border_col = TEXT_COLOR if active else INPUT_BORDER_INACTIVE
        pygame.draw.rect(screen, border_col, input_rect, max(1, S(2)))

        # Render entry + cursor
        show = entry
        if active and cursor_on:
            show = entry + "|"

        # keep text inside the box (simple left padding)
        pad_x   = S(10)
        text_surf = font.render(show, True, TEXT_COLOR)
        text_pos = (input_rect.left + pad_x, input_rect.centery - text_surf.get_height() // 2)
        screen.blit(text_surf, text_pos)

        # Continue button (disabled until valid)
        enabled = entry.isdigit() and len(entry) > 0

        if enabled:
            pygame.draw.rect(screen, BUTTON_FILL, btn_rect, 0)
            pygame.draw.rect(screen, BUTTON_FILL, btn_rect, max(1, S(3)))
            label_col = BUTTON_LABEL
        else:
            pygame.draw.rect(screen, BUTTON_DISABLED_FILL, btn_rect, 0)
            pygame.draw.rect(screen, BUTTON_DISABLED_EDGE, btn_rect, max(1, S(2)))
            label_col = BUTTON_DISABLED_LABEL

        draw_text(screen, font, "Continue", label_col, btn_rect.center)

        pygame.display.flip()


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
    speed  = "Try to respond as quickly and accurately as possible.\n"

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
        title_img = font_title.render(title, True, TEXT_COLOR)
        screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y))

        body_rect = (content_x, 0, content_w, HEIGHT)

        y += title_h + gap_title_to_body
        y = _draw_wrapped_at(screen, intro,  font_body,      TEXT_COLOR, body_rect, y, line_spacing, blank_spacing)
        y += gap_between_blocks
        y = _draw_wrapped_at(screen, press1, font_body_bold, TEXT_COLOR, body_rect, y, line_spacing, blank_spacing)
        y += gap_between_blocks
        y = _draw_wrapped_at(screen, press2, font_body_bold, TEXT_COLOR, body_rect, y, line_spacing, blank_spacing)
        y += gap_before_speed
        _draw_wrapped_at(screen, speed, font_body, TEXT_COLOR, body_rect, y, line_spacing, blank_spacing)

        draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

        pygame.display.flip()
  
  
def get_block_instruction_payload(block_name: str, block_cfg=None) -> dict:
    """
    Returns {"title": str, "slides": list[str]}
    """
    if block_name in BLOCK_INSTRUCTIONS:
        payload = dict(BLOCK_INSTRUCTIONS[block_name])
        slides = list(payload.get("slides", [payload.get("body", "")]))

        if block_name.startswith("AUTOMATION"):
            transparency_level = "none"
            if block_cfg is not None:
                transparency_level = block_cfg.get("AID_TRANSPARENCY", "none")
            slides = slides[:1] + [transparency_instruction_slide(transparency_level)] + slides[1:]

        payload["slides"] = slides

        return payload

    return {"title": f"{block_name} BLOCK", "slides": ["Instructions"]}
  
  
def block_title(block_name: str, block_cfg=None) -> str:
    return get_block_instruction_payload(block_name, block_cfg=block_cfg)["title"]
  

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
                    title_img = font_title.render(title, True, TEXT_COLOR)
                    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, y_draw))
                    y_draw += title_h + gap_title_to_body

                body_rect = (content_x, 0, content_w, HEIGHT)

                _draw_wrapped_at(
                    screen,
                    body,
                    font_body,
                    TEXT_COLOR,
                    body_rect,
                    y_draw,
                    line_spacing=line_spacing,
                    blank_spacing=blank_spacing
                )

                draw_button(screen, btn_rect, "Continue", font_body, enabled=enabled)

                pygame.display.flip()
                continue

            break
        
    
def draw_feedback_screen_state(
    screen,
    font,
    msg,
    bg_color=BG,
    text_color=TEXT_COLOR,
    prompt_text="Press any key to continue",
    prompt_font=None,
    prompt_color=TEXT_COLOR,
):
    """Feedback word, with the prompt below it, centred on the screen over the brightness disc."""
    if prompt_font is None:
        prompt_font = font

    screen.fill(bg_color)
    draw_brightness_disc(screen)

    img = font.render(msg, True, text_color)
    screen.blit(img, (WIDTH // 2 - img.get_width() // 2, HEIGHT // 2 - img.get_height() // 2))

    pimg = prompt_font.render(prompt_text, True, prompt_color)
    screen.blit(pimg, (WIDTH // 2 - pimg.get_width() // 2, HEIGHT // 2 + img.get_height() // 2 + S(16)))


def show_feedback_screen(
    screen,
    clock,
    font,
    msg,
    bg_color=BG,
    text_color=TEXT_COLOR,
    prompt_text="Press any key to continue",
    prompt_font=None,
    prompt_color=TEXT_COLOR,
    min_show_ms=250,   # prevents accidental carry-through from the response key
    on_first_flip=None,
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

        pygame.display.flip()
        if on_first_flip is not None:
            on_first_flip()
            on_first_flip = None


def draw_press_any_key_state(screen, font, msg="Press any key to continue", bg_color=BG, text_color=TEXT_COLOR):
    """In-block prompt: task grey, brightness disc, centred text."""
    screen.fill(bg_color)
    draw_brightness_disc(screen)
    draw_text(screen, font, msg, text_color, (WIDTH // 2, HEIGHT // 2))


def press_any_key_screen(
    screen,
    clock,
    font,
    msg="Press any key to continue",
    bg_color=BG,
    text_color=TEXT_COLOR,
    min_show_ms=250,
):
    """
    Blocking inter-trial screen: shows centered text and waits for any keypress.
    Window close button ignored; hard-quit (Option/Alt+Q) still works.
    """
    draw_press_any_key_state(screen, font, msg, bg_color=bg_color, text_color=text_color)
    pygame.display.flip()

    wait_for_keypress(clock, min_show_ms=min_show_ms)


def draw_fixation_frame(screen):
    """Fixation: task grey, brightness disc, dark-grey cross at the dish centre."""
    center = dish_center()
    screen.fill(BG)
    draw_brightness_disc(screen, center)
    draw_fixation_cross(screen, center=center, size=FIX_SIZE, color=FIX_COLOR, thickness=FIX_THICKNESS)


def fixation_cross_screen(screen, clock, ms, clock_fn=None):
    """Fixation cross on the brightness disc for ``ms``; returns {"onset_s": first flip time (clock_fn)}."""
    clock_fn = clock_fn or time.perf_counter
    onset_s = None
    t0 = pygame.time.get_ticks()

    while pygame.time.get_ticks() - t0 < ms:
        clock.tick(FPS)
        for ev in pygame.event.get():
            if ev.type == pygame.QUIT:
                pass
            if ev.type == pygame.KEYDOWN:
                if is_hard_quit_event(ev):
                    quit_clean()

        # Fixation cross at the dish centre, where the sample appears
        draw_fixation_frame(screen)

        pygame.display.flip()
        if onset_s is None:
            onset_s = clock_fn()
    return {"onset_s": onset_s}


def response_label_layout(font_small):
    """The two response-label columns: {"D": rect, "J": rect, "line_gap": px}.

    D's column is always on the left and J's on the right, at the bottom of the
    screen, each the width of its widest possible text (V-BLACK, V-WHITE,
    Press D, Press J) so the layout does not depend on the key mapping.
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


def _round_half_up(x: float) -> int:
    return int(math.floor(float(x) + 0.5))


def _round_half_random(x: float, rng) -> int:
    lo = math.floor(x)
    frac = x - lo
    if abs(frac - 0.5) < 1e-12:
        return int(lo + (1 if rng.random() < 0.5 else 0))
    return int(lo + (1 if frac > 0.5 else 0))


def build_block_schedule(n_trials: int, *, automation_on: bool, aid_acc: float = AID_ACCURACY_HIGH,
                         rng=None):
    """
    Pre-build a shuffled, exact-count schedule for one part of a block (as the
    ATC eye-tracking task's build_block_schedule); each part of a condition gets
    its own, so the condition totals are exact too.

    - Sample class: exactly half V-BLACK and half V-WHITE (odd n: the extra
      trial's class is random).
    - Aid correctness (aided blocks): exactly round(n * aid_acc) correct trials,
      with the aid errors split across V-BLACK / V-WHITE in proportion to class
      size (an odd split is resolved at random). 200-trial part: 95/5
      (AUTOMATION1) and 65/35 (AUTOMATION2) aid-correct/incorrect within EACH
      class; pilot 20-trial part: 19/1 and 13/7 overall.
    Returns a list of dicts with keys stimulus ("BLACK" / "WHITE") and
    aid_correct (True / False, or None in unaided blocks).
    """
    if rng is None:
        rng = random
    n = int(n_trials)
    if n <= 0:
        return []
    n_black = n // 2 + (1 if (n % 2 == 1 and rng.random() < 0.5) else 0)
    n_white = n - n_black

    if not automation_on:
        classes = ["BLACK"] * n_black + ["WHITE"] * n_white
        rng.shuffle(classes)
        return [{"stimulus": c, "aid_correct": None} for c in classes]

    n_correct = _round_half_up(n * float(aid_acc))
    n_incorrect = n - n_correct
    inc_black = _round_half_random(n_incorrect * n_black / n, rng)
    inc_black = max(0, min(inc_black, n_black, n_incorrect))
    inc_white = n_incorrect - inc_black
    if inc_white > n_white:
        inc_black += inc_white - n_white
        inc_white = n_white

    trials = (
        [{"stimulus": "BLACK", "aid_correct": True}] * (n_black - inc_black)
        + [{"stimulus": "BLACK", "aid_correct": False}] * inc_black
        + [{"stimulus": "WHITE", "aid_correct": True}] * (n_white - inc_white)
        + [{"stimulus": "WHITE", "aid_correct": False}] * inc_white
    )
    trials = [dict(t) for t in trials]
    rng.shuffle(trials)
    return trials


def make_aid_recommendation(stimulus, aid_correct=None, accuracy=None):
    """
    The aid's label for a sample of class ``stimulus``: the true class when the
    scheduled ``aid_correct`` is True, else the other class. Without a schedule
    (aid_correct None), a Bernoulli draw with ``accuracy``.
    """
    if aid_correct is None:
        aid_correct = random.random() < float(accuracy)
    if aid_correct:
        return stimulus, True
    other = "WHITE" if stimulus == "BLACK" else "BLACK"
    return other, False


def draw_aid_recommendation_top_center(
    screen,
    font_label,   # small font for "RECOMMENDATION:"
    font_main,    # large font for recommendation
    rec_label,
    show_value=True,
    transparency_level="none",
    evidence_black_pct=None,
    evidence_white_pct=None,
    dish_top_limit=None,
):
    cx = WIDTH // 2
    top_padding = S(8)
    line_gap = max(1, S(4))
    detail_font = load_font(FONT_LIGHT, max(10, S(FONT_SMALL_BASE - 1)))

    img_label = font_label.render("AID JUDGES:", True, AID_TEXT_COLOR)
    img_main = None
    detail_imgs = []

    if show_value:
        phrase = f"{rec_label}"
        col = AID_TEXT_COLOR if rec_label == "#####" else COLOR_TOKENS_AID.get(rec_label, AID_TEXT_COLOR)
        img_main = font_main.render(phrase, True, col)

        detail_lines = []
        if transparency_level in ("low", "high"):
            detail_lines.append(f"Reason: The available evidence favors {rec_label}")

        if transparency_level == "high":
            detail_lines.append(
                f"Basis: Stimulus scan estimates {evidence_black_pct:.1f}% BLACK and {evidence_white_pct:.1f}% WHITE"
            )
            detail_lines.append("Decision rule: Choose the higher-evidence category")

        detail_imgs = [detail_font.render(line, True, AID_TEXT_COLOR) for line in detail_lines]

    total_height = img_label.get_height()
    if img_main is not None:
        total_height += line_gap + img_main.get_height()
    if detail_imgs:
        total_height += len(detail_imgs) * line_gap + sum(img.get_height() for img in detail_imgs)

    y0 = top_padding
    if dish_top_limit is not None:
        max_bottom = dish_top_limit - S(18)
        y0 = min(y0, max_bottom - total_height)
        y0 = max(S(4), y0)

    screen.blit(img_label, (cx - img_label.get_width() // 2, y0))

    value_rect = None
    detail_rects = []
    if img_main is not None:
        current_y = y0 + img_label.get_height() + line_gap
        value_rect = img_main.get_rect(midtop=(cx, current_y))
        screen.blit(img_main, value_rect)
        current_y = value_rect.bottom + line_gap

        for detail_img in detail_imgs:
            if transparency_level == "low":
                detail_rect = detail_img.get_rect(midtop=(cx, current_y))
            else:
                detail_rect = detail_img.get_rect(midtop=(cx, current_y))
            screen.blit(detail_img, detail_rect)
            detail_rects.append(detail_rect)
            current_y = detail_rect.bottom + line_gap

    return {
        "label_rect": img_label.get_rect(midtop=(cx, y0)),
        "value_rect": value_rect,
        "detail_rects": detail_rects,
    }


# -----------------------------
# Areas of interest (eye tracking)
# -----------------------------
def current_px_per_deg():
    return pixels_per_degree(WIDTH, SCREEN_WIDTH_CM, VIEW_DISTANCE_CM)


def _union(*rects):
    x0 = min(r[0] for r in rects)
    y0 = min(r[1] for r in rects)
    x1 = max(r[0] + r[2] for r in rects)
    y1 = max(r[1] + r[3] for r in rects)
    return (x0, y0, x1 - x0, y1 - y0)


def aoi_regions_unpadded(fonts):
    """What each AOI covers on a trial frame, (x, y, w, h) px; STIM is the dish's bounding square."""
    scratch = pygame.Surface((WIDTH, HEIGHT))
    center = dish_center()
    banner = []
    for label in ("BLACK", "WHITE", "#####"):
        lay = draw_aid_recommendation_top_center(scratch, fonts["aid_label"], fonts["aid"], label,
                                                 show_value=True, transparency_level="none",
                                                 dish_top_limit=center[1] - DISH_RADIUS)
        banner += [tuple(lay["label_rect"]), tuple(lay["value_rect"])]
    r = DISH_RADIUS + DISH_RING_OUTSET
    timer_w = max(fonts["body"].size(f"{v / 10.0:4.1f}s")[0] for v in range(0, 101))
    max_n = max(CALIBRATION_N_TRIALS, PART_N_TRIALS)       # "Samples left" counts within the part
    label_w = max(fonts["small"].size(f"Samples left: {n}")[0] for n in range(1, max_n + 1))
    bar = (WIDTH - PB_PAD - PB_W, PB_PAD, PB_W, PB_H)
    label = (WIDTH - PB_PAD - PB_W, PB_PAD + PB_H + 6, label_w, fonts["small"].get_height())
    resp = response_label_layout(fonts["small"])
    return {
        "AID": _union(*banner),
        "STIM": (center[0] - r, center[1] - r, 2 * r, 2 * r),
        "TIMER": (PB_PAD, PB_PAD, timer_w, fonts["body"].get_height()),
        "PROGRESS": _union(bar, label),
        "RESP_D": tuple(resp["D"]),
        "RESP_J": tuple(resp["J"]),
    }


def aoi_gap(name_a, a, name_b, b):
    """Shortest distance (px) between two AOI regions (0 if they touch or overlap).
    RECTANGLE regions are (x, y, w, h); an ELLIPSE region is its bounding box and must be a circle."""
    def circle(rect):
        if abs(rect[2] - rect[3]) > 1e-6:
            raise ValueError("elliptical AOIs must be circles")
        return (rect[0] + rect[2] / 2.0, rect[1] + rect[3] / 2.0), rect[2] / 2.0

    ea, eb = AOI_SHAPES.get(name_a) == "ELLIPSE", AOI_SHAPES.get(name_b) == "ELLIPSE"
    if ea and eb:
        (ca, ra), (cb, rb) = circle(a), circle(b)
        return max(0.0, math.hypot(ca[0] - cb[0], ca[1] - cb[1]) - ra - rb)
    if ea or eb:
        (c, r), rect = (circle(a), b) if ea else (circle(b), a)
        nx = min(max(c[0], rect[0]), rect[0] + rect[2])
        ny = min(max(c[1], rect[1]), rect[1] + rect[3])
        return max(0.0, math.hypot(c[0] - nx, c[1] - ny) - r)
    dx = max(b[0] - (a[0] + a[2]), a[0] - (b[0] + b[2]), 0.0)
    dy = max(b[1] - (a[1] + a[3]), a[1] - (b[1] + b[3]), 0.0)
    return math.hypot(dx, dy)


def _inflate(rect, p):
    return (rect[0] - p, rect[1] - p, rect[2] + 2 * p, rect[3] + 2 * p)


def pair_pad_limit(name_a, a, name_b, b, nominal, min_sep=None):
    """Largest equal pad p <= nominal that keeps regions a and b, both padded by p, at least
    ``min_sep`` px apart (exact shapes: padded rectangles keep square corners, a padded circle
    stays a circle). Where the nearest features are an edge and a point this is
    (gap - min_sep) / 2; near a rectangle corner the padded gap shrinks faster than 2p, so less."""
    min_sep = AOI_MIN_SEPARATION_PX if min_sep is None else min_sep

    def gap_at(p):
        return aoi_gap(name_a, _inflate(a, p), name_b, _inflate(b, p))

    if gap_at(nominal) >= min_sep:
        return nominal
    if gap_at(0.0) < min_sep:
        raise ValueError(f"AOIs {name_a} and {name_b} are closer than {min_sep} px")
    lo, hi = 0.0, nominal
    for _ in range(60):                         # bisection: gap_at decreases with p
        mid = (lo + hi) / 2.0
        if gap_at(mid) >= min_sep:
            lo = mid
        else:
            hi = mid
    return lo


def compute_aoi_layout(fonts):
    """
    Padded AOIs {name: (x, y, w, h, pad)}: each region padded by AOI_PAD_DEG,
    or, where that is smaller, by the largest pad that keeps it and each
    neighbour (padded alike) at least AOI_MIN_SEPARATION_PX apart
    (pair_pad_limit), so padded AOIs never overlap.
    """
    nominal = AOI_PAD_DEG * current_px_per_deg()
    raw = aoi_regions_unpadded(fonts)
    out = {}
    for name in AOI_NAMES:
        pad = min([nominal] + [pair_pad_limit(name, raw[name], other, raw[other], nominal)
                               for other in AOI_NAMES if other != name])
        x, y, w, h = raw[name]
        out[name] = (x - pad, y - pad, w + 2 * pad, h + 2 * pad, pad)
    return out


def aois_separated(layout, min_gap=0.5):
    """Every pair of padded AOIs is more than ``min_gap`` px apart (exact shapes)."""
    return all(aoi_gap(p, layout[p][:4], q, layout[q][:4]) > min_gap
               for i, p in enumerate(AOI_NAMES) for q in AOI_NAMES[i + 1:])


def calibration_area_proportion(layout=None):
    """(x, y) for calibration_area_proportion / validation_area_proportion.

    y is the smallest multiple of 0.01 whose target rows, centred on the
    screen, reach the vertical centre of every AOI, capped (to 0.01, rounding
    down) so the rows stay CALIBRATION_EDGE_MARGIN_DEG inside the top and bottom
    screen edges, and never below the EyeLink default. Content beyond the rows
    (the top of the aid banner, the bottom of the response labels) is then within
    about a degree of a target. Without an AOI layout: the EyeLink default.
    """
    layout = AOI_LAYOUT if layout is None else layout
    if not layout:
        return CALIBRATION_AREA_X, CALIBRATION_AREA_Y_DEFAULT
    half = HEIGHT / 2.0
    reach = max(abs((y + h / 2.0) - half) for x, y, w, h, pad in layout.values())   # padding is symmetric
    need = math.ceil(round(reach / half * 100.0, 6)) / 100.0
    cap = math.floor(round((half - CALIBRATION_EDGE_MARGIN_DEG * current_px_per_deg()) / half * 100.0, 6)) / 100.0
    return CALIBRATION_AREA_X, max(CALIBRATION_AREA_Y_DEFAULT, min(need, cap))


def configure_aoi_layout(fonts):
    """Set the module AOI layout from the task fonts and the current screen geometry."""
    global AOI_LAYOUT
    layout = compute_aoi_layout(fonts)
    if not aois_separated(layout):
        raise RuntimeError("padded AOIs overlap")
    AOI_LAYOUT = layout
    return AOI_LAYOUT


def aoi_result_fields():
    """Screen geometry and padded AOI columns for the trial CSV (blank without an AOI layout)."""
    if not AOI_LAYOUT:
        return dict.fromkeys(GEOMETRY_TRIAL_FIELDS + AOI_TRIAL_FIELDS)
    out = {
        "screen_width_px": WIDTH, "screen_height_px": HEIGHT,
        "screen_width_cm": SCREEN_WIDTH_CM, "view_distance_cm": VIEW_DISTANCE_CM,
        "px_per_deg": round(current_px_per_deg(), 4), "aoi_pad_deg": AOI_PAD_DEG,
    }
    for name in AOI_NAMES:
        for part, v in zip(AOI_PARTS, AOI_LAYOUT[name]):
            out[f"aoi_{name.lower()}_{part}"] = round(float(v), 4)
    return out


def draw_aoi_outlines(screen):
    """--show-aois (development only): the padded AOIs as thin dark-grey outlines."""
    for name in AOI_NAMES:
        x, y, w, h = AOI_LAYOUT[name][:4]
        rect = pygame.Rect(int(round(x)), int(round(y)), int(round(w)), int(round(h)))
        if AOI_SHAPES[name] == "ELLIPSE":
            pygame.draw.ellipse(screen, DARK_GREY, rect, 1)
        else:
            pygame.draw.rect(screen, DARK_GREY, rect, 1)


def parse_cli_args(argv=None):
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--block",
        type=str,
        default=None,
        help="Run only a single block: CALIBRATION, or a whole condition (MANUAL, AUTOMATION1, AUTOMATION2: "
             f"all {N_PARTS} parts, with the break between them). Conditions reuse the participant's newest "
             "CALIBRATION delta.",
    )
    parser.add_argument(
        "--part",
        type=int,
        default=None,
        help=f"With --block: run only this part (1-{N_PARTS}) of the condition, e.g. to resume after a hard "
             "quit in part 2. CALIBRATION has one part.",
    )
    parser.add_argument(
        "--pilot",
        action="store_true",
        help=f"Short end-to-end session ({PILOT_CALIBRATION_N_TRIALS} calibration trials, "
             f"{N_PARTS} x {PILOT_PART_N_TRIALS} per condition); output files are tagged {PILOT_SUFFIX}.",
    )
    parser.add_argument(
        "--allow-no-vsync",
        action="store_true",
        help="DEVELOPMENT ONLY: continue if vsync cannot be verified (recorded as display_sync="
             "'unverified_override'). Never use for data collection.",
    )
    parser.add_argument("--eyetracker", choices=ET_MODES, default="eyelink",
                        help="eyelink (real tracker; stops if it cannot connect), dummy (pylink dummy mode), "
                             "simulated (no pylink: synthetic gaze, Mac pilots and tests) or none.")
    parser.add_argument("--eyelink-ip", dest="eyelink_ip", default="100.1.1.1",
                        help="EyeLink Host PC address (default 100.1.1.1).")
    parser.add_argument("--screen-width-cm", dest="screen_width_cm", type=float,
                        default=SCREEN_WIDTH_CM_DEFAULT,
                        help="Visible width of the screen image in cm (MEASURE in the lab; placeholder 53).")
    parser.add_argument("--view-distance-cm", dest="view_distance_cm", type=float,
                        default=VIEW_DISTANCE_CM_DEFAULT,
                        help="Eye-to-screen distance at the chin rest in cm (MEASURE in the lab; placeholder 60).")
    parser.add_argument("--show-aois", dest="show_aois", action="store_true", default=False,
                        help="DEVELOPMENT ONLY: outline the padded AOIs on trial frames.")
    args = parser.parse_args(argv)
    if not (args.screen_width_cm > 0 and args.view_distance_cm > 0):
        parser.error("--screen-width-cm and --view-distance-cm must be positive")

    if args.block is not None:
        args.block = args.block.upper()
        if args.block not in SESSION_BLOCK_NAMES:
            parser.error(f"--block must be one of: {', '.join(SESSION_BLOCK_NAMES)}")

    if args.part is not None:
        if args.block is None:
            parser.error("--part needs --block (the condition whose part to run)")
        n_parts = block_part_count(args.block)
        if not 1 <= args.part <= n_parts:
            parser.error(f"--part for {args.block} must be between 1 and {n_parts}")

    return args


def block_part_count(block_name) -> int:
    """Number of parts of a block in the design (CALIBRATION 1, each condition N_PARTS)."""
    for b in BLOCKS:
        if b["name"] == str(block_name).upper():
            return int(copy_block_config(b)["N_PARTS"])
    raise ValueError(f"Unknown block '{block_name}'. Available blocks: {list(SESSION_BLOCK_NAMES)}")


def select_single_block(block_name: str, participant_id: int, pilot=False, part=None):
    """
    The participant's parts of ``block_name`` (with their session positions):
    every part of the block, or only part ``part``. Raises a clear error for an
    unknown block or part.
    """
    matches = [b for b in build_blocks_for_participant(participant_id, pilot=pilot) if b["name"] == block_name]

    if not matches:
        raise ValueError(f"Unknown block '{block_name}'. Available blocks: {list(SESSION_BLOCK_NAMES)}")
    if part is not None:
        matches = [b for b in matches if b["PART"] == int(part)]
        if not matches:
            raise ValueError(f"Block '{block_name}' has no part {part} (parts 1-{block_part_count(block_name)})")

    return matches


def session_trial_offset(participant_id: int, block_name, pilot=False, part=1):
    """Number of designed session trials before part ``part`` of ``block_name`` (for global_trial)."""
    total = 0
    for block in build_blocks_for_participant(participant_id, pilot=pilot):
        if block["name"] == block_name and block["PART"] == int(part):
            return total
        total += int(block["N_TRIALS"])
    raise ValueError(f"Unknown block {block_name} part {part}")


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
    pilot = bool(getattr(args, "pilot", False))
    if args.block is not None:
        blocks_to_run = select_single_block(args.block, participant_id, pilot=pilot,
                                            part=getattr(args, "part", None))
        print("[SINGLE BLOCK MODE]", participant_id, "->",
              [f"{b['name']} part {b['PART']}/{b['N_PARTS']}" for b in blocks_to_run])
        return blocks_to_run

    blocks_to_run = build_blocks_for_participant(participant_id, pilot=pilot)
    print("[BLOCK ORDER]", participant_id, "->",
          [f"{b['name']} part {b['PART']}/{b['N_PARTS']}" for b in blocks_to_run])
    return blocks_to_run


def resolve_difficulty_mode(block_cfg):
    if block_cfg["FIXED_DELTA_ON"]:
        return "fixed_delta"
    if (not block_cfg["AUTOMATION_ON"]) and block_cfg["STAIRCASE_ON"]:
        return "staircase"
    return "fixed_props"


def resolve_fixed_delta_source(block_name, participant_id, fixed_delta_value, current_calibration, previous_calibration):
    calib_delta_mean, calib_delta_sd = current_calibration
    prev_calib_delta_mean, prev_calib_delta_sd, prev_calib_delta_path = previous_calibration

    if calib_delta_mean is not None and calib_delta_sd is not None:
        print(
            f"[{block_name}] Using CALIBRATION delta from current run "
            f"(mean={calib_delta_mean}, sd={calib_delta_sd})"
        )
        return calib_delta_mean, calib_delta_sd

    if prev_calib_delta_mean is not None and prev_calib_delta_sd is not None:
        print(
            f"[{block_name}] Using most recent prior CALIBRATION delta for participant "
            f"{participant_id} from {prev_calib_delta_path} "
            f"(mean={prev_calib_delta_mean}, sd={prev_calib_delta_sd})"
        )
        return prev_calib_delta_mean, prev_calib_delta_sd

    print(
        f"[{block_name}] No CALIBRATION delta found for participant {participant_id}; "
        f"falling back to FIXED_DELTA_VALUE={fixed_delta_value}, sd=0.0"
    )
    return fixed_delta_value, 0.0


def prepare_block_state(block_cfg, participant_id, current_calibration, previous_calibration):
    difficulty_mode = resolve_difficulty_mode(block_cfg)
    transparency = block_cfg.get("AID_TRANSPARENCY", "none")
    if transparency not in AID_TRANSPARENCY_LEVELS:
        raise ValueError(
            f"Unsupported AID_TRANSPARENCY '{transparency}' for block '{block_cfg['name']}'. "
            f"Valid values: {sorted(AID_TRANSPARENCY_LEVELS)}"
        )
    fixed_delta_mean = None
    fixed_delta_sd = None

    if difficulty_mode == "fixed_delta":
        fixed_delta_mean, fixed_delta_sd = resolve_fixed_delta_source(
            block_name=block_cfg["name"],
            participant_id=participant_id,
            fixed_delta_value=block_cfg["FIXED_DELTA_VALUE"],
            current_calibration=current_calibration,
            previous_calibration=previous_calibration,
        )

    trial_plan = build_block_schedule(
        block_cfg["N_TRIALS"],
        automation_on=bool(block_cfg["AUTOMATION_ON"]),
        aid_acc=block_cfg["AID_ACCURACY"],
    )

    if difficulty_mode == "fixed_props":
        # Proportions drawn on the scheduled side of 0.5.
        vblack_props = []
        for item in trial_plan:
            level = random.choice(VBLACK_PROPORTION_LEVELS)
            on_black_side = level > 0.5
            vblack_props.append(level if on_black_side == (item["stimulus"] == "BLACK") else 1.0 - level)
    else:
        vblack_props = None

    delta_step_up = DELTA_STEP_DOWN * (block_cfg["TARGET_ACC"] / (1.0 - block_cfg["TARGET_ACC"]))

    return {
        "difficulty_mode": difficulty_mode,
        "fixed_delta_mean": fixed_delta_mean,
        "fixed_delta_sd": fixed_delta_sd,
        "aid_transparency": transparency,
        "trial_plan": trial_plan,
        "vblack_props": vblack_props,
        "delta_mean": DELTA_INIT,
        "deltas_realised": [],
        "delta_step_up_setting": delta_step_up,
        "burnin_trials": block_cfg.get("BURNIN_TRIALS", BURNIN_TRIALS),
        "summary_last_n": block_cfg.get("CALIB_SUMMARY_LAST_N", CALIB_SUMMARY_LAST_N),
    }


def show_block_intro(screen, clock, fonts, block_cfg, key_black_name, key_white_name):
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

    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        [block_title(block_cfg["name"], block_cfg=block_cfg), "Press any key to begin"],
        fonts["body"],
        TEXT_COLOR,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )
    pygame.display.flip()
    wait_for_keypress(clock, min_show_ms=250)
    # The fixation cross is shown inside each recorded trial (run_single_trial),
    # after the block's eye-tracker set-up (et_start_block).


def draw_break_state(screen, font_title, font_body, title=BREAK_TITLE, body=BREAK_BODY):
    """BREAK between the parts of a condition: title and body centred on the task grey,
    laid out as the other between-block screens (run_questionnaire_intro_screen)."""
    screen.fill(BG_INSTRUCTIONS)
    content_width = WIDTH - S(240)
    content_x = S(120)
    line_spacing = S(10)
    blank_spacing = S(24)
    block_gap = S(30)
    body_items = layout_rich_text_blocks(body, font_body, max_width=content_width)
    body_height = measure_rich_block_height(body_items, font_body, line_spacing=line_spacing,
                                            blank_spacing=blank_spacing)
    title_height = font_title.get_height()
    start_y = HEIGHT // 2 - (title_height + block_gap + body_height) // 2
    title_img = font_title.render(title, True, TEXT_COLOR)
    screen.blit(title_img, (WIDTH // 2 - title_img.get_width() // 2, start_y))
    draw_rich_text_centered(
        surface=screen,
        text=body,
        font=font_body,
        base_color=TEXT_COLOR,
        rect=(content_x, start_y + title_height + block_gap, content_width, body_height),
        line_spacing=line_spacing,
        blank_spacing=blank_spacing,
        vert_center=False,
    )


def show_break_screen(screen, clock, fonts, min_show_ms=250):
    """Between part 1 and part 2 of a condition (participant screen; any key continues)."""
    draw_break_state(screen, fonts["title"], fonts["body"])
    pygame.display.flip()
    wait_for_keypress(clock, min_show_ms=min_show_ms)


def planned_trial(block_state, trial_index):
    """The scheduled sample class / aid correctness for this trial (None without a schedule)."""
    plan = block_state.get("trial_plan")
    if not plan:
        return None
    return plan[trial_index]


def pick_trial_vblack_prop(block_state, trial_index):
    difficulty_mode = block_state["difficulty_mode"]
    if difficulty_mode == "fixed_props":
        return block_state["vblack_props"][trial_index], None

    item = planned_trial(block_state, trial_index)
    planned_class = None if item is None else item["stimulus"]

    if difficulty_mode == "fixed_delta":
        delta_realised = sample_delta_from_mean(
            block_state["fixed_delta_mean"],
            block_state["fixed_delta_sd"],
        )
        return pick_vblack_prop_from_delta(delta_realised, planned_class), delta_realised

    delta_realised = sample_delta_from_mean(block_state["delta_mean"], DELTA_SD)
    block_state["deltas_realised"].append(delta_realised)
    return pick_vblack_prop_from_delta(delta_realised, planned_class), delta_realised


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
            transparency_level=aid_payload["transparency_level"],
            evidence_black_pct=aid_payload["evidence_black_pct"],
            evidence_white_pct=aid_payload["evidence_white_pct"],
            dish_top_limit=center[1] - DISH_RADIUS,
        )
    elif aid_payload["mode"] == "masked":
        draw_aid_recommendation_top_center(
            screen,
            fonts["aid_label"],
            fonts["aid"],
            rec_label="#####",
            show_value=True,
            transparency_level="none",
            dish_top_limit=center[1] - DISH_RADIUS,
        )

    if SHOW_AOIS and AOI_LAYOUT:
        draw_aoi_outlines(screen)


def maybe_run_advanced_aid_phase(screen, clock, aid_payload, ui_payload, aid_onset_ms, now):
    if aid_onset_ms >= 0:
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
            transparency_level=aid_payload["transparency_level"],
            evidence_black_pct=aid_payload["evidence_black_pct"],
            evidence_white_pct=aid_payload["evidence_white_pct"],
        )

        pygame.display.flip()
        if pre_aid_onset_perf is None:
            pre_aid_onset_perf = now()

    return True, pre_aid_onset_perf


def update_staircase_state(block_state, is_correct, trial_in_block, target_acc):
    if block_state["difficulty_mode"] != "staircase":
        return None, None

    step_down_now = burnin_step_down(
        trial_in_block_1based=trial_in_block,
        step_start=DELTA_STEP_DOWN,
        step_min=DELTA_STEP_DOWN_MIN,
        burnin_trials=block_state.get("burnin_trials", BURNIN_TRIALS),
    )
    step_up_now = step_down_now * (target_acc / (1.0 - target_acc))

    if is_correct:
        block_state["delta_mean"] = max(DELTA_MIN, block_state["delta_mean"] - step_down_now)
    else:
        block_state["delta_mean"] = min(DELTA_MAX, block_state["delta_mean"] + step_up_now)

    return step_down_now, step_up_now


LUMINANCE_FIELDS = ("stim_mean_lum", "stim_lum_diff_pct", "screen_lum_diff_pct", "lum_ref_5050",
                    "brightness_disc_grey")


def build_trial_row(participant_id, run_timestamp, keymap, block_name, block_idx, trial_number,
                    global_trial_index, block_cfg, block_state, trial_data, feedback_msg,
                    delta_realised, step_down_now, step_up_now):
    difficulty_mode = block_state["difficulty_mode"]
    rt_s = trial_data["rt_s"]
    response = trial_data["response"]

    return {
        "participant_id": participant_id,
        "run_timestamp": run_timestamp,
        "key_black": keymap["key_black_name"],
        "key_white": keymap["key_white_name"],
        "keymap_flip": keymap["flip"],
        "pilot": int(bool(block_cfg.get("PILOT", False))),
        "counterbalance_row": block_cfg.get("COUNTERBALANCE_ROW"),
        "condition_order_idx": block_cfg.get("CONDITION_ORDER_IDX"),
        "block_order": block_cfg.get("BLOCK_ORDER"),
        "block": block_name,
        "block_idx": block_idx,                       # position of the block in the session
        "part": int(block_cfg.get("PART", 1)),         # 1..N_PARTS within the condition (CALIBRATION: 1)
        "trial": trial_number,                        # within the part
        "block_trial_idx": int(block_cfg.get("PART_TRIAL_OFFSET", 0)) + trial_number,   # within the block (all parts)
        "global_trial": global_trial_index,
        "trial_deadline_s": None if TRIAL_DEADLINE_MS is None else TRIAL_DEADLINE_MS / 1000.0,
        "difficulty_mode": difficulty_mode,
        "delta_fixed_mean": block_state["fixed_delta_mean"] if difficulty_mode == "fixed_delta" else None,
        "delta_fixed_sd": block_state["fixed_delta_sd"] if difficulty_mode == "fixed_delta" else None,
        "delta_stair_realised": delta_realised if difficulty_mode == "staircase" else None,
        "delta_stair_mean": block_state["delta_mean"] if difficulty_mode == "staircase" else None,
        "delta_step_down_used": step_down_now if difficulty_mode == "staircase" else None,
        "delta_step_up_used": step_up_now if difficulty_mode == "staircase" else None,
        "vblack_prop": trial_data["vblack_prop"],
        "n_vblack": trial_data["n_vblack"],
        "n_vwhite": trial_data["n_vwhite"],
        "auto_on": 1 if block_cfg["AUTOMATION_ON"] else 0,
        "aid_accuracy_setting": block_cfg["AID_ACCURACY"] if block_cfg["AUTOMATION_ON"] else None,
        "aid_transparency_level": block_state["aid_transparency"] if block_cfg["AUTOMATION_ON"] else None,
        "stimulus": trial_data["stimulus"],
        "aid_label": trial_data["aid_label"],
        "aid_correct": trial_data["aid_correct"],
        "aid_onset_ms": AID_ONSET_MS,
        "aid_onset_ms_rel": trial_data["aid_onset_ms_rel"],
        "response": response,
        # Timeouts count as incorrect (rt_s is NA for them).
        "correct": response == trial_data["stimulus"],
        "feedback": feedback_msg if block_cfg["TRIAL_FEEDBACK_ON"] else None,
        "rt_s": rt_s,
        "rt_ms": 1000.0 * rt_s if rt_s is not None else None,
        **{field: trial_data[field] for field in AUDIT_FIELDS},
        **display_trial_fields(),
        "n_late_flips": trial_data["n_late_flips"],
        "max_flip_interval_s": trial_data["max_flip_interval_s"],
        "n_motion_steps": trial_data["n_motion_steps"],
        **{field: trial_data.get(field) for field in LUMINANCE_FIELDS},
        "fixation_onset_s": trial_data.get("fixation_onset_s"),
        "feedback_onset_s": trial_data.get("feedback_onset_s"),
        # eye tracking (python/eyetracker.py) and the padded AOIs (px)
        **{field: trial_data.get(field) for field in ET_TRIAL_FIELDS},
        **{field: trial_data.get(field) for field in GEOMETRY_TRIAL_FIELDS + AOI_TRIAL_FIELDS},
    }


def maybe_show_feedback(screen, clock, fonts, response, correct, feedback_on, on_onset=None):
    """Self-paced feedback screen; ``on_onset()`` is called right after its first flip."""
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
        prompt_color=TEXT_COLOR,
        min_show_ms=250,
        on_first_flip=on_onset,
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
                  trials_left, trial_number, timing, responses, tracker=None, trialid=""):
    """
    Prepare and present the stimulus while native input records independently.
    The tracker's response window runs from the onset timestamp to the response
    or deadline: STIM_ONSET is the only message sent in it, and no blocking
    tracker call may happen there (BaseTracker raises).
    """
    tracker = tracker if tracker is not None else NullTracker(clock_fn=timing.now)
    vblack_prop, delta_realised = pick_trial_vblack_prop(block_state, trial_number - 1)
    dots, n_vblack, n_vwhite = make_trial_dots(N_DOTS, vblack_prop, center, DISH_RADIUS)
    stimulus = "BLACK" if n_vblack > n_vwhite else "WHITE"
    # Luminance of this sample as drawn at onset (before onset: preparation time only).
    lum_fields = stimulus_luminance_fields(dots, center)

    item = planned_trial(block_state, trial_number - 1)
    if item is not None and item["stimulus"] != stimulus:
        raise RuntimeError(f"Trial {trial_number}: sample class {stimulus} differs from the schedule.")
    if block_cfg["AUTOMATION_ON"]:
        aid_label, aid_correct = make_aid_recommendation(
            stimulus,
            aid_correct=None if item is None else item["aid_correct"],
            accuracy=block_cfg["AID_ACCURACY"],
        )
    else:
        aid_label, aid_correct = None, None

    evidence_black_pct = (n_vblack / N_DOTS) * 100.0
    evidence_white_pct = (n_vwhite / N_DOTS) * 100.0

    ui_payload = {
        "fonts": fonts,
        "key_names": {"black": keymap["key_black_name"], "white": keymap["key_white_name"]},
        "trials_left": trials_left,
        "n_trials": block_cfg["N_TRIALS"],
    }
    aid_render_payload = {
        "label": aid_label,
        "visible": False,
        "transparency_level": block_state["aid_transparency"],
        "evidence_black_pct": evidence_black_pct,
        "evidence_white_pct": evidence_white_pct,
    }

    aid_visible = False
    aid_onset_s = None
    if block_cfg["AUTOMATION_ON"]:
        aid_visible, aid_onset_s = maybe_run_advanced_aid_phase(
            screen,
            clock,
            aid_render_payload,
            ui_payload,
            AID_ONSET_MS,
            timing.now,
        )

    if block_cfg["AUTOMATION_ON"] and AID_ONSET_MS == 0:
        aid_visible = True
    aid_mode = "automation" if block_cfg["AUTOMATION_ON"] else (
        "masked" if block_cfg.get("SHOW_AID_MASKED", False) else "none"
    )
    aid_render_payload.update(mode=aid_mode, visible=aid_visible)

    def handle_control_events():
        # Pygame owns interface controls; only native timestamps select D/J.
        for ev in pygame.event.get():
            if ev.type == pygame.KEYDOWN and is_hard_quit_event(ev):
                quit_clean()

    def draw_frame(ms_left):
        draw_trial_frame(
            screen, dot_layer, dots, center, aid_render_payload, ui_payload,
            ms_left=ms_left,
        )
        pygame.display.flip()
        return timing.now()

    handle_control_events()
    update_dots(dots, center, DISH_RADIUS)       # motion step 0 (the onset frame)
    # With vsync the flip returns at the vertical blank, so this is the frame's
    # refresh time (plus constant, unmeasured display latency).
    onset_s = draw_frame(TRIAL_DEADLINE_MS)
    duration_s = None if TRIAL_DEADLINE_MS is None else TRIAL_DEADLINE_MS / 1000.0
    responses.mark_onset(onset_s, duration_s)
    frame_period_s = display_timing.nominal_period_s(DISPLAY_INFO, FPS)
    flips = display_timing.FlipStats(frame_period_s)
    flips.record(onset_s)
    motion_steps = 1
    if aid_visible and aid_onset_s is None:
        aid_onset_s = onset_s  # Simultaneous advice shares the stimulus flip.

    # ---- response window: the onset timestamp exists; non-blocking messages only ----
    tracker.begin_response_window(responses.onset_s)
    try:
        tracker.message(f"STIM_ONSET {trialid}".strip(), timing.now() - responses.onset_s)
        # Do not flush after onset: valid post-onset keys may already be queued.
        while responses.response is None:
            handle_control_events()
            fence_s = timing.now()
            responses.consume(timing.drain())
            responses.expire(fence_s)  # Drain before expiring, even on a late frame.
            if responses.response is not None:
                break

            # Paces frames only without vsync; native keyboard acquisition is asynchronous.
            clock.tick(FRAME_RATE_CAP)
            elapsed_s = timing.now() - onset_s
            elapsed_ms = elapsed_s * 1000.0
            if block_cfg["AUTOMATION_ON"] and AID_ONSET_MS > 0:
                aid_render_payload["visible"] = elapsed_ms >= AID_ONSET_MS
            ms_left = None if TRIAL_DEADLINE_MS is None else max(0.0, TRIAL_DEADLINE_MS - elapsed_ms)
            # This frame appears at the next vblank, about one period from now.
            steps = motion_steps_due(elapsed_s + frame_period_s, motion_steps)
            for _ in range(steps):
                update_dots(dots, center, DISH_RADIUS)
            motion_steps += steps
            flip_s = draw_frame(ms_left)
            flips.record(flip_s)
            if aid_render_payload["visible"] and aid_onset_s is None:
                aid_onset_s = flip_s
    finally:
        window_stats = tracker.end_response_window()

    return {
        "vblack_prop": vblack_prop,
        "n_vblack": n_vblack,
        "n_vwhite": n_vwhite,
        "stimulus": stimulus,
        "aid_label": aid_label,
        "aid_correct": aid_correct,
        "aid_onset_ms_rel": None if aid_onset_s is None else (aid_onset_s - onset_s) * 1000.0,
        "n_motion_steps": motion_steps,
        "response_key": "" if responses.response_event is None else str(responses.response_event.key),
        **window_stats,
        **lum_fields,
        **flips.summary(),
        **responses.result(),
    }, delta_realised


def block_condition_label(block_name):
    """CALIBRATION / MANUAL / HIGH (95% aid) / LOW (65% aid), as sent in !V TRIAL_VAR condition."""
    name = str(block_name).upper()
    acc = AID_ACCURACY_BY_BLOCK.get(name)
    if acc is None:
        return name
    return "HIGH" if acc == AID_ACCURACY_HIGH else "LOW"


def trial_outcome(response, correct):
    return "too_slow" if response == "TIMEOUT" else ("correct" if correct else "incorrect")


def et_trial_vars(block_cfg, et_context, trial_data, outcome, aoi_fields, keymap=None):
    """!V TRIAL_VAR name/value pairs for Data Viewer (and the simulated tracker)."""
    aided = bool(block_cfg["AUTOMATION_ON"])
    rt_s = trial_data.get("rt_s")
    lum = trial_data.get("stim_lum_diff_pct")
    return [
        ("block", et_context.get("block", block_cfg["name"])),
        ("block_idx", et_context.get("block_idx", block_cfg.get("block_idx", ""))),
        ("part", et_context.get("part", block_cfg.get("PART", 1))),
        ("trial", et_context.get("trial_idx", "")),
        ("block_trial", et_context.get("block_trial_idx", "")),
        ("condition", et_context.get("condition", block_condition_label(block_cfg["name"]))),
        ("reliability", block_cfg["AID_ACCURACY"] if aided else "NA"),
        ("stimulus", trial_data["stimulus"]),
        ("vblack_prop", round(float(trial_data["vblack_prop"]), 6)),
        ("aid_label", trial_data["aid_label"] if aided else "NONE"),
        ("aid_correct", int(bool(trial_data["aid_correct"])) if aided else "NA"),
        ("response", trial_data["response"]),
        ("response_key", {"BLACK": (keymap or {}).get("key_black_name"),
                          "WHITE": (keymap or {}).get("key_white_name")}.get(trial_data["response"]) or "NA"),
        # key mapping: the BLACK label is the D (left) column, or J (right) when the keys are flipped
        ("key_black", (keymap or {}).get("key_black_name") or "NA"),
        ("rt_ms", "NA" if rt_s is None else f"{rt_s * 1000.0:.3f}"),
        ("outcome", outcome),
        ("stim_lum_diff_pct", "NA" if lum is None else lum),
        # Exact padded AOIs (px), as in the CSV (IAREA coordinates are whole pixels).
        *[(f"aoi_{name.lower()}_{part}", "" if aoi_fields.get(f"aoi_{name.lower()}_{part}") is None
           else aoi_fields[f"aoi_{name.lower()}_{part}"])
          for name in AOI_NAMES for part in ("x", "y", "w", "h")],
    ]


def run_single_trial(screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
                     trials_left, trial_number, global_trial_index, run_timestamp, timing,
                     tracker=None, et_context=None):
    """
    One trial: fixation, sample, response, feedback, staircase update.

    Eye tracking (tracker; NullTracker when None): TRIALID and start_recording
    (100 ms pre-roll) before the fixation cross, FIXATION_ONSET, STIM_ONSET at
    the onset flip (the only message inside the response window, sent after the
    onset timestamp exists), RESPONSE / TIMEOUT (offset from the key timestamp /
    deadline), FEEDBACK_ONSET and FEEDBACK_END around the self-paced feedback
    screen, then the !V IAREA areas and !V TRIAL_VARs, TRIAL_RESULT and
    stop_recording (100 ms post-roll). No blocking tracker call happens between
    the onset timestamp and the response or deadline.
    """
    tracker = tracker if tracker is not None else NullTracker(clock_fn=timing.now)
    et_context = dict(et_context or {})
    trialid = str(et_context.get("trialid") or part_trialid(block_cfg.get("block_idx", 0), block_cfg.get("PART", 1),
                                                           trial_number))
    aoi_fields = aoi_result_fields()

    # ---- eye tracker: trial start (blocking calls are allowed here) ----
    tracker.message(f"TRIALID {trialid}")
    tracker.start_recording()
    clock_pair = tracker.clock_pair()

    # ---- fixation cross (recorded: pupil baseline) ----
    fix = fixation_cross_screen(screen, clock, FIXATION_DURATION_MS, clock_fn=timing.now)
    fix_onset = fix.get("onset_s") if isinstance(fix, dict) else None
    tracker.message("FIXATION_ONSET", None if fix_onset is None else timing.now() - fix_onset)

    # Acquisition starts before preparation and stops before feedback/waits.
    with timing.trial(keymap) as responses:
        trial_data, delta_realised = present_trial(
            screen, clock, dot_layer, center, fonts, keymap, block_cfg, block_state,
            trials_left, trial_number, timing, responses, tracker=tracker, trialid=trialid,
        )
    response = trial_data["response"]
    stimulus = trial_data["stimulus"]
    onset_s = trial_data["stimulus_onset_s"]
    if response == "TIMEOUT":
        deadline_s = (TRIAL_DEADLINE_MS or 0) / 1000.0
        tracker.message("TIMEOUT", max(0.0, timing.now() - (onset_s + deadline_s)))
    else:
        tracker.message(f"RESPONSE {response} {trial_data['response_key']}",
                        timing.now() - trial_data["response_timestamp_s"])
    correct = response == stimulus
    trial_data["correct"] = correct

    feedback_onsets = []
    feedback_msg = maybe_show_feedback(screen, clock, fonts, response, correct, block_cfg["TRIAL_FEEDBACK_ON"],
                                       on_onset=lambda: feedback_onsets.append(timing.now()))
    if block_cfg["TRIAL_FEEDBACK_ON"]:
        tracker.message("FEEDBACK_ONSET", timing.now() - feedback_onsets[0] if feedback_onsets else None)
        tracker.message("FEEDBACK_END")

    # ---- eye tracker: AOIs and trial variables (after feedback, so they never
    # delay it), then the trial result and stop_recording (blocking, post-roll) ----
    outcome = trial_outcome(response, correct)
    if AOI_LAYOUT:
        for i, name in enumerate(AOI_NAMES, 1):
            x, y, w, h = AOI_LAYOUT[name][:4]
            tracker.message(f"!V IAREA {AOI_SHAPES[name]} {i} {int(round(x))} {int(round(y))} "
                            f"{int(round(x + w))} {int(round(y + h))} {name}", timing.now() - onset_s)
    for name, value in et_trial_vars(block_cfg, et_context, trial_data, outcome, aoi_fields, keymap):
        tracker.trial_var(name, value)
    tracker.message(f"TRIAL_RESULT {({'correct': 1, 'incorrect': 0}).get(outcome, -1)}")
    tracker.stop_recording()

    et_onset = ""
    if clock_pair.get("et_clock_tracker_ms", "") != "":
        et_onset = clock_pair["et_clock_tracker_ms"] + (onset_s - clock_pair["et_clock_getsecs_s"]) * 1000.0
    trial_data.update(
        fixation_onset_s=fix_onset,
        feedback_onset_s=feedback_onsets[0] if feedback_onsets else None,
        et_mode=tracker.mode,
        edf_file=tracker.edf_file_for_rows(),
        et_trialid=trialid if tracker.mode != "none" else "",
        et_onset_tracker_ms=et_onset,
        **clock_pair,
        **aoi_fields,
    )

    step_down_now, step_up_now = update_staircase_state(
        block_state,
        correct,
        trial_number,
        block_cfg["TARGET_ACC"],
    )

    row = build_trial_row(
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
        delta_realised=delta_realised,
        step_down_now=step_down_now,
        step_up_now=step_up_now,
    )

    return row


def write_delta_summary(output_dir, participant_id, run_timestamp, block_name, block_idx, deltas_realised,
                        delta_mean, delta_step_up, burnin_trials=None, summary_last_n="default"):
    delta_out_path = os.path.join(
        output_dir,
        f"delta_p{participant_id:03d}_{run_timestamp}_b{block_idx:02d}_{block_name}.csv"
    )

    burnin_trials = BURNIN_TRIALS if burnin_trials is None else burnin_trials
    summary_last_n = CALIB_SUMMARY_LAST_N if summary_last_n == "default" else summary_last_n
    burn = int(burnin_trials) if burnin_trials is not None else 0
    deltas_post_burnin = deltas_realised[burn:] if burn > 0 else deltas_realised[:]

    if summary_last_n is None:
        deltas_summary = deltas_post_burnin
        summary_last_n_used = None
    else:
        n_last = max(1, int(summary_last_n))
        deltas_summary = deltas_post_burnin[-n_last:]
        summary_last_n_used = n_last

    if deltas_summary:
        mean_delta = sum(deltas_summary) / len(deltas_summary)
        if len(deltas_summary) > 1:
            var = sum((x - mean_delta) ** 2 for x in deltas_summary) / (len(deltas_summary) - 1)
            sd_delta = math.sqrt(var)
        else:
            sd_delta = 0.0
    else:
        mean_delta, sd_delta = None, None

    row = {
        "participant_id": participant_id,
        "run_timestamp": run_timestamp,
        "block": block_name,
        "block_idx": block_idx,
        "n_trials_total": len(deltas_realised),
        "burnin_trials_excluded": burn,
        "n_trials_post_burnin": len(deltas_post_burnin),
        "summary_last_n_setting": summary_last_n_used,
        "n_trials_summarised": len(deltas_summary),
        "delta_init": DELTA_INIT,
        "delta_sd_setting": DELTA_SD,
        "delta_step_down": DELTA_STEP_DOWN,
        "delta_step_up": delta_step_up,
        "delta_min": DELTA_MIN,
        "delta_max": DELTA_MAX,
        "delta_block_mean": mean_delta,
        "delta_block_sd": sd_delta,
        "delta_mean_final": delta_mean,
    }

    with open(delta_out_path, "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=row.keys())
        writer.writeheader()
        writer.writerow(row)

    print(
        f"[{block_name}] Staircase delta summary saved to: {delta_out_path} "
        f"(post-burnin n={len(deltas_post_burnin)}, summarised n={len(deltas_summary)})"
    )

    return mean_delta, sd_delta, delta_out_path


def show_block_complete_screen(screen, clock, font_body, block_name):
    end_lines = [
        f"{block_title(block_name)} COMPLETE",
        "Press any key to continue",
    ]

    screen.fill(BG_INSTRUCTIONS)
    draw_center_lines(
        screen,
        end_lines,
        font_body,
        TEXT_COLOR,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )
    pygame.display.flip()
    wait_for_keypress(clock, min_show_ms=250)


def run_post_block_measures(screen, clock, fonts, participant_id, run_timestamp, block_cfg, output_dir,
                            all_postblock_slider_rows, all_questionnaire_rows):
    block_name = block_cfg["name"]
    block_idx = block_cfg["block_idx"]

    if ENABLE_POSTBLOCK_SLIDERS and block_name in ("CALIBRATION", "MANUAL", "AUTOMATION1", "AUTOMATION2"):
        slider_rows = run_postblock_slider_questions(
            screen=screen,
            clock=clock,
            font_title=fonts["title"],
            font_body=fonts["body"],
            participant_id=participant_id,
            run_ts=run_timestamp,
            block_name=block_name,
            block_idx=block_idx,
            output_dir=output_dir,
        )
        if isinstance(slider_rows, dict) and slider_rows.get("quit"):
            quit_clean()
        if slider_rows:
            all_postblock_slider_rows.extend(slider_rows)

    if block_name in ("AUTOMATION1", "AUTOMATION2") and ENABLE_POSTBLOCK_QUESTIONS:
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
            block_name=block_name,
            block_idx=block_idx,
            run_timestamp=run_timestamp,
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
    score_blocks = {"MANUAL", "AUTOMATION1", "AUTOMATION2"}
    scored_trials = [row for row in all_results if row["block"] in score_blocks]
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
    pygame.key.set_repeat()  # Held/repeated downs are also filtered natively.
    try:
        with PsychtoolboxKeyboard() as timing:
            run_experiment(args, timing)
    except TimingError as exc:
        print(f"[TIMING ERROR] {exc}", file=sys.stderr)
        raise SystemExit(1) from exc
    except display_timing.DisplayTimingError as exc:
        print(f"[DISPLAY TIMING ERROR] {exc}", file=sys.stderr)
        raise SystemExit(1) from exc
    except EyeTrackerError as exc:
        print(f"[EYE TRACKER ERROR] {exc}", file=sys.stderr)
        raise SystemExit(1) from exc
    finally:
        pygame.quit()


def et_geometry():
    return {"screen_width_cm": SCREEN_WIDTH_CM, "view_distance_cm": VIEW_DISTANCE_CM,
            "px_per_deg": round(current_px_per_deg(), 4), "fixation_xy": dish_center(),
            "calibration_area_proportion": calibration_area_proportion()}


def et_block_paths(output_dir, participant_id, run_timestamp, block_idx, block_name, tag=""):
    """results_pNNN_<ts>_bNN_<BLOCK>[_P<part>].edf: one EDF per part of a block."""
    stem = f"results_p{participant_id:03d}_{run_timestamp}_b{block_idx:02d}_{block_name}{tag}"
    return os.path.join(output_dir, stem + ".edf")


def eyetracking_csv_path(output_dir, participant_id, run_timestamp):
    return os.path.join(output_dir, f"results_p{participant_id:03d}_{run_timestamp}_EYETRACKING.csv")


# Lines kept short enough to sit inside the brightness disc.
ET_OPERATOR_LINES = (
    "Eye tracker check",
    "",
    "Experimenter: press C to recalibrate,",
    "or ENTER to continue to the drift check.",
)


def run_et_operator_screen(screen, clock, font, block_name):
    """Before blocks 2+: the experimenter recalibrates (C) or goes on to the drift check (Enter / Space)."""
    lines = list(ET_OPERATOR_LINES)
    while True:
        clock.tick(FPS)
        for event in pygame.event.get():
            if event.type == pygame.KEYDOWN:
                if is_hard_quit_event(event):
                    quit_clean()
                if event.key == pygame.K_c:
                    return "recalibrate"
                if event.key in (pygame.K_RETURN, pygame.K_KP_ENTER, pygame.K_SPACE):
                    return "continue"
        draw_et_operator_state(screen, font, lines)
        pygame.display.flip()


# Before the launch's first camera set-up (the participant moves to the chin rest
# here). Agreed wording, one line each, as in the ATC eye-tracking task.
ET_EXPERIMENTER_LINES = (
    "Eye tracking",
    "",
    "Please let the experimenter know you are ready to move to the chin rest.",
    "",
    "Experimenter: press ENTER to start the camera set-up.",
)


def run_et_experimenter_screen(screen, clock, font):
    """Wait for the experimenter before the launch's first camera set-up.

    Only Enter (main or keypad) continues, so a participant still tapping the
    response keys cannot skip it (stricter than run_et_operator_screen on
    purpose). Keys pressed before the screen appeared are dropped; the hard quit
    works throughout.
    """
    def pressed_keys():
        keys = []
        for event in pygame.event.get():
            if event.type == pygame.KEYDOWN:
                if is_hard_quit_event(event):
                    quit_clean()
                keys.append(event.key)
        return keys

    draw_et_experimenter_state(screen, font)
    pygame.display.flip()
    pressed_keys()                                    # drop what was queued before the screen was showing
    while True:
        clock.tick(FPS)
        if any(key in (pygame.K_RETURN, pygame.K_KP_ENTER) for key in pressed_keys()):
            return
        draw_et_experimenter_state(screen, font)
        pygame.display.flip()


def draw_et_experimenter_state(screen, font):
    """Plain, like the BREAK screen: no brightness disc, as the camera set-up follows straight after."""
    screen.fill(BG_INSTRUCTIONS)
    gap = int(font.get_linesize() * 1.5)
    y0 = HEIGHT // 2 - gap * len(ET_EXPERIMENTER_LINES) // 2
    for i, line in enumerate(ET_EXPERIMENTER_LINES):
        if line:
            draw_text(screen, font, line, TEXT_COLOR, (WIDTH // 2, y0 + i * gap))


def draw_et_operator_state(screen, font, lines):
    screen.fill(BG)
    draw_brightness_disc(screen)
    gap = int(font.get_linesize() * 1.5)
    y0 = dish_center()[1] - gap * len(lines) // 2
    for i, line in enumerate(lines):
        if line:
            draw_text(screen, font, line, TEXT_COLOR, (WIDTH // 2, y0 + i * gap))


def et_start_block(tracker, et_state, screen, clock, fonts, participant_id, run_timestamp, block_idx,
                   block_name, output_dir, part=1, n_parts=1):
    """Per-part EDF, (re)calibration and drift check at the dish centre, before the part's first trial.

    The first tracked part of a launch (part 1 of the first condition in a full
    session) waits for the experimenter (run_et_experimenter_screen) before its
    EDF is opened, so a hard quit there leaves no empty EDF, then runs the camera
    set-up, calibration and validation; every later part gets the operator
    screen (C = recalibrate). Then the drift check.
    """
    info = {"calibration_done": 0}
    if tracker.mode == "none":
        return info
    if not et_state["calibrated"]:
        run_et_experimenter_screen(screen, clock, fonts["body"])
    # Host PC name: letter = the n-th EDF of this launch (A, B, ...; unique per part) + 7 chars of the launch time.
    et_state["n_edfs"] = int(et_state.get("n_edfs", 0)) + 1
    host = edf_host_name(et_state["n_edfs"], run_ts)
    local = et_block_paths(output_dir, participant_id, run_timestamp, block_idx, block_name,
                           tag=f"_P{int(part)}" if int(n_parts) > 1 else "")
    preamble = (f"virus eye tracking participant {participant_id} block {block_name} part {part} "
                f"run {run_timestamp}")
    tracker.open_block_file(host, local, preamble=preamble)
    if not et_state["calibrated"]:
        info.update(tracker.calibrate())              # first tracked part: camera setup + calibration + validation
        et_state["calibrated"] = True
    elif run_et_operator_screen(screen, clock, fonts["body"], block_name) == "recalibrate":
        info.update(tracker.calibrate())
    info.update(tracker.drift_check(*dish_center()))
    avg, mx = info.get("validation_avg_err_deg", ""), info.get("validation_max_err_deg", "")
    if avg != "":
        ok = info.get("validation_meets_recommendation", "") == "1"
        print(f"[EYETRACKER] validation avg {avg} deg, max {mx} deg "
              f"({'meets' if ok else 'DOES NOT meet'} the recommended avg < {RECOMMENDED_AVG_ERR_DEG} / "
              f"max < {RECOMMENDED_MAX_ERR_DEG} deg)")
    tracker.message(f"BLOCK_START {block_name} {block_idx} PART {part}")
    return info


def et_end_block(tracker, et_state, participant_id, run_timestamp, pilot, block_idx, block_name, started,
                 output_dir, part=1):
    """BLOCK_END, close and transfer the part's EDF, and rewrite the launch's EYETRACKING csv."""
    tracker.message(f"BLOCK_END {block_name} {block_idx} PART {part}")
    transfer = tracker.close_and_transfer()
    row = dict.fromkeys(ET_BLOCK_FIELDS, "")
    row.update(tracker.session_fields())
    row.update({k: v for k, v in started.items() if k in row})
    row.update(
        participant_id=participant_id, run_timestamp=run_timestamp, pilot=int(bool(pilot)),
        block=block_name, block_idx=int(block_idx), part=int(part), edf_host_name=tracker.edf_host_name,
        edf_local_path=transfer.get("edf_local_path", ""),
        edf_transfer_status=transfer.get("edf_transfer_status", ""),
        edf_bytes=transfer.get("edf_bytes", ""), n_trials_recorded=tracker.n_trials_recorded,
        blocking_calls_in_window=len(tracker.window_violations),
        logged_utc=datetime.now(timezone.utc).isoformat(timespec="seconds"),
    )
    et_state["rows"].append(row)
    os.makedirs(output_dir, exist_ok=True)
    path = eyetracking_csv_path(output_dir, participant_id, run_timestamp)
    with open(path, "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(ET_BLOCK_FIELDS))
        writer.writeheader()
        writer.writerows(et_state["rows"])
    print(f"[EYETRACKER] {block_name}: {row['edf_transfer_status']} {row['edf_local_path']}")
    return row


def configure_geometry_from_args(args):
    global SCREEN_WIDTH_CM, VIEW_DISTANCE_CM, SHOW_AOIS
    SCREEN_WIDTH_CM = float(getattr(args, "screen_width_cm", SCREEN_WIDTH_CM_DEFAULT))
    VIEW_DISTANCE_CM = float(getattr(args, "view_distance_cm", VIEW_DISTANCE_CM_DEFAULT))
    SHOW_AOIS = bool(getattr(args, "show_aois", False))


def run_experiment(args, timing):
    pygame.display.set_caption("Virus Detection Task")
    screen, display_info = create_display_surface(allow_no_vsync=bool(getattr(args, "allow_no_vsync", False)))

    # Hide mouse cursor
    pygame.event.set_grab(True)
    pygame.mouse.set_visible(True)  # Set 'False' to hide cursor
    initialize_ui_metrics(screen)
    fonts = load_ui_fonts()
    calibrate_brightness_disc()

    # Screen geometry -> px/deg (from the real surface width) -> padded AOIs.
    configure_geometry_from_args(args)
    configure_aoi_layout(fonts)
    print(f"[GEOMETRY] {WIDTH}x{HEIGHT} px, {SCREEN_WIDTH_CM} cm wide at {VIEW_DISTANCE_CM} cm: "
          f"{current_px_per_deg():.2f} px/deg; AOI pads (deg): "
          + ", ".join(f"{n} {AOI_LAYOUT[n][4] / current_px_per_deg():.2f}" for n in AOI_NAMES))

    # Eye tracker (connects after the participant number).
    tracker = make_tracker(getattr(args, "eyetracker", "eyelink"),
                           ip=getattr(args, "eyelink_ip", None) or "100.1.1.1", clock_fn=timing.now)

    # Alpha dot layer (draw dots here, then blit to screen)
    dot_layer = pygame.Surface((WIDTH, HEIGHT), pygame.SRCALPHA)

    clock = pygame.time.Clock()

    # ---- Participant ID screen (BEFORE instructions) ----
    res = run_participant_number_screen(screen, clock, fonts["body"])
    if res.get("quit", False):
        quit_clean()

    participant_id = res["participant"]
    pilot = bool(getattr(args, "pilot", False))
    run_timestamp = run_ts + (PILOT_SUFFIX if pilot else "")
    output_dir = "output"

    # Preload most recent CALIBRATION delta summary for this participant
    # so single-block MANUAL/AUTOMATION runs can inherit it from a prior run
    # (pilot and real calibrations are never mixed).
    prev_calib_delta_mean, prev_calib_delta_sd, prev_calib_delta_path = (
        get_latest_calibration_delta_for_participant(participant_id, output_dir=output_dir, pilot=pilot)
    )

    if prev_calib_delta_path is not None:
        print(
            f"[PREV CALIB] Loaded participant {participant_id} calibration delta "
            f"from: {prev_calib_delta_path} "
            f"(mean={prev_calib_delta_mean}, sd={prev_calib_delta_sd})"
        )
    else:
        print(f"[PREV CALIB] No prior CALIBRATION delta file found for participant {participant_id}")

    # ---- key counterbalancing (every 6 participants; counterbalance table) ----
    km = key_mapping_for_participant(participant_id)

    print("[KEYMAP]", participant_id, "->",
          f"{km['key_black_name']}=BLACK, {km['key_white_name']}=WHITE",
          "(reversed)" if km["flip"] else "(standard)")

    center = dish_center()

    blocks_to_run = choose_blocks_to_run(args, participant_id)
    write_display_check(output_dir, participant_id, run_timestamp, display_info)
    # global_trial = position in the participant's designed session, so a
    # single-block launch (--block [--part]) continues the session's numbering.
    global_trial_index = session_trial_offset(participant_id, blocks_to_run[0]["name"], pilot=pilot,
                                              part=blocks_to_run[0]["PART"])

    # Connect (fails loudly for eyelink), send the set-up commands, calibration graphics on this window.
    # Only launches with an eye-tracked part connect (a --block CALIBRATION launch never touches the tracker);
    # the connection carries no participant set-up: that waits for the first tracked part (et_start_block).
    if any(block_is_eye_tracked(b["name"]) for b in blocks_to_run):
        tracker.open_session(screen.get_size(), et_geometry(), screen=screen, bg_color=BG,
                             fg_color=ELEMENT_COLOR, font=fonts["body"], backdrop=draw_brightness_disc)
        print(f"[EYETRACKER] mode={tracker.mode} version={tracker.tracker_version!r}")
    et_state = {"calibrated": False, "rows": []}
    try:
        perf_score = run_session_blocks(
            screen, clock, dot_layer, center, fonts, km, timing, tracker, et_state, blocks_to_run,
            participant_id, run_timestamp, pilot, output_dir, global_trial_index,
            (prev_calib_delta_mean, prev_calib_delta_sd, prev_calib_delta_path),
        )
    finally:
        if tracker.session_open:
            tracker.close_session()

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
        TEXT_COLOR,
        rect=(0, 0, WIDTH, HEIGHT),
        line_spacing=S(14),
        vert_center=True,
    )
    pygame.display.flip()

    # gate ESC only (hard quit still works inside wait_for_keypress)
    wait_for_keypress(clock, min_show_ms=250, require_key=pygame.K_ESCAPE)
    quit_clean()


def run_session_blocks(screen, clock, dot_layer, center, fonts, km, timing, tracker, et_state, blocks_to_run,
                       participant_id, run_timestamp, pilot, output_dir, global_trial_index,
                       previous_calibration):
    """
    The launch's parts (build_blocks_for_participant entries); returns the
    performance score.

    Per condition: the block intro (task reminder, block instructions, "Press any
    key to begin") before part 1, the BREAK screen before part 2, and the
    end-of-block screen, sliders and trust questionnaire after the last part. A
    launch that starts at part 2 (--part 2, resuming after a hard quit) shows
    the block intro there instead of the BREAK screen.

    Eye tracking: every part of a condition is one EDF, opened at its start
    (et_start_block: first tracked part of the launch = wait for the experimenter,
    open the EDF, camera set-up + calibration + validation; later parts = open the
    EDF, operator screen; then a drift check).
    CALIBRATION is not eye-tracked: no EDF and no tracker call; its trials use a
    NullTracker, so the rows carry et_mode = none and blank tracker columns.
    Every part's trial file and the launch-level exports are written at the
    end of the part (the last part's after the post-block measures), so a hard
    quit in part 2 keeps part 1.
    """
    KEY_BLACK_NAME = km["key_black_name"]
    KEY_WHITE_NAME = km["key_white_name"]
    calib_delta_mean = None
    calib_delta_sd = None
    all_results = []
    all_postblock_slider_rows = []
    all_questionnaire_rows = []

    for launch_pos, blk in enumerate(blocks_to_run):
        block_cfg = copy_block_config(blk)
        b_idx = int(block_cfg["SESSION_IDX"])     # position of the block in the designed session (all its parts)
        part = int(block_cfg.get("PART", 1))
        n_parts = int(block_cfg.get("N_PARTS", 1))
        block_cfg["block_idx"] = b_idx
        block_cfg["participant_id"] = participant_id
        tracked = block_is_eye_tracked(block_cfg["name"])
        if part == 1 or launch_pos == 0:
            show_block_intro(screen, clock, fonts, block_cfg, KEY_BLACK_NAME, KEY_WHITE_NAME)
        else:
            show_break_screen(screen, clock, fonts)
        part_tracker = tracker if tracked else NullTracker(clock_fn=timing.now)
        et_started = (et_start_block(tracker, et_state, screen, clock, fonts, participant_id, run_timestamp,
                                     b_idx, block_cfg["name"], output_dir, part=part, n_parts=n_parts)
                      if tracked else {})
        block_state = prepare_block_state(
            block_cfg,
            participant_id,
            current_calibration=(calib_delta_mean, calib_delta_sd),
            previous_calibration=previous_calibration,
        )
        block_results = []
        try:
            for t in range(block_cfg["N_TRIALS"]):
                trial_number = t + 1
                trials_left = block_cfg["N_TRIALS"] - t        # progress bar / "Samples left": within the part
                global_trial_index += 1
                et_context = {
                    "trialid": part_trialid(b_idx, part, trial_number),
                    "block": block_cfg["name"],
                    "block_idx": b_idx,
                    "part": part,
                    "trial_idx": trial_number,
                    "block_trial_idx": int(block_cfg.get("PART_TRIAL_OFFSET", 0)) + trial_number,
                    "condition": block_condition_label(block_cfg["name"]),
                }
                row = run_single_trial(
                    screen,
                    clock,
                    dot_layer,
                    center,
                    fonts,
                    km,
                    block_cfg,
                    block_state,
                    trials_left,
                    trial_number,
                    global_trial_index,
                    run_timestamp,
                    timing,
                    tracker=part_tracker,
                    et_context=et_context,
                )
                block_results.append(row)
                all_results.append(row)

                if t != block_cfg["N_TRIALS"] - 1 and not block_cfg["TRIAL_FEEDBACK_ON"]:
                    press_any_key_screen(
                        screen=screen,
                        clock=clock,
                        font=fonts["body"],
                        msg="Press any key to continue",
                    )
        except SystemExit:
            # Hard quit mid-part: stop recording and still transfer the partial EDF.
            if tracked:
                try:
                    if tracker.recording:
                        tracker.message("TRIAL_ABORTED")
                        tracker.stop_recording()
                    et_end_block(tracker, et_state, participant_id, run_timestamp, pilot, b_idx,
                                 block_cfg["name"], et_started, output_dir, part=part)
                except Exception as exc:  # never mask the quit
                    print(f"[EYETRACKER] could not close the block after a quit: {exc}", file=sys.stderr)
            raise
        if tracked:
            et_end_block(tracker, et_state, participant_id, run_timestamp, pilot, b_idx, block_cfg["name"],
                         et_started, output_dir, part=part)

        os.makedirs(output_dir, exist_ok=True)
        block_csv_path = os.path.join(
            output_dir,
            f"results_p{participant_id:03d}_{run_timestamp}_b{b_idx:02d}_{block_cfg['name']}{part_tag(block_cfg)}.csv"
        )
        write_csv_rows(block_csv_path, block_results)
        print(f"[{block_cfg['name']} part {part}/{n_parts}] Results saved to: {block_csv_path}")

        if block_state["difficulty_mode"] == "staircase":
            mean_delta, sd_delta, _ = write_delta_summary(
                output_dir=output_dir,
                participant_id=participant_id,
                run_timestamp=run_timestamp,
                block_name=block_cfg["name"],
                block_idx=b_idx,
                deltas_realised=block_state["deltas_realised"],
                delta_mean=block_state["delta_mean"],
                delta_step_up=block_state["delta_step_up_setting"],
                burnin_trials=block_state["burnin_trials"],
                summary_last_n=block_state["summary_last_n"],
            )
            if block_cfg["name"] == "CALIBRATION":
                calib_delta_mean = mean_delta
                calib_delta_sd = sd_delta

        if part == n_parts:
            # End of the condition: once, after its last part.
            show_block_complete_screen(screen, clock, fonts["body"], block_cfg["name"])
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
        # Refresh the launch-level exports after every part (a condition's last
        # part only after its post-block measures), so a crash keeps complete
        # files for every finished part: a hard quit in part 2 or in the
        # post-block questions keeps part 1 (collate_data.R reads these).
        save_combined_outputs(
            output_dir,
            participant_id,
            run_timestamp,
            all_results,
            all_postblock_slider_rows,
            all_questionnaire_rows,
        )

    return compute_performance_score(all_results)


if __name__ == "__main__":
    main()
