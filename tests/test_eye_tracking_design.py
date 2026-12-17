"""Eye-tracking virus design: exact schedules, counterbalancing (original allocation),
pilot scaling, single-block runs, AOIs and the eye-tracker integration of the
trial loop and block set-up (simulated tracker, fake vsync display and keyboard).

No native input, no real windows (SDL dummy driver) and no study outputs are
touched (all writes go to temp dirs).
"""

import csv
import itertools
import math
import os
from pathlib import Path
import random
import sys
import tempfile
import unittest

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ.setdefault("SDL_VIDEODRIVER", "dummy")
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
sys.path.insert(0, str(ROOT / "tests"))
from contextlib import ExitStack
from unittest.mock import patch
import pygame
import virus_task as task
import eyetracker as et
from fake_timing import VsyncFakeTiming, session_block


def original_allocation(participant_id):
    """pygame_virus main (e0aabbf): block order and key flip, verbatim formulas."""
    tail_names = ["MANUAL", "AUTOMATION1", "AUTOMATION2"]
    all_orders = list(itertools.permutations(tail_names, 3))
    order = all_orders[(participant_id - 1) % len(all_orders)]
    flip = (((participant_id - 1) // 6) % 2) == 1
    return tuple(order), flip


class ScheduleTests(unittest.TestCase):
    def test_exact_counts_per_sample_class(self):
        rng = random.Random(11)
        for n, acc, err_per_class in ((200, .95, 5), (200, .65, 35)):
            for _ in range(50):
                sched = task.build_block_schedule(n, automation_on=True, aid_acc=acc, rng=rng)
                self.assertEqual(len(sched), n)
                self.assertEqual(sum(t["stimulus"] == "BLACK" for t in sched), n // 2)
                for cls in ("BLACK", "WHITE"):
                    errs = sum(1 for t in sched if t["stimulus"] == cls and not t["aid_correct"])
                    self.assertEqual(errs, err_per_class)

    def test_pilot_counts(self):
        rng = random.Random(5)
        for acc, n_correct in ((.95, 19), (.65, 13)):
            for _ in range(50):
                sched = task.build_block_schedule(20, automation_on=True, aid_acc=acc, rng=rng)
                self.assertEqual(sum(t["aid_correct"] for t in sched), n_correct)
                self.assertEqual(sum(t["stimulus"] == "BLACK" for t in sched), 10)
                inc_b = sum(1 for t in sched if t["stimulus"] == "BLACK" and not t["aid_correct"])
                inc_w = sum(1 for t in sched if t["stimulus"] == "WHITE" and not t["aid_correct"])
                self.assertEqual(inc_b + inc_w, 20 - n_correct)
                self.assertLessEqual(abs(inc_b - inc_w), 1)

    def test_unaided_schedule_balances_class_only(self):
        sched = task.build_block_schedule(300, automation_on=False, rng=random.Random(3))
        self.assertEqual(sum(t["stimulus"] == "BLACK" for t in sched), 150)
        self.assertTrue(all(t["aid_correct"] is None for t in sched))

    def test_schedule_order_is_shuffled(self):
        sched = task.build_block_schedule(200, automation_on=True, aid_acc=.65, rng=random.Random(5))
        first_errors = [i for i, t in enumerate(sched) if not t["aid_correct"]][:10]
        self.assertNotEqual(first_errors, list(range(65, 75)))

    def test_block_state_carries_the_schedule_and_trials_follow_it(self):
        task.initialize_ui_metrics(_Surface(1280, 720))
        for cfg in task.build_blocks_for_participant(3):
            state = task.prepare_block_state(cfg, 3, (0.03, 0.004), (None, None, None))
            plan = state["trial_plan"]
            self.assertEqual(len(plan), cfg["N_TRIALS"])
            for i, item in enumerate(plan[:40]):
                prop, _ = task.pick_trial_vblack_prop(state, i)
                _, n_black, n_white = task.make_trial_dots(task.N_DOTS, prop, (640, 380), task.DISH_RADIUS)
                self.assertEqual("BLACK" if n_black > n_white else "WHITE", item["stimulus"])
                if cfg["AUTOMATION_ON"]:
                    label, correct = task.make_aid_recommendation(item["stimulus"], item["aid_correct"])
                    self.assertEqual(correct, item["aid_correct"])
                    self.assertEqual(label == item["stimulus"], item["aid_correct"])

    def test_smallest_delta_never_ties(self):
        for sign_class in ("BLACK", "WHITE"):
            prop = task.pick_vblack_prop_from_delta(task.DELTA_MIN, sign_class)
            n_black = int(round(task.N_DOTS * prop))
            self.assertEqual("BLACK" if n_black > task.N_DOTS - n_black else "WHITE", sign_class)


class _Surface:
    def __init__(self, w, h):
        self.size = (w, h)

    def get_size(self):
        return self.size


class DesignTests(unittest.TestCase):
    def test_blocks_and_settings(self):
        self.assertEqual(task.MAIN_BLOCK_NAMES, ("MANUAL", "AUTOMATION1", "AUTOMATION2"))
        self.assertEqual(task.AID_ACCURACY_BY_BLOCK, {"MANUAL": None, "AUTOMATION1": .95, "AUTOMATION2": .65})
        blocks = {b["name"]: task.copy_block_config(b) for b in task.BLOCKS}
        self.assertEqual([(b["name"], b["N_TRIALS"]) for b in task.BLOCKS],
                         [("CALIBRATION", 300), ("MANUAL", 200), ("AUTOMATION1", 200), ("AUTOMATION2", 200)])
        self.assertTrue(blocks["CALIBRATION"]["STAIRCASE_ON"])
        self.assertEqual(blocks["CALIBRATION"]["TARGET_ACC"], .80)
        self.assertTrue(blocks["MANUAL"]["SHOW_AID_MASKED"] and not blocks["MANUAL"]["AUTOMATION_ON"])
        for name in task.MAIN_BLOCK_NAMES:
            self.assertTrue(blocks[name]["FIXED_DELTA_ON"], name)
            self.assertTrue(blocks[name]["TRIAL_FEEDBACK_ON"], name)
        self.assertEqual(blocks["AUTOMATION1"]["AID_ACCURACY"], .95)
        self.assertEqual(blocks["AUTOMATION2"]["AID_ACCURACY"], .65)
        self.assertEqual(task.TRIAL_DEADLINE_MS, 10000)
        self.assertEqual(task.CALIB_SUMMARY_LAST_N, 150)
        self.assertEqual(task.BURNIN_TRIALS, 50)

    def test_aid_blocks_have_the_three_atc_instruction_slides(self):
        # What the aid shows, how reliable it is, who is responsible: as in the ATC task.
        # No slide about what the aid explains, which belongs to the transparency study.
        for name, reliability in (("AUTOMATION1", "highly reliable"), ("AUTOMATION2", "reasonably reliable")):
            slides = task.get_block_instruction_payload(name)["slides"]
            self.assertEqual(len(slides), 3, name)
            for slide, text in zip(slides, ("automated decision aid to assist you", reliability, "is your responsibility")):
                self.assertIn(text, slide, name)
            self.assertNotIn("explanation", " ".join(slides).lower(), name)

    def test_post_block_slider_wording(self):
        """Same wording in all four Semester 1 2027 tasks; own accuracy after manual blocks only."""
        self.assertEqual(list(task.ACCURACY_SLIDER_ANCHORS), [
            (0, "All incorrect"), (50, "Half correct and half incorrect\n(guessing at random)"), (100, "All correct")])
        self.assertEqual([(i["key"], i["question"]) for i in task.SLIDER_ITEMS_MANUAL], [
            ("perc_self_correct",
             "For your responses, what percentage do you think were correct in the preceding block of trials?")])
        self.assertEqual([(i["key"], i["question"]) for i in task.SLIDER_ITEMS_AUTOMATION], [
            ("perc_auto_correct", "For the automation's recommendations, what percentage do you think were correct "
                                  "in the preceding block of trials?")])

    def test_post_block_slider_italics(self):
        """Same in all four tasks: "your" and "automation's" in italics on screen; saved text stays plain."""
        styles = {i["key"]: task.slider_word_styles(i) for i in task.SLIDER_ITEMS_MANUAL + task.SLIDER_ITEMS_AUTOMATION}
        self.assertEqual(styles, {"perc_self_correct": {"your": {"italic": True}},
                                  "perc_auto_correct": {"automation's": {"italic": True}}})
        for item in task.SLIDER_ITEMS_MANUAL + task.SLIDER_ITEMS_AUTOMATION:
            words = [task.split_token_word_punct(t)[0] for t in item["question"].split()]
            for word in task.slider_word_styles(item):
                self.assertEqual(words.count(word), 1, (item["key"], word))

    def test_participant_titles_never_say_calibration(self):
        # Participants see the calibration block as a "MANUAL BLOCK".
        self.assertEqual(task.block_title("CALIBRATION"), "MANUAL BLOCK")
        self.assertEqual(task.block_title("MANUAL"), "MANUAL BLOCK")
        self.assertEqual(task.block_title("AUTOMATION1"), "AUTOMATION BLOCK")
        for name in task.SESSION_BLOCK_NAMES:
            for slide in task.get_block_instruction_payload(name)["slides"]:
                self.assertNotIn("calibrat", slide.lower())

    def test_block_instructions_keep_the_reliability_slides(self):
        high = " ".join(task.get_block_instruction_payload("AUTOMATION1")["slides"])
        low = " ".join(task.get_block_instruction_payload("AUTOMATION2")["slides"])
        self.assertIn("highly reliable", high)
        self.assertIn("errors are unlikely but still possible", high)
        self.assertIn("reasonably reliable", low)
        self.assertIn("may be relatively common", low)


class CounterbalanceTests(unittest.TestCase):
    def test_twelve_rows_reproduce_original_allocation(self):
        rows = task.COUNTERBALANCE_TABLE
        self.assertEqual(len(rows), 12)
        self.assertEqual(set(task.CONDITION_ORDERS), set(itertools.permutations(task.MAIN_BLOCK_NAMES)))
        for pid in range(1, 49):
            a = task.counterbalance_allocation_for_participant(pid)
            order, flip = original_allocation(pid)
            self.assertEqual(a["block_order"], order)
            self.assertEqual(a["key_flip"], flip)
            self.assertEqual(task.key_mapping_for_participant(pid)["flip"], flip)
            session = task.build_blocks_for_participant(pid)
            self.assertEqual(list(dict.fromkeys(b["name"] for b in session)), ["CALIBRATION", *order])
            self.assertEqual(a, task.counterbalance_allocation_for_participant(pid + 12))
        with self.assertRaises(ValueError):
            task.counterbalance_allocation_for_participant(0)

    def test_blocks_carry_session_position_and_allocation(self):
        blocks = task.build_blocks_for_participant(9)
        a = task.counterbalance_allocation_for_participant(9)
        # block_idx = the block's session position, the same for both parts of a condition
        self.assertEqual([b["SESSION_IDX"] for b in blocks], [1, 2, 2, 3, 3, 4, 4])
        self.assertEqual([b["PART"] for b in blocks], [1, 1, 2, 1, 2, 1, 2])
        self.assertEqual([b["N_PARTS"] for b in blocks], [1, 2, 2, 2, 2, 2, 2])
        self.assertEqual([b["PART_TRIAL_OFFSET"] for b in blocks], [0, 0, 200, 0, 200, 0, 200])
        self.assertEqual([b["BLOCK_TOTAL_N_TRIALS"] for b in blocks], [300] + [400] * 6)
        for b in blocks:
            self.assertEqual(b["COUNTERBALANCE_ROW"], 9)
            self.assertEqual(b["CONDITION_ORDER_IDX"], a["condition_order_idx"])
            self.assertEqual(b["BLOCK_ORDER"], "|".join(a["block_order"]))


class PartsDesignTests(unittest.TestCase):
    """Each condition runs as two consecutive 200-trial parts, each with its own exact schedule."""

    def test_design_constants(self):
        self.assertEqual((task.N_PARTS, task.PART_N_TRIALS, task.MAIN_BLOCK_N_TRIALS), (2, 200, 400))
        self.assertEqual((task.CALIBRATION_N_TRIALS, task.PILOT_CALIBRATION_N_TRIALS, task.PILOT_PART_N_TRIALS),
                         (300, 40, 20))
        self.assertEqual(task.EYE_TRACKED_BLOCKS, ("MANUAL", "AUTOMATION1", "AUTOMATION2"))
        self.assertFalse(task.block_is_eye_tracked("CALIBRATION"))
        self.assertTrue(all(task.block_is_eye_tracked(b) for b in task.MAIN_BLOCK_NAMES))

    def test_parts_run_back_to_back_under_every_allocation(self):
        for pilot in (False, True):
            for pid in range(1, 13):                       # the 12 counterbalance rows
                with self.subTest(pid=pid, pilot=pilot):
                    session = task.build_blocks_for_participant(pid, pilot=pilot)
                    order = task.counterbalance_allocation_for_participant(pid)["block_order"]
                    self.assertEqual([(b["name"], b["PART"]) for b in session],
                                     [("CALIBRATION", 1)] + [(name, k) for name in order for k in (1, 2)])

    def test_exact_schedule_per_part(self):
        """95%: 5 errors per sample class; 65%: 35 per class; MANUAL and every part: 100 BLACK / 100 WHITE."""
        task.initialize_ui_metrics(_Surface(1280, 720))
        wrong = {"AUTOMATION1": 5, "AUTOMATION2": 35}
        for pid in (1, 4, 9):
            plans = {}
            for cfg in task.build_blocks_for_participant(pid):
                if cfg["name"] == "CALIBRATION":
                    continue
                with self.subTest(pid=pid, block=cfg["name"], part=cfg["PART"]):
                    plan = task.prepare_block_state(cfg, pid, (0.03, 0.004), (None, None, None))["trial_plan"]
                    plans[(cfg["name"], cfg["PART"])] = [(t["stimulus"], t["aid_correct"]) for t in plan]
                    self.assertEqual(len(plan), 200)
                    self.assertEqual(sum(t["stimulus"] == "BLACK" for t in plan), 100)
                    if cfg["name"] == "MANUAL":
                        self.assertTrue(all(t["aid_correct"] is None for t in plan))
                        continue
                    n_err = wrong[cfg["name"]]
                    for cls in ("BLACK", "WHITE"):
                        self.assertEqual(sum(t["stimulus"] == cls and t["aid_correct"] is False for t in plan), n_err)
            for name in task.MAIN_BLOCK_NAMES:             # each part has its own shuffled schedule
                self.assertNotEqual(plans[(name, 1)], plans[(name, 2)])

    def test_exact_pilot_schedule_per_part(self):
        correct = {"AUTOMATION1": 19, "AUTOMATION2": 13}
        for cfg in task.build_blocks_for_participant(5, pilot=True):
            if cfg["name"] not in correct:
                continue
            plan = task.prepare_block_state(cfg, 5, (0.03, 0.004), (None, None, None))["trial_plan"]
            self.assertEqual(len(plan), 20)
            self.assertEqual(sum(bool(t["aid_correct"]) for t in plan), correct[cfg["name"]], cfg["name"])

    def test_part_names_and_trial_ids(self):
        cal, manual1, manual2 = (next(b for b in task.build_blocks_for_participant(1)
                                      if (b["name"], b["PART"]) == k) for k in (("CALIBRATION", 1), ("MANUAL", 1),
                                                                                ("MANUAL", 2)))
        self.assertEqual([task.part_tag(b) for b in (cal, manual1, manual2)], ["", "_P1", "_P2"])
        self.assertEqual(task.part_trialid(2, 1, 17), "B2P1T17")
        self.assertNotEqual(task.part_trialid(2, 1, 17), task.part_trialid(2, 2, 17))


class PilotAndSingleBlockTests(unittest.TestCase):
    def test_pilot_scaling(self):
        pilot = task.build_blocks_for_participant(1, pilot=True)
        self.assertEqual([b["N_TRIALS"] for b in pilot], [40, 20, 20, 20, 20, 20, 20])
        self.assertEqual([b["BLOCK_TOTAL_N_TRIALS"] for b in pilot], [40] * 7)
        self.assertTrue(all(b["PILOT"] for b in pilot))
        self.assertEqual(pilot[0]["BURNIN_TRIALS"], 10)
        self.assertEqual(pilot[0]["CALIB_SUMMARY_LAST_N"], 20)
        full = task.build_blocks_for_participant(1)
        self.assertEqual([b["N_TRIALS"] for b in full], [300, 200, 200, 200, 200, 200, 200])
        self.assertFalse(any(b["PILOT"] for b in full))

    def test_cli(self):
        args = task.parse_cli_args(["--block", "automation2", "--pilot"])
        self.assertEqual((args.block, args.pilot), ("AUTOMATION2", True))
        with self.assertRaises(SystemExit):
            task.parse_cli_args(["--block", "RUN01"])
        args = task.parse_cli_args([])
        self.assertEqual((args.eyetracker, args.eyelink_ip, args.screen_width_cm, args.view_distance_cm,
                          args.show_aois), ("eyelink", "100.1.1.1", 53.0, 90.0, False))
        args = task.parse_cli_args(["--eyetracker", "simulated", "--screen-width-cm", "47.6",
                                    "--view-distance-cm", "70", "--show-aois"])
        self.assertEqual((args.eyetracker, args.screen_width_cm, args.view_distance_cm, args.show_aois),
                         ("simulated", 47.6, 70.0, True))
        args = task.parse_cli_args(["--block", "MANUAL", "--part", "2"])
        self.assertEqual((args.block, args.part), ("MANUAL", 2))
        for bad in (["--eyetracker", "tobii"], ["--screen-width-cm", "0"], ["--part", "2"],
                    ["--block", "MANUAL", "--part", "3"], ["--block", "CALIBRATION", "--part", "2"]):
            with self.assertRaises(SystemExit):
                task.parse_cli_args(bad)

    def test_single_block_keeps_session_position_and_global_trial_offset(self):
        """--block runs every part of the block; --block --part only that one; both keep the block's session
        position (block_idx) and the designed global_trial positions."""
        for pid in (1, 4, 11):
            session = task.build_blocks_for_participant(pid)
            for k, entry in enumerate(session):
                whole = task.select_single_block(entry["name"], pid)
                self.assertEqual([b["PART"] for b in whole], list(range(1, entry["N_PARTS"] + 1)))
                self.assertEqual({b["SESSION_IDX"] for b in whole}, {entry["SESSION_IDX"]})
                one = task.select_single_block(entry["name"], pid, part=entry["PART"])
                self.assertEqual([(b["PART"], b["SESSION_IDX"]) for b in one],
                                 [(entry["PART"], entry["SESSION_IDX"])])
                self.assertEqual(task.session_trial_offset(pid, entry["name"], part=entry["PART"]),
                                 sum(b["N_TRIALS"] for b in session[:k]))
        with self.assertRaises(ValueError):
            task.select_single_block("MANUAL", 1, part=3)

    def test_calibration_lookup_never_mixes_pilot_and_real(self):
        with tempfile.TemporaryDirectory() as td:
            def write(name, mean):
                with open(os.path.join(td, name), "w", newline="") as f:
                    w = csv.DictWriter(f, fieldnames=["delta_block_mean", "delta_block_sd"])
                    w.writeheader()
                    w.writerow({"delta_block_mean": mean, "delta_block_sd": .004})
            write("delta_p007_20270301_100000_b01_CALIBRATION.csv", .031)
            write("delta_p007_20270301_110000_PILOT_b01_CALIBRATION.csv", .052)
            write("delta_p008_20270301_120000_b01_CALIBRATION.csv", .099)
            real = task.get_latest_calibration_delta_for_participant(7, output_dir=td)
            pilot = task.get_latest_calibration_delta_for_participant(7, output_dir=td, pilot=True)
            self.assertEqual(real[:2], (.031, .004))
            self.assertEqual(pilot[:2], (.052, .004))
            self.assertEqual(task.get_latest_calibration_delta_for_participant(9, output_dir=td)[2], None)

    def test_pilot_delta_summary_uses_pilot_window(self):
        with tempfile.TemporaryDirectory() as td:
            deltas = [0.2 - 0.004 * i for i in range(40)]
            mean, sd, path = task.write_delta_summary(td, 3, "20270301_100000_PILOT", "CALIBRATION", 1, deltas,
                                                      deltas[-1], .04, burnin_trials=10, summary_last_n=20)
            self.assertAlmostEqual(mean, sum(deltas[20:]) / 20, places=12)
            with open(path) as f:
                row = next(csv.DictReader(f))
            self.assertEqual((row["burnin_trials_excluded"], row["summary_last_n_setting"]), ("10", "20"))


# ---------------------------------------------------------------- AOIs and eye tracking

LAB_GEOMETRIES = ((53.0, 90.0), (53.0, 60.0), (53.0, 57.0), (53.0, 70.0), (59.8, 57.0), (47.6, 80.0))


def setup_display(w, h, cm=53.0, dist=90.0):
    pygame.init()
    screen = pygame.display.set_mode((w, h))
    task.initialize_ui_metrics(screen)
    fonts = task.load_ui_fonts()
    task.SCREEN_WIDTH_CM, task.VIEW_DISTANCE_CM = cm, dist
    task.configure_aoi_layout(fonts)
    return screen, fonts


def reset_geometry():
    task.SCREEN_WIDTH_CM, task.VIEW_DISTANCE_CM = task.SCREEN_WIDTH_CM_DEFAULT, task.VIEW_DISTANCE_CM_DEFAULT
    task.AOI_LAYOUT = None


class AOITests(unittest.TestCase):
    def tearDown(self):
        reset_geometry()

    def test_padded_aois_never_overlap(self):
        for w, h in ((1280, 720), (1920, 1080), (1512, 982), (2560, 1440)):
            for cm, dist in LAB_GEOMETRIES:
                with self.subTest(res=(w, h), geometry=(cm, dist)):
                    _, fonts = setup_display(w, h, cm, dist)
                    lay = task.AOI_LAYOUT
                    self.assertTrue(task.aois_separated(lay, min_gap=task.AOI_MIN_SEPARATION_PX - 1e-6))
                    ppd = task.current_px_per_deg()
                    for name in task.AOI_NAMES:
                        self.assertLessEqual(lay[name][4], task.AOI_PAD_DEG * ppd + 1e-9)
                        self.assertGreater(lay[name][4], 0.4 * ppd, name)   # never a token pad
                    # TIMER / PROGRESS keep the full degree; the label columns are symmetric.
                    self.assertAlmostEqual(lay["TIMER"][4], task.AOI_PAD_DEG * ppd)
                    self.assertAlmostEqual(lay["PROGRESS"][4], task.AOI_PAD_DEG * ppd)
                    self.assertAlmostEqual(lay["RESP_D"][4], lay["RESP_J"][4])

    def test_default_distance_is_the_study_distance(self):
        self.assertEqual((task.SCREEN_WIDTH_CM_DEFAULT, task.VIEW_DISTANCE_CM_DEFAULT), (53.0, 90.0))
        self.assertIn("view_distance_cm = 90,", (ROOT / "0-helpers.R").read_text())

    def test_every_aoi_has_the_full_degree_at_the_study_distance(self):
        """53 cm / 90 cm at 1920x1080 and 1280x720: every AOI keeps the full 1 deg pad; the aid banner and
        each response label are > 2 deg + 1 px from the dish, and the padded AOIs stay >= 1 px apart."""
        for w, h in ((1920, 1080), (1280, 720)):
            with self.subTest(res=(w, h)):
                _, fonts = setup_display(w, h, task.SCREEN_WIDTH_CM_DEFAULT, task.VIEW_DISTANCE_CM_DEFAULT)
                lay, raw, ppd = task.AOI_LAYOUT, task.aoi_regions_unpadded(fonts), task.current_px_per_deg()
                for name in task.AOI_NAMES:
                    self.assertAlmostEqual(lay[name][4], task.AOI_PAD_DEG * ppd, msg=name)
                for name in ("AID", "RESP_D", "RESP_J"):
                    self.assertGreater(task.aoi_gap("STIM", raw["STIM"], name, raw[name]), 2 * ppd + 1, name)
                self.assertTrue(task.aois_separated(lay, min_gap=task.AOI_MIN_SEPARATION_PX))
                # The dish keeps its original position; labels: D's column left, J's right, under the dish.
                cx, cy = task.dish_center()
                self.assertEqual((cx, cy), (w // 2, h // 2 + task.S(20)))
                d, j = raw["RESP_D"], raw["RESP_J"]
                self.assertLess(d[0] + d[2], cx)
                self.assertGreater(j[0], cx)
                self.assertEqual(cx - (d[0] + d[2]), j[0] - cx)
                self.assertGreater(d[1], cy + raw["STIM"][3] / 2)
                self.assertLessEqual(d[1] + d[3], h - task.S(task.RESP_LABEL_BOTTOM_MARGIN_BASE))

    def test_pair_pad_limit_uses_exact_shapes(self):
        """Edge-nearest pairs: (gap - 1) / 2. Corner-nearest: less, because a padded rectangle keeps square
        corners; at the limit the padded shapes are exactly 1 px apart."""
        circle = (0.0, 0.0, 200.0, 200.0)                       # centre (100, 100), radius 100
        below = (50.0, 260.0, 100.0, 40.0)                      # straight below: edge-nearest, gap 60
        self.assertAlmostEqual(task.pair_pad_limit("STIM", circle, "RESP_D", below, 50.0), 29.5, places=6)
        corner = (150.0, 230.0, 100.0, 40.0)                    # below and to the right: corner-nearest
        gap = task.aoi_gap("STIM", circle, "RESP_D", corner)
        p = task.pair_pad_limit("STIM", circle, "RESP_D", corner, 50.0)
        self.assertLess(p, (gap - 1) / 2 - 1)
        padded = task.aoi_gap("STIM", (-p, -p, 200 + 2 * p, 200 + 2 * p), "RESP_D",
                              (150 - p, 230 - p, 100 + 2 * p, 40 + 2 * p))
        self.assertAlmostEqual(padded, 1.0, places=6)
        self.assertEqual(task.pair_pad_limit("STIM", circle, "RESP_D", corner, 5.0), 5.0)   # far enough: nominal

    def test_calibration_targets_reach_aoi_centres_inside_the_edge_margin(self):
        """Target rows reach every AOI centre, stay >= 1 deg inside the screen edge, and are the smallest such area."""
        for w, h, cm, dist in ((1280, 720, 53.0, 90.0), (1920, 1080, 53.0, 90.0), (1920, 1080, 53.0, 60.0), (1512, 982, 53.0, 60.0),
                               (2560, 1440, 59.8, 60.0), (1920, 1200, 53.0, 60.0), (1920, 1080, 47.6, 80.0)):
            with self.subTest(res=(w, h), geometry=(cm, dist)):
                _, fonts = setup_display(w, h, cm, dist)
                x_prop, y_prop = task.calibration_area_proportion()
                self.assertEqual(x_prop, 0.88)
                self.assertGreaterEqual(y_prop, task.CALIBRATION_AREA_Y_DEFAULT)
                half, margin = h / 2.0, task.CALIBRATION_EDGE_MARGIN_DEG * task.current_px_per_deg()
                rows = lambda p: (half * (1 - p), half * (1 + p))
                centres = [y + hh / 2.0 for x, y, ww, hh, pad in task.AOI_LAYOUT.values()]
                reaches = lambda p: rows(p)[0] <= min(centres) + 1e-9 and rows(p)[1] >= max(centres) - 1e-9
                inside = lambda p: rows(p)[0] >= margin - 1e-9
                self.assertTrue(inside(y_prop) or y_prop == task.CALIBRATION_AREA_Y_DEFAULT)
                # either every centre is reached, or the edge margin stops the area growing
                self.assertTrue(reaches(y_prop) or not inside(round(y_prop + 0.01, 2)))
                # the smallest such area (to 0.01)
                less = round(y_prop - 0.01, 2)
                self.assertTrue(less < task.CALIBRATION_AREA_Y_DEFAULT or not reaches(less))
                self.assertEqual(task.et_geometry()["calibration_area_proportion"], (x_prop, y_prop))
        # at the study's 90 cm every target is within the desktop mount's trackable range (32 x 25 deg)
        _, fonts = setup_display(1920, 1080)
        self.assertEqual(task.calibration_area_proportion(), (0.88, 0.89))
        for half_px, p, limit in zip((960, 540), task.calibration_area_proportion(), (16.0, 12.5)):
            self.assertLess(math.degrees(math.atan(half_px * p * 53.0 / 1920 / 90.0)), limit)
        # at 60 cm the rows reach every AOI
        setup_display(1920, 1080, 53.0, 60.0)
        self.assertEqual(task.calibration_area_proportion(), (0.88, 0.92))
        task.AOI_LAYOUT = None
        self.assertEqual(task.calibration_area_proportion(), (0.88, 0.83))

    def test_aois_cover_what_is_drawn(self):
        """Every non-background pixel of each HUD element lies inside its (unpadded) AOI."""
        screen, fonts = setup_display(1920, 1080)
        raw = task.aoi_regions_unpadded(fonts)
        layer = pygame.Surface(screen.get_size(), pygame.SRCALPHA)
        center = task.dish_center()
        for keys, label in (({"black": "D", "white": "J"}, "BLACK"), ({"black": "J", "white": "D"}, "WHITE")):
            ui = {"fonts": fonts, "key_names": keys, "trials_left": 188, "n_trials": 300}
            aid = {"mode": "automation", "label": label, "visible": True}
            dots, _, _ = task.make_trial_dots(task.N_DOTS, .5, center, task.DISH_RADIUS)
            task.draw_trial_frame(screen, layer, dots, center, aid, ui, ms_left=10000)
            for name, (x, y, w, h) in raw.items():
                if name == "STIM":
                    continue
                pad = 3
                inner = pygame.Rect(int(x), int(y), int(w), int(h))
                outer = inner.inflate(2 * pad + 40, 2 * pad + 20)
                outer.clamp_ip(screen.get_rect())
                for px in range(outer.left, outer.right):
                    for py in range(outer.top, outer.bottom):
                        if tuple(screen.get_at((px, py)))[:3] != task.BG and not inner.inflate(2, 2).collidepoint(px, py):
                            other = any(pygame.Rect(*map(int, r)).inflate(2, 2).collidepoint(px, py)
                                        for n2, r in raw.items() if n2 != name)
                            self.assertTrue(other, f"{name}: drawn pixel {(px, py)} outside its AOI")
        cx, cy = center
        r = raw["STIM"][2] / 2
        self.assertEqual(r, task.DISH_RADIUS + task.DISH_RING_OUTSET)
        self.assertEqual((raw["STIM"][0] + r, raw["STIM"][1] + r), (cx, cy))

    def test_row_fields(self):
        setup_display(1920, 1080)
        f = task.aoi_result_fields()
        self.assertEqual(set(f), set(task.GEOMETRY_TRIAL_FIELDS + task.AOI_TRIAL_FIELDS))
        self.assertEqual((f["screen_width_px"], f["screen_height_px"]), (1920, 1080))
        self.assertAlmostEqual(f["px_per_deg"], et.pixels_per_degree(1920, 53, 90), places=3)
        self.assertEqual(f["aoi_stim_w"], f["aoi_stim_h"])
        reset_geometry()
        self.assertTrue(all(v is None for v in task.aoi_result_fields().values()))

    def test_condition_labels(self):
        self.assertEqual([task.block_condition_label(b) for b in ("CALIBRATION", "MANUAL", "AUTOMATION1",
                                                                   "AUTOMATION2")],
                         ["CALIBRATION", "MANUAL", "HIGH", "LOW"])


def run_recorded_trials(pid, block_idx, n_trials, responses, tracker_seed=1):
    """Run the real trial loop with a simulated tracker; returns (rows, tracker, timing, fixation onsets)."""
    timing = VsyncFakeTiming(refresh_hz=60, draw_s=.004)
    tracker = et.SimulatedTracker(timing.now, lambda s: setattr(timing, "t", timing.t + s), seed=tracker_seed,
                                  write_asc=False)
    tracker.open_session((1920, 1080), task.et_geometry())
    tracker.open_block_file("A0000001", "unused.edf")
    cfg = session_block(pid, block_idx)
    state = task.prepare_block_state(cfg, pid, (0.03, 0.005), (None, None, None))
    rows = []
    with ExitStack() as stack:
        timing.install(stack, task)
        task.set_display_info(task.display_timing.DisplayInfo(task.display_timing.SYNC_VERIFIED, refresh_hz=60))
        try:
            fonts = dict.fromkeys(("title", "body", "body_bold", "small", "aid_label", "aid", "feedback"))
            for t in range(n_trials):
                offset, key = responses[t % len(responses)]
                if key is not None:
                    timing.respond_at(offset, key)
                ctx = {"trialid": task.part_trialid(block_idx, cfg["PART"], t + 1), "block": cfg["name"],
                       "block_idx": block_idx, "part": cfg["PART"], "trial_idx": t + 1, "block_trial_idx": t + 1,
                       "condition": task.block_condition_label(cfg["name"])}
                rows.append(task.run_single_trial(None, timing, None, task.dish_center(), fonts,
                                                  task.key_mapping_for_participant(pid), cfg, state,
                                                  n_trials - t, t + 1, t + 1, "20270301_101500", timing,
                                                  tracker=tracker, et_context=ctx))
        finally:
            task.set_display_info(task.display_timing.DisplayInfo(task.display_timing.SYNC_UNINITIALISED))
    return rows, tracker, timing


def event_ms(stamp, line):
    parts = line.split()
    return stamp - int(parts[0]) if parts[0].isdigit() else stamp


class RecordedTrialTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        setup_display(1920, 1080)
        # pid 3's first main block is AUTOMATION1 (95% aid): responses at 0.61 / 0.75 s, every third a timeout.
        cls.rows, cls.tracker, cls.timing = run_recorded_trials(
            3, 2, 6, [(0.6123456, "D"), (0.75, "J"), (None, None)])

    @classmethod
    def tearDownClass(cls):
        reset_geometry()

    def trial_messages(self, trialid):
        msgs, on = [], False
        for stamp, line in self.tracker.messages:
            if line.startswith("TRIALID "):
                on = line == f"TRIALID {trialid}"
            if on:
                msgs.append((stamp, line))
        return msgs

    def test_message_order(self):
        for row in self.rows:
            words = []
            for _, line in self.trial_messages(row["et_trialid"]):
                parts = line.split()
                p = parts[1:] if parts[0].isdigit() else parts      # drop the "<offset_ms>" prefix
                word = p[0] if p[0] != "!V" else ("IAREA " + p[2] if p[1] == "IAREA" else p[1])
                if not words or words[-1] != word:
                    words.append(word)
            expected = ["TRIALID", "FIXATION_ONSET", "STIM_ONSET",
                        "TIMEOUT" if row["response"] == "TIMEOUT" else "RESPONSE",
                        "FEEDBACK_ONSET", "FEEDBACK_END", "IAREA RECTANGLE", "IAREA ELLIPSE", "IAREA RECTANGLE",
                        "TRIAL_VAR", "TRIAL_RESULT"]
            self.assertEqual(words, expected)

    def test_event_times_within_one_ms(self):
        tr = self.tracker
        for row in self.rows:
            msgs = {line.split()[1] if line.split()[0].isdigit() else line.split()[0]: (stamp, line)
                    for stamp, line in self.trial_messages(row["et_trialid"])}
            onset_ms = tr.tracker_ms_at(row["stimulus_onset_s"])
            self.assertLess(abs(event_ms(*msgs["STIM_ONSET"]) - onset_ms), 1.0)
            self.assertLess(abs(event_ms(*msgs["FIXATION_ONSET"]) - tr.tracker_ms_at(row["fixation_onset_s"])), 1.0)
            self.assertLess(abs(event_ms(*msgs["FEEDBACK_ONSET"]) - tr.tracker_ms_at(row["feedback_onset_s"])), 1.0)
            if row["response"] == "TIMEOUT":
                end = row["stimulus_onset_s"] + task.TRIAL_DEADLINE_MS / 1000.0
                self.assertLess(abs(event_ms(*msgs["TIMEOUT"]) - tr.tracker_ms_at(end)), 1.0)
            else:
                self.assertLess(abs(event_ms(*msgs["RESPONSE"]) - tr.tracker_ms_at(row["response_timestamp_s"])), 1.0)
                self.assertIn(row["key_black"] if row["response"] == "BLACK" else row["key_white"],
                              msgs["RESPONSE"][1].split())
            # Clock pair taken at trial start: tracker-clock drift (35 ppm) adds < 0.1 ms by onset.
            self.assertAlmostEqual(row["et_onset_tracker_ms"], onset_ms, delta=0.1)

    def test_no_blocking_call_in_any_response_window(self):
        self.assertEqual(self.tracker.window_violations, [])
        for row in self.rows:
            start = row["stimulus_onset_s"]
            end = row["response_timestamp_s"] if row["response"] != "TIMEOUT" else \
                start + task.TRIAL_DEADLINE_MS / 1000.0
            for name, t0, t1 in self.tracker.blocking_log:
                self.assertFalse(t0 < end and t1 > start, (name, t0, t1, start, end))
            self.assertEqual(row["et_n_msgs_in_window"], 1)
            self.assertNotEqual(row["et_msg_max_send_ms"], "")

    def test_fixation_is_recorded_and_precedes_acquisition(self):
        self.assertEqual(len(self.timing.fixations), len(self.rows))
        for row in self.rows:
            self.assertLess(row["fixation_onset_s"], row["stimulus_onset_s"])
            self.assertAlmostEqual(row["stimulus_onset_s"] - row["fixation_onset_s"],
                                   task.FIXATION_DURATION_MS / 1000.0, delta=0.05)
        self.assertEqual(self.tracker.n_trials_recorded, len(self.rows))

    def test_rows_carry_tracker_and_aoi_columns(self):
        for row in self.rows:
            self.assertEqual(row["et_mode"], "simulated")
            self.assertRegex(row["et_trialid"], r"^B2P1T\d+$")
            self.assertEqual((row["part"], row["block_trial_idx"]), (1, row["trial"]))
            self.assertEqual(row["block"], "AUTOMATION1")
            for field in task.ET_TRIAL_FIELDS + task.GEOMETRY_TRIAL_FIELDS + task.AOI_TRIAL_FIELDS:
                self.assertIn(field, row)
                self.assertNotIn(row[field], (None,), field)
        self.assertEqual([r["response"] for r in self.rows][:3], [self.rows[0]["response"], self.rows[1]["response"], "TIMEOUT"])

    def test_trial_vars_and_areas_match_the_row(self):
        row = self.rows[0]
        msgs = [line for _, line in self.trial_messages(row["et_trialid"])]
        tv = dict(line.split(" ", 3)[2:] for line in msgs if line.startswith("!V TRIAL_VAR"))
        self.assertEqual((tv["block"], tv["condition"], tv["reliability"]), (row["block"], "HIGH", "0.95"))
        self.assertEqual((tv["part"], tv["block_trial"], tv["key_black"]), ("1", "1", row["key_black"]))
        self.assertEqual((tv["stimulus"], tv["aid_label"], tv["response"]), (row["stimulus"], row["aid_label"],
                                                                             row["response"]))
        self.assertEqual(float(tv["aoi_stim_x"]), row["aoi_stim_x"])
        self.assertEqual(float(tv["stim_lum_diff_pct"]) if tv["stim_lum_diff_pct"] != "NA" else None,
                         row["stim_lum_diff_pct"])
        areas = [line.split() for line in msgs if "IAREA" in line]
        self.assertEqual([a[-1] for a in areas], list(task.AOI_NAMES))
        stim = next(a for a in areas if a[-1] == "STIM")
        self.assertEqual(stim[3], "ELLIPSE")
        self.assertEqual(int(stim[5]), int(round(row["aoi_stim_x"])))


class BlockSetupTests(unittest.TestCase):
    def tearDown(self):
        reset_geometry()

    def test_calibrate_first_then_operator_screen_and_eyetracking_csv(self):
        screen, fonts = setup_display(1280, 720)
        clock = types_clock()
        timing = VsyncFakeTiming()
        tracker = et.SimulatedTracker(timing.now, lambda s: setattr(timing, "t", timing.t + s))
        tracker.open_session(screen.get_size(), task.et_geometry())
        state = {"calibrated": False, "rows": []}
        choices = iter(["continue", "recalibrate"])
        parts = ((2, "MANUAL", 1), (2, "MANUAL", 2), (3, "AUTOMATION1", 1))
        with tempfile.TemporaryDirectory() as td, \
                patch.object(task, "run_et_experimenter_screen") as wait, \
                patch.object(task, "run_et_operator_screen", side_effect=lambda *a: next(choices)) as op:
            for k, (b_idx, name, part) in enumerate(parts):
                started = task.et_start_block(tracker, state, screen, clock, fonts, 7, "20270301_101500_PILOT",
                                              b_idx, name, td, part=part, n_parts=2)
                self.assertEqual(started["calibration_done"], 1 if k in (0, 2) else 0)
                self.assertEqual(started["drift_check_status"], "ok")
                self.assertIn(f"{task.dish_center()[0]},{task.dish_center()[1]}", started["drift_check_message"])
                task.et_end_block(tracker, state, 7, "20270301_101500_PILOT", True, b_idx, name, started, td,
                                  part=part)
            self.assertEqual(op.call_count, 2)
            self.assertEqual(wait.call_count, 1)                  # once per launch, not before a recalibration
            path = task.eyetracking_csv_path(td, 7, "20270301_101500_PILOT")
            with open(path, newline="") as fh:
                rows = list(csv.DictReader(fh))
            self.assertEqual([(r["block"], r["block_idx"], r["part"]) for r in rows],
                             [("MANUAL", "2", "1"), ("MANUAL", "2", "2"), ("AUTOMATION1", "3", "1")])
            self.assertEqual(list(rows[0]), list(et.ET_BLOCK_FIELDS))
            self.assertEqual({r["pilot"] for r in rows}, {"1"})
            self.assertEqual([r["edf_host_name"][0] for r in rows], ["A", "B", "C"])
            self.assertTrue(all(r["edf_transfer_status"] == "simulated_asc" for r in rows))
            self.assertEqual([os.path.basename(r["edf_local_path"]) for r in rows],
                             [f"results_p007_20270301_101500_PILOT_b02_MANUAL_P{k}.asc" for k in (1, 2)] +
                             ["results_p007_20270301_101500_PILOT_b03_AUTOMATION1_P1.asc"])
            self.assertTrue(all(os.path.exists(r["edf_local_path"]) for r in rows))
        msgs = [line for _, line in tracker.messages]
        self.assertIn("BLOCK_START MANUAL 2 PART 1", msgs)
        self.assertIn("BLOCK_START MANUAL 2 PART 2", msgs)
        self.assertIn("BLOCK_END AUTOMATION1 3 PART 1", msgs)

    def test_none_mode_records_no_gaze(self):
        screen, fonts = setup_display(1280, 720)
        tracker = et.make_tracker("none")
        tracker.open_session(screen.get_size(), task.et_geometry())
        state = {"calibrated": False, "rows": []}
        with tempfile.TemporaryDirectory() as td:
            started = task.et_start_block(tracker, state, screen, types_clock(), fonts, 7, "20270301_101500", 1,
                                          "CALIBRATION", td)
            row = task.et_end_block(tracker, state, 7, "20270301_101500", False, 1, "CALIBRATION", started, td)
        self.assertEqual((row["et_mode"], row["edf_transfer_status"]), ("none", "no_tracker"))


class SessionFlowTests(unittest.TestCase):
    """run_session_blocks with stubbed trials and screens: the order of screens, tracker calls and trials."""

    def tearDown(self):
        reset_geometry()

    def run_flow(self, parts, pilot=True, mode="simulated"):
        screen, fonts = setup_display(1280, 720)
        timing = VsyncFakeTiming()
        events = []
        tracker = (et.make_tracker("none", clock_fn=timing.now) if mode == "none" else
                   et.SimulatedTracker(timing.now, lambda s: setattr(timing, "t", timing.t + s), write_asc=False))
        tracker.open_session(screen.get_size(), task.et_geometry())
        for call in ("open_block_file", "calibrate", "drift_check"):
            original = getattr(tracker, call)
            def wrapped(*a, _original=original, _call=call, **k):
                events.append((_call, os.path.basename(a[1]) if _call == "open_block_file" else None))
                return _original(*a, **k)
            setattr(tracker, call, wrapped)
        state = {"calibrated": False, "rows": []}

        def trial(*args, tracker=None, et_context=None, **kw):
            events.append(("trial", et_context["block"], et_context["part"], et_context["block_trial_idx"], tracker.mode,
                           et_context["trialid"]))
            return {"block": et_context["block"], "correct": True}

        def screen_event(name):
            return lambda *a, **k: events.append((name,))

        def state_for(cfg, *a, **k):
            return dict(difficulty_mode="staircase" if cfg["name"] == "CALIBRATION" else "fixed_delta",
                        deltas_realised=[], delta_mean=.03, delta_step_up_setting=.04, burnin_trials=0,
                        summary_last_n=1)

        with tempfile.TemporaryDirectory() as td, ExitStack() as stack:
            for name, value in (("run_single_trial", trial), ("prepare_block_state", state_for),
                                ("show_block_intro", lambda screen, clock, fonts, cfg, *k: events.append(
                                    ("intro", cfg["name"], cfg["PART"]))),
                                ("show_break_screen", screen_event("break")),
                                ("run_et_experimenter_screen", screen_event("experimenter")),
                                ("run_et_operator_screen", lambda *a, **k: events.append(("operator",)) or "continue"),
                                ("show_block_complete_screen", screen_event("complete")),
                                ("run_post_block_measures", screen_event("post_block")),
                                ("write_delta_summary", lambda **k: (.03, .004, "")),
                                ("write_csv_rows", lambda *a: None), ("save_combined_outputs", lambda *a: None)):
                stack.enter_context(patch.object(task, name, value))
            task.run_session_blocks(screen, types_clock(), None, (0, 0), fonts, task.key_mapping_for_participant(2),
                                    timing, tracker, state, parts, 2, "20270301_101500_PILOT", pilot, td, 0,
                                    (None, None, None))
        return events, state

    def test_calibration_untracked_then_tracked_parts_with_a_break(self):
        parts = task.build_blocks_for_participant(2, pilot=True)
        order = [b["name"] for b in parts if b["PART"] == 1][1:]
        events, state = self.run_flow(parts)
        trials = [e for e in events if e[0] == "trial"]
        self.assertEqual(len(trials), 40 + 3 * 40)
        self.assertEqual({e[4] for e in trials if e[1] == "CALIBRATION"}, {"none"})         # untracked staircase
        self.assertEqual({e[4] for e in trials if e[1] != "CALIBRATION"}, {"simulated"})
        tracker_calls = [i for i, e in enumerate(events) if e[0] in ("open_block_file", "calibrate", "drift_check")]
        last_cal = max(i for i, e in enumerate(events) if e[0] == "trial" and e[1] == "CALIBRATION")
        self.assertGreater(min(tracker_calls), last_cal)                        # no EDF or set-up in CALIBRATION
        # condensed flow: every run of trials as one entry
        flow, seen = [], None
        for e in events:
            key = e[:3] if e[0] == "trial" else e
            if key != seen:
                flow.append(key)
                seen = key
        first = f"results_p002_20270301_101500_PILOT_b02_{order[0]}_P1.edf"
        expected = [("intro", "CALIBRATION", 1), ("trial", "CALIBRATION", 1), ("complete",), ("post_block",)]
        for k, name in enumerate(order, start=2):
            stem = f"results_p002_20270301_101500_PILOT_b{k:02d}_{name}"
            # the wait screen comes before the EDF is opened, so quitting there leaves no empty EDF
            expected += [("intro", name, 1)] + ([("experimenter",)] if name == order[0] else [])
            expected += [("open_block_file", f"{stem}_P1.edf")]
            expected += [("calibrate", None)] if name == order[0] else [("operator",)]
            expected += [("drift_check", None), ("trial", name, 1), ("break",),
                         ("open_block_file", f"{stem}_P2.edf"), ("operator",), ("drift_check", None),
                         ("trial", name, 2), ("complete",), ("post_block",)]
        self.assertEqual(flow, expected)
        self.assertEqual(next(e for e in events if e[0] == "open_block_file"), ("open_block_file", first))
        self.assertEqual([(r["block"], r["part"]) for r in state["rows"]], [(n, k) for n in order for k in (1, 2)])
        main = [e for e in trials if e[1] == order[0]]
        self.assertEqual([e[3] for e in main], list(range(1, 41)))                           # block_trial_idx 1..40
        self.assertEqual(main[20][5], "B2P2T1")

    def test_resuming_at_part_2_shows_the_block_intro_and_calibrates(self):
        parts = task.select_single_block("AUTOMATION1", 2, pilot=True, part=2)
        events, state = self.run_flow(parts)
        names = [e[0] for e in events if e[0] != "trial"]
        self.assertEqual(names, ["intro", "experimenter", "open_block_file", "calibrate", "drift_check", "complete",
                                 "post_block"])
        self.assertEqual([e[3] for e in events if e[0] == "trial"], list(range(21, 41)))
        self.assertEqual([r["part"] for r in state["rows"]], [2])

    def test_no_experimenter_screen_without_a_tracker_set_up(self):
        for parts, mode in ((task.select_single_block("CALIBRATION", 2, pilot=True), "simulated"),
                            (task.build_blocks_for_participant(2, pilot=True), "none")):
            with self.subTest(mode=mode):
                events, _ = self.run_flow(parts, mode=mode)
                names = {e[0] for e in events}
                self.assertIn("trial", names)
                self.assertFalse(names & {"experimenter", "operator", "calibrate", "drift_check"}, names)


class ExperimenterScreenTests(unittest.TestCase):
    """run_et_experimenter_screen: only Enter continues, and only once the screen is showing."""

    def tearDown(self):
        reset_geometry()

    def run_screen(self, polls):
        """polls: the keys returned by each pygame.event.get() (the first is the queue before the screen)."""
        screen, fonts = setup_display(1280, 720)
        polls, log = [list(p) for p in polls], []

        def get(*a, **k):
            log.append(polls.pop(0))            # IndexError: still waiting after the last poll
            return [pygame.event.Event(pygame.KEYDOWN, key=key, mod=mod, unicode="") for key, mod in log[-1]]
        with patch.object(pygame.event, "get", side_effect=get), \
                patch.object(pygame.display, "flip", side_effect=lambda: log.append("flip")):
            task.run_et_experimenter_screen(screen, types_clock(), fonts["body"])
        return log, polls

    def test_only_enter_continues(self):
        ignored = [[(k, 0)] for k in (pygame.K_d, pygame.K_j, pygame.K_SPACE, pygame.K_c, pygame.K_q,
                                      pygame.K_ESCAPE)]
        for enter in (pygame.K_RETURN, pygame.K_KP_ENTER):
            log, left = self.run_screen([[]] + ignored + [[], [(enter, 0)], []])
            self.assertEqual(left, [[]])                                    # returned at Enter, not before
        with self.assertRaises(IndexError):
            self.run_screen([[]] + ignored)                                 # never Enter: never continues

    def test_keys_queued_before_the_screen_are_dropped(self):
        log, left = self.run_screen([[(pygame.K_RETURN, 0), (pygame.K_d, 0)], [], [(pygame.K_RETURN, 0)]])
        self.assertEqual(left, [])
        self.assertEqual(log[0], "flip")                                    # showing before the queue is emptied

    def test_hard_quit_works(self):
        quit_key = (pygame.K_q, pygame.KMOD_LALT)
        for polls in ([[quit_key]], [[], [(pygame.K_d, 0)], [quit_key]]):
            with patch.object(task, "quit_clean", side_effect=SystemExit), self.assertRaises(SystemExit):
                self.run_screen(polls)


def types_clock():
    class C:
        def tick(self, *a):
            return 0
    return C()


if __name__ == "__main__":
    unittest.main()
