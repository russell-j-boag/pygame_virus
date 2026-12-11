"""Eye-tracking virus design: exact schedules, counterbalancing (original allocation),
pilot scaling and single-block runs.

No native input, no real windows (SDL dummy driver) and no study outputs are
touched (all writes go to temp dirs).
"""

import csv
import itertools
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
import virus_task as task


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
            self.assertEqual(blocks[name]["AID_TRANSPARENCY"], "none")
        self.assertEqual(blocks["AUTOMATION1"]["AID_ACCURACY"], .95)
        self.assertEqual(blocks["AUTOMATION2"]["AID_ACCURACY"], .65)
        self.assertEqual(task.TRIAL_DEADLINE_MS, 10000)
        self.assertEqual(task.CALIB_SUMMARY_LAST_N, 150)
        self.assertEqual(task.BURNIN_TRIALS, 50)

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
            self.assertEqual([b["name"] for b in task.build_blocks_for_participant(pid)],
                             ["CALIBRATION", *order])
            self.assertEqual(a, task.counterbalance_allocation_for_participant(pid + 12))
        with self.assertRaises(ValueError):
            task.counterbalance_allocation_for_participant(0)

    def test_blocks_carry_session_position_and_allocation(self):
        blocks = task.build_blocks_for_participant(9)
        a = task.counterbalance_allocation_for_participant(9)
        self.assertEqual([b["SESSION_IDX"] for b in blocks], [1, 2, 3, 4])
        for b in blocks:
            self.assertEqual(b["COUNTERBALANCE_ROW"], 9)
            self.assertEqual(b["CONDITION_ORDER_IDX"], a["condition_order_idx"])
            self.assertEqual(b["BLOCK_ORDER"], "|".join(a["block_order"]))


class PilotAndSingleBlockTests(unittest.TestCase):
    def test_pilot_scaling(self):
        pilot = task.build_blocks_for_participant(1, pilot=True)
        self.assertEqual([b["N_TRIALS"] for b in pilot], [40, 20, 20, 20])
        self.assertTrue(all(b["PILOT"] for b in pilot))
        self.assertEqual(pilot[0]["BURNIN_TRIALS"], 10)
        self.assertEqual(pilot[0]["CALIB_SUMMARY_LAST_N"], 20)
        full = task.build_blocks_for_participant(1)
        self.assertEqual([b["N_TRIALS"] for b in full], [300, 200, 200, 200])
        self.assertFalse(any(b["PILOT"] for b in full))

    def test_cli(self):
        args = task.parse_cli_args(["--block", "automation2", "--pilot"])
        self.assertEqual((args.block, args.pilot), ("AUTOMATION2", True))
        with self.assertRaises(SystemExit):
            task.parse_cli_args(["--block", "RUN01"])

    def test_single_block_keeps_session_position_and_global_trial_offset(self):
        for pid in (1, 4, 11):
            session = task.build_blocks_for_participant(pid)
            for idx, block in enumerate(session):
                one = task.select_single_block(block["name"], pid)
                self.assertEqual(len(one), 1)
                self.assertEqual(one[0]["SESSION_IDX"], idx + 1)
                self.assertEqual(task.session_trial_offset(pid, block["name"]),
                                 sum(b["N_TRIALS"] for b in session[:idx]))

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


if __name__ == "__main__":
    unittest.main()
