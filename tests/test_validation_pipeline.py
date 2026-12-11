"""Whole validation chain on pilot-size simulated sessions (subprocess; dummy driver;
simulated eye tracker): task -> ground truth -> tracker-message timing and placement
checks -> collate_data.R -> validate_collated_data.R -> DMC preparer / check -> linear
models -> gaze measures on the simulated ASC files vs the tracker's true measures.
Participant 12 is hard-quit mid-block and resumed with --block launches.
Also checks that the collation and validators reject bad data and that the exported
design tables are current.
"""

import csv
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ.setdefault("SDL_VIDEODRIVER", "dummy")
os.environ.setdefault("SDL_AUDIODRIVER", "dummy")
ROOT = Path(__file__).resolve().parents[1]
for path in (ROOT / "python", ROOT / "tests", ROOT / "analysis"):
    if str(path) not in sys.path:
        sys.path.insert(0, str(path))
RSCRIPT = shutil.which("Rscript")
PARTICIPANTS = (2, 12)


class DesignTablesTests(unittest.TestCase):
    def test_exported_design_tables_are_current(self):
        import export_design_tables as ex
        self.assertEqual(ex.TABLE_PATH.read_text(), ex.counterbalance_csv(),
                         "run python analysis/export_design_tables.py")
        self.assertEqual(ex.CONSTANTS_PATH.read_text(), ex.constants_json(),
                         "run python analysis/export_design_tables.py")


def read_rows(path):
    with Path(path).open(newline="") as f:
        return list(csv.DictReader(f))


def write_rows(path, rows):
    with Path(path).open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        w.writerows(rows)


@unittest.skipUnless(RSCRIPT, "Rscript required for the collation/analysis chain")
class PilotChainTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory()
        cls.out = Path(cls.td.name) / "sim"
        env = dict(os.environ, SDL_VIDEODRIVER="dummy", SDL_AUDIODRIVER="dummy")
        cls.proc = subprocess.run(
            [sys.executable, str(ROOT / "tests" / "simulate_sessions.py"), "--pilot", "--participants",
             *map(str, PARTICIPANTS), "--seed", "11", "--outdir", str(cls.out)],
            cwd=str(ROOT), env=env, capture_output=True, text=True, timeout=900)
        cls.report = json.loads((cls.out / "simulation_report.json").read_text())

    @classmethod
    def tearDownClass(cls):
        cls.td.cleanup()

    def rscript(self, *args):
        return subprocess.run([RSCRIPT, *map(str, args)], cwd=str(ROOT), capture_output=True, text=True, timeout=300)

    def validate(self, data_dir, *flags):
        return self.rscript(ROOT / "tests" / "validate_collated_data.R", data_dir, *flags)

    def test_simulated_sessions_pass_whole_chain(self):
        self.assertEqual(self.proc.returncode, 0, self.proc.stdout[-4000:] + self.proc.stderr[-4000:])
        r = self.report
        self.assertTrue(r["passed"], r["problems"][:10])
        self.assertEqual(r["checks"]["rows"], 100 * len(PARTICIPANTS))
        self.assertEqual(r["checks"].get("mismatches", 0), 0)
        self.assertEqual(r["checks"]["unexpected_rows"], 0)
        self.assertEqual(r["checks"]["aborted_not_exported"], 3)      # trials 1-3 of the quit block
        import simulate_sessions as sim
        for label in sim.EDGE_RATES:
            self.assertGreaterEqual(r["checks"][label], sim.MIN_PER_LABEL, label)
        self.assertEqual(r["checks"]["deadline_eps_retrieved_after_deadline"], r["checks"]["deadline_minus_eps"])
        steps = {s["step"]: s for s in r["steps"]}
        for step, marker in (("collate", "trials:"), ("validate_collated_data", "VALIDATION PASS"),
                             ("prepare_dmc_trials", "[DMC PREP PASS]"), ("check_dmc_input", "DMC INPUT PASS"),
                             ("check_linear_models", "LINEAR MODEL CHECK PASS"), ("gaze_measures", "[GAZE] PASS")):
            self.assertEqual(steps[step]["returncode"], 0, (step, steps[step]["output_tail"][-3000:]))
            self.assertIn(marker, steps[step]["output_tail"], step)
        self.assertIn("0 mismatches", steps["gaze_measures"]["output_tail"])
        self.assertIn("started but not exported", steps["validate_collated_data"]["output_tail"])
        lum = r["stim_lum_diff_pct_by_stimulus"]
        self.assertLess(lum["BLACK"]["max_pct"], 0)
        self.assertGreater(lum["WHITE"]["min_pct"], 0)

    def test_tracker_message_timing_and_placement(self):
        tm = self.report["tracker_messages"]
        self.assertEqual(tm["failures"], 0)
        n = 100 * len(PARTICIPANTS)
        for word in ("STIM_ONSET", "FIXATION_ONSET", "FEEDBACK_ONSET"):
            self.assertEqual(tm["by_event"][word]["n"], n, word)
            self.assertLess(tm["by_event"][word]["max_abs_err_ms"], 1.05, word)
        self.assertEqual(tm["by_event"]["RESPONSE"]["n"] + tm["by_event"].get("TIMEOUT", {"n": 0})["n"], n)
        self.assertLess(tm["by_event"]["et_onset_tracker_ms"]["max_abs_err_ms"], 0.1)
        placement = self.report["placement"]
        self.assertEqual(set(placement), {"p2:only", "p12:first", "p12:resumed_AUTOMATION1", "p12:resumed_MANUAL"})
        for name, p in placement.items():
            self.assertEqual(p["violations"], 0, name)
            self.assertGreater(p["min_clearance_ms"], 0, name)
            self.assertEqual(p["calls"]["start_recording"], p["calls"]["stop_recording"], name)
        self.assertEqual(placement["p2:only"]["n_windows"], 100)
        self.assertEqual(placement["p2:only"]["calls"]["start_recording"], 100)

    def test_comparator_detects_a_2ns_rt_error(self):
        import simulate_sessions as sim
        truth = sim.load_ground_truth(self.out / "ground_truth.csv")
        rows = sim.output_rows(self.out)
        problems, checked, _ = sim.compare(truth, rows)
        self.assertEqual(problems, [])
        g = next(g for g in truth if g["exported"] and g["expected_response"] != "TIMEOUT")
        key = (g["participant_id"], g["run_timestamp"], g["block"], g["trial"])
        rows[key] = dict(rows[key], rt_s=repr(float(rows[key]["rt_s"]) + 2e-9))
        problems, checked, _ = sim.compare(truth, rows)
        self.assertTrue(problems and all("rt_s" in p for p in problems), problems)

    def corrupted(self, mutate, name="data_virus_all.csv"):
        dest = Path(self.td.name) / f"bad_{mutate.__name__}"
        shutil.copytree(self.out / "data", dest)
        rows = read_rows(dest / name)
        mutate(rows)
        write_rows(dest / name, rows)
        return dest

    def test_validator_requires_vsync_unless_dummy_allowed(self):
        run = self.validate(self.out / "data", "--expect-pilot")
        self.assertEqual(run.returncode, 1)
        self.assertIn("FAIL  display_sync in {vsync_verified}", run.stdout)

    def test_validator_rejects_corrupted_rows(self):
        def first(rows, **cond):
            return next(r for r in rows if all(r[k] == v for k, v in cond.items()) and r["response"] != "TIMEOUT")

        def shift_rt(rows):
            r = first(rows)
            r["rt_s"] = repr(float(r["rt_s"]) + 1e-6)

        def wrong_correct(rows):
            r = first(rows)
            r["correct"] = "FALSE" if r["correct"] == "TRUE" else "TRUE"

        def drop_trial(rows):
            del rows[50]

        def overlapping_aoi(rows):
            rows[60]["aoi_aid_y"] = str(float(rows[60]["aoi_aid_y"]) + 60)

        def message_in_window(rows):
            rows[70]["et_n_msgs_in_window"] = "2"

        def staircase_step(rows):
            r = first(rows, block="CALIBRATION", trial="12")
            r["delta_stair_mean"] = repr(float(r["delta_stair_mean"]) + 0.001)

        def aid_schedule(rows):
            r = first(rows, block="AUTOMATION1", aid_correct="TRUE")
            r["aid_label"] = "WHITE" if r["aid_label"] == "BLACK" else "BLACK"
            r["aid_correct"] = "FALSE"

        def luminance(rows):
            rows[80]["stim_lum_diff_pct"] = str(float(rows[80]["stim_lum_diff_pct"]) + 0.5)

        def label_on_dish(rows):
            rows[90]["aoi_resp_d_y"] = str(float(rows[90]["aoi_resp_d_y"]) - 150)

        def default_calibration_area(blocks):     # data_virus_tracker_blocks.csv
            for b in blocks:
                b["calibration_area_proportion"] = b["validation_area_proportion"] = "0.88 0.83"

        for mutate, expect in ((shift_rt, "rt_s == response_timestamp_s - stimulus_onset_s"),
                               (wrong_correct, "correct == (response == stimulus)"),
                               (drop_trial, "global_trial contiguous"),
                               (overlapping_aoi, "padded AID and STIM never overlap"),
                               (message_in_window, "one message (STIM_ONSET) inside each response window"),
                               (staircase_step, "staircase replayed exactly"),
                               (aid_schedule, "aid-correct count == round(n x accuracy)"),
                               (luminance, "stim_lum_diff_pct == 100 x (stim_mean_lum / lum_ref_5050 - 1)"),
                               (label_on_dish, "padded STIM and RESP_D never overlap"),
                               (default_calibration_area, "calibration target rows reach every AOI centre, at least 1 deg inside the screen edge")):
            name = "data_virus_tracker_blocks.csv" if mutate is default_calibration_area else "data_virus_all.csv"
            run = self.validate(self.corrupted(mutate, name), "--allow-dummy-display", "--expect-pilot")
            self.assertEqual(run.returncode, 1, mutate.__name__)
            failed = [line for line in run.stdout.splitlines() if line.startswith("  FAIL  ")]
            self.assertTrue(any(expect in line for line in failed), (mutate.__name__, failed))

    def test_validator_requires_eyelink_on_real_data(self):
        dest = Path(self.td.name) / "as_real"
        shutil.copytree(self.out / "data", dest)
        rows = read_rows(dest / "data_virus_all.csv")
        for r in rows:
            r["pilot"] = "0"
        write_rows(dest / "data_virus_all.csv", rows)
        run = self.validate(dest, "--allow-dummy-display")
        self.assertEqual(run.returncode, 1)
        self.assertIn("FAIL  et_mode == eyelink on every non-pilot row", run.stdout)
        run = self.validate(dest, "--allow-dummy-display", "--allow-no-eyetracker")
        self.assertNotIn("FAIL  et_mode == eyelink", run.stdout)

    def test_collation_skips_pilots_and_refuses_duplicate_blocks(self):
        run = self.rscript(ROOT / "collate_data.R", self.out / "output", Path(self.td.name) / "no_pilot")
        self.assertNotEqual(run.returncode, 0)
        self.assertIn("Skipping", run.stderr)
        dup = Path(self.td.name) / "dup_output"
        shutil.copytree(self.out / "output", dup)
        resumed = sorted({p.name.split("_")[2] + "_" + p.name.split("_")[3]
                          for p in dup.glob("results_p012_*_EYETRACKING.csv")})[1]      # a resumed launch
        new = resumed[:-4] + "5959"
        for p in list(dup.glob(f"*_p012_{resumed}_*")):
            target = dup / p.name.replace(resumed, new)
            if p.suffix == ".csv":
                target.write_text(p.read_text().replace(resumed, new))
        run = self.rscript(ROOT / "collate_data.R", dup, Path(self.td.name) / "dup_data", "--include-pilot")
        self.assertNotEqual(run.returncode, 0)
        self.assertIn("Block recorded in more than one launch", run.stderr)

    def test_collation_copies_exported_text(self):
        """data_virus_all.csv holds every exported column as written (logicals as TRUE/FALSE), so timing
        precision survives; data_virus.csv is a subset of the same rows."""
        exported = {}
        for path in (self.out / "output").glob("results_p*_b00_ALL.csv"):
            for r in read_rows(path):
                exported[(r["participant_id"], r["block"], r["trial"])] = r
        collated = read_rows(self.out / "data" / "data_virus_all.csv")
        self.assertEqual(len(collated), len(exported))
        logical = {"keymap_flip", "aid_correct", "correct"}
        for after in collated:
            before = exported[(after["participant_id"], after["block"], after["trial"])]
            self.assertEqual(list(after), list(before))
            for k, v in before.items():
                self.assertEqual(after[k], v.upper() if k in logical else v, k)
        subset = read_rows(self.out / "data" / "data_virus.csv")
        self.assertEqual([(r["participant_id"], r["global_trial"], r["rt_s"], r["et_trialid"]) for r in subset],
                         [(r["participant_id"], r["global_trial"], r["rt_s"], r["et_trialid"]) for r in collated])

    def test_dmc_preparer_refuses_pilot_without_flag(self):
        run = subprocess.run([sys.executable, str(ROOT / "analysis" / "prepare_dmc_trials.py"), "--data",
                              str(self.out / "data"), "--out", str(Path(self.td.name) / "dmc_noflag")],
                             capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 1)
        self.assertIn("--include-pilot", run.stderr)

    def test_output_files(self):
        out = self.out / "output"
        self.assertEqual(len(list(out.glob("results_p002_*_PILOT_DISPLAY_CHECK.csv"))), 1)
        self.assertEqual(len(list(out.glob("results_p012_*_PILOT_EYETRACKING.csv"))), 3)    # first + 2 resumed
        self.assertEqual(len(list(out.glob("results_p002_*_PILOT_b0[1-4]_*.asc"))), 4)
        self.assertEqual(len(list(out.glob("results_p012_*_PILOT_b0[1-4]_*.asc"))), 5)      # incl. the quit block
        blocks = read_rows(self.out / "data" / "data_virus_tracker_blocks.csv")
        self.assertEqual(len(blocks), 9)
        self.assertEqual(len(read_rows(self.out / "ground_truth.csv")), 203)
        self.assertEqual(len(read_rows(self.out / "gaze_truth.csv")), 204)    # + the quit trial's recording
        manifest = read_rows(self.out / "data" / "input_manifest.csv")
        self.assertEqual(sum(m["kind"] == "eye_data" for m in manifest), 9)


if __name__ == "__main__":
    unittest.main()
