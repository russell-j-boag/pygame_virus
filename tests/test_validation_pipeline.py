"""Whole validation chain on pilot-size simulated sessions (subprocess; dummy driver;
simulated eye tracker): task -> ground truth -> tracker-message timing and placement
checks -> collate_data.R -> validate_collated_data.R -> DMC preparer / check -> linear
models -> gaze measures on the simulated ASC files vs the tracker's true measures.
Participant 12 is hard-quit in part 2 of their first condition and resumed with
--block X --part 2, then one --block launch per remaining condition. CALIBRATION is
not eye-tracked; every condition part has its own EDF.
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
N_PILOT = 40 + 3 * 2 * 20            # pilot session: calibration + two 20-trial parts per condition
N_TRACKED = 3 * 2 * 20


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


class QuitAtExperimenterScreenTests(unittest.TestCase):
    def test_quit_keeps_the_staircase_and_leaves_no_edf(self):
        """Alt+Q on the wait screen (the real run_experiment): the staircase's files and delta are complete, no EDF was
        opened, and one --block launch per condition then completes a session that passes collation and validation."""
        import contextlib
        import io
        import random
        import pygame
        import simulate_sessions as sim
        pygame.init()
        self.addCleanup(pygame.init)                 # the hard quit closes pygame
        random.seed(11)
        with tempfile.TemporaryDirectory() as td, contextlib.redirect_stdout(io.StringIO()):
            out = Path(td) / "output"
            out.mkdir()
            session = sim.SessionSimulator(sim.Participant.make(5, 11), Path(td), True, 11)
            session.run_launch(["--pilot"], "20270301_080000", "quit", quit_at_experimenter_screen=True)
            self.assertEqual([s[1] for s in session.screens], ["experimenter"])
            self.assertEqual({c[0] for c in session.trackers["quit"].blocking_log}, {"open_session"})
            stem = "p005_20270301_080000_PILOT"
            files = {p.name for p in out.iterdir()}
            self.assertEqual({f for f in files if f.endswith((".asc", ".edf")) or "EYETRACKING" in f}, set())
            self.assertLessEqual({f"results_{stem}_b01_CALIBRATION.csv", f"delta_{stem}_b01_CALIBRATION.csv",
                                  f"results_{stem}_b00_ALL.csv", f"results_{stem}_b00_POSTBLOCK_SLIDERS_ALL.csv"}, files)
            self.assertEqual([len(read_rows(out / f"results_{stem}_{name}.csv"))
                              for name in ("b01_CALIBRATION", "b00_ALL")], [40, 40])
            delta = read_rows(out / f"delta_{stem}_b01_CALIBRATION.csv")[0]

            conditions = list(dict.fromkeys(b["name"] for b in session.blocks[1:]))
            for k, name in enumerate(conditions):
                session.run_launch(["--pilot", "--block", name], f"20270301_08{k + 1}000", name)
            problems, _, _ = sim.compare(session.gt, sim.output_rows(Path(td)))
            self.assertEqual(problems, [])
            resumed = read_rows(out / f"results_p005_20270301_081000_PILOT_b02_{conditions[0]}_P1.csv")
            self.assertEqual({float(r["delta_fixed_mean"]) for r in resumed}, {float(delta["delta_block_mean"])})
            if RSCRIPT:
                data = Path(td) / "data"
                for args in (("collate_data.R", out, data, "--include-pilot"),
                             ("tests/validate_collated_data.R", data, "--allow-dummy-display", "--allow-no-eyetracker",
                              "--expect-participants", "1", "--expect-pilot")):
                    proc = subprocess.run([RSCRIPT, *map(str, args)], cwd=str(ROOT), capture_output=True, text=True,
                                          timeout=300)
                    self.assertEqual(proc.returncode, 0, proc.stdout[-3000:] + proc.stderr[-2000:])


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
        self.assertEqual(r["checks"]["rows"], N_PILOT * len(PARTICIPANTS))
        self.assertEqual(r["checks"]["tracked_rows"], N_TRACKED * len(PARTICIPANTS))
        self.assertEqual(r["checks"]["untracked_rows"], 40 * len(PARTICIPANTS))        # CALIBRATION: et_mode none
        self.assertEqual(r["checks"].get("mismatches", 0), 0)
        self.assertEqual(r["checks"]["unexpected_rows"], 0)
        self.assertEqual(r["checks"]["aborted_not_exported"], 3)      # trials 1-3 of the quit part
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
        n = N_TRACKED * len(PARTICIPANTS)                              # nothing sent in CALIBRATION
        for word in ("STIM_ONSET", "FIXATION_ONSET", "FEEDBACK_ONSET"):
            self.assertEqual(tm["by_event"][word]["n"], n, word)
            self.assertLess(tm["by_event"][word]["max_abs_err_ms"], 1.05, word)
        self.assertEqual(tm["by_event"]["RESPONSE"]["n"] + tm["by_event"].get("TIMEOUT", {"n": 0})["n"], n)
        self.assertLess(tm["by_event"]["et_onset_tracker_ms"]["max_abs_err_ms"], 0.1)
        placement = self.report["placement"]
        self.assertEqual(set(placement), {"p2:only", "p12:first", "p12:resumed_AUTOMATION2_part2",
                                          "p12:resumed_AUTOMATION1", "p12:resumed_MANUAL"})
        for name, p in placement.items():
            self.assertEqual(p["violations"], 0, name)
            self.assertGreater(p["min_clearance_ms"], 0, name)
            self.assertEqual(p["calls"]["start_recording"], p["calls"]["stop_recording"], name)
        self.assertEqual(placement["p2:only"]["n_windows"], N_PILOT)
        self.assertEqual(placement["p2:only"]["calls"]["start_recording"], N_TRACKED)

    def test_first_set_up_at_part_1_of_the_first_condition(self):
        """No tracker call during CALIBRATION; the first calibration opens the first condition's part 1; one EDF
        per part; a BREAK between the two parts of every condition run in one launch."""
        setup = self.report["tracker_setup"]
        self.assertEqual({k: (v["calibration_trials"], v["tracked_parts"], v["edfs_opened"], v["breaks"])
                          for k, v in setup.items()},
                         {"p2:only": (40, 6, 6, 3), "p12:first": (40, 2, 2, 1),
                          "p12:resumed_AUTOMATION2_part2": (0, 1, 1, 0), "p12:resumed_AUTOMATION1": (0, 2, 2, 1),
                          "p12:resumed_MANUAL": (0, 2, 2, 1)})
        self.assertTrue(all(v["first_calls"] == ["open_block_file", "calibrate"] for v in setup.values()))
        self.assertEqual({v["experimenter_screens"] for v in setup.values()}, {1})     # once per launch

    def test_comparator_detects_a_2ns_rt_error(self):
        import simulate_sessions as sim
        truth = sim.load_ground_truth(self.out / "ground_truth.csv")
        rows = sim.output_rows(self.out)
        problems, checked, _ = sim.compare(truth, rows)
        self.assertEqual(problems, [])
        g = next(g for g in truth if g["exported"] and g["expected_response"] != "TIMEOUT")
        key = (g["participant_id"], g["run_timestamp"], g["block"], g["part"], g["trial"])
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

        def tracked_calibration(rows):
            r = first(rows, block="CALIBRATION")
            r["et_mode"], r["edf_file"], r["et_trialid"] = "simulated", "x_b01_CALIBRATION.asc", "B1P1T1"

        def swapped_parts(rows):                  # parts of a condition out of order
            for r in rows:
                if r["participant_id"] == "2" and r["block"] == "MANUAL":
                    r["part"] = "2" if r["part"] == "1" else "1"

        def shifted_block_trial(rows):
            r = first(rows, block="MANUAL", part="2")
            r["block_trial_idx"] = str(int(r["block_trial_idx"]) + 1)

        def error_moved_to_other_part(rows):      # condition total still exact, parts not
            a = first(rows, block="AUTOMATION2", part="1", aid_correct="TRUE", stimulus="BLACK")
            b = first(rows, block="AUTOMATION2", part="2", aid_correct="FALSE", stimulus="BLACK",
                      participant_id=a["participant_id"])
            for r, correct in ((a, "FALSE"), (b, "TRUE")):
                r["aid_correct"] = correct
                r["aid_label"] = r["stimulus"] if correct == "TRUE" else ("WHITE" if r["stimulus"] == "BLACK"
                                                                          else "BLACK")

        def calibration_edf(blocks):              # data_virus_tracker_blocks.csv
            blocks.append(dict(blocks[0], block="CALIBRATION", block_idx="1", part="1", edf_host_name="Z0000000"))

        def missing_part_edf(blocks):             # data_virus_tracker_blocks.csv
            del blocks[next(i for i, b in enumerate(blocks) if b["part"] == "2")]

        for mutate, expect in ((shift_rt, "rt_s == response_timestamp_s - stimulus_onset_s"),
                               (wrong_correct, "correct == (response == stimulus)"),
                               (drop_trial, "global_trial contiguous"),
                               (overlapping_aoi, "padded AID and STIM never overlap"),
                               (message_in_window, "one message (STIM_ONSET) inside each response window"),
                               (staircase_step, "staircase replayed exactly"),
                               (aid_schedule, "aid-correct count == round(n x accuracy)"),
                               (luminance, "stim_lum_diff_pct == 100 x (stim_mean_lum / lum_ref_5050 - 1)"),
                               (label_on_dish, "padded STIM and RESP_D never overlap"),
                               (default_calibration_area, "calibration target rows reach every AOI centre, at least 1 deg inside the screen edge"),
                               (tracked_calibration, "CALIBRATION not eye-tracked"),
                               (swapped_parts, "part sequence"),
                               (shifted_block_trial, "block_trial_idx 1..40"),
                               (error_moved_to_other_part, "in every aided part"),
                               (calibration_edf, "no tracker-block row (EDF) for CALIBRATION"),
                               (missing_part_edf, "one tracker-block row (EDF) per exported part")):
            name = "data_virus_tracker_blocks.csv" if mutate in (default_calibration_area, calibration_edf,
                                                                 missing_part_edf) else "data_virus_all.csv"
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
        self.assertIn("FAIL  et_mode == eyelink on every non-pilot condition row", run.stdout)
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
        self.assertIn("Block part recorded in more than one launch", run.stderr)

    def test_collation_copies_exported_text(self):
        """data_virus_all.csv holds every exported column as written (logicals as TRUE/FALSE), so timing
        precision survives; data_virus.csv is a subset of the same rows."""
        exported = {}
        for path in (self.out / "output").glob("results_p*_b00_ALL.csv"):
            for r in read_rows(path):
                exported[(r["participant_id"], r["block"], r["part"], r["trial"])] = r
        collated = read_rows(self.out / "data" / "data_virus_all.csv")
        self.assertEqual(len(collated), len(exported))
        logical = {"keymap_flip", "aid_correct", "correct"}
        for after in collated:
            before = exported[(after["participant_id"], after["block"], after["part"], after["trial"])]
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
        self.assertEqual(len(list(out.glob("results_p012_*_PILOT_EYETRACKING.csv"))), 4)    # first + 3 resumed
        self.assertEqual(len(list(out.glob("results_p00[12]*_b01_CALIBRATION*.asc"))), 0)   # no EDF for CALIBRATION
        # One trial file and one ASC per part, tagged _P1 / _P2.
        self.assertEqual(sorted(p.name.split("_PILOT_")[1] for p in out.glob("results_p002_*_PILOT_b0[2-4]_*.asc")),
                         [f"b0{k}_{name}_P{part}.asc" for k, name in ((2, "MANUAL"), (3, "AUTOMATION2"),
                                                                       (4, "AUTOMATION1")) for part in (1, 2)])
        self.assertEqual(len(list(out.glob("results_p002_*_PILOT_b0[2-4]_*_P[12].csv"))), 6)
        self.assertEqual(len(list(out.glob("results_p012_*_PILOT_b0[2-4]_*.asc"))), 7)      # incl. the quit part
        self.assertEqual(len(list(out.glob("results_p002_*_PILOT_b0[1-4]_*_POSTBLOCK_SLIDERS.csv"))), 4)
        blocks = read_rows(self.out / "data" / "data_virus_tracker_blocks.csv")
        self.assertEqual(len(blocks), 13)
        self.assertEqual({b["block"] for b in blocks}, {"MANUAL", "AUTOMATION1", "AUTOMATION2"})
        n = len(PARTICIPANTS)
        self.assertEqual(len(read_rows(self.out / "ground_truth.csv")), N_PILOT * n + 3)
        self.assertEqual(len(read_rows(self.out / "gaze_truth.csv")), N_TRACKED * n + 4)   # 3 + the quit trial's recording
        manifest = read_rows(self.out / "data" / "input_manifest.csv")
        self.assertEqual(sum(m["kind"] == "eye_data" for m in manifest), 13)


if __name__ == "__main__":
    unittest.main()
