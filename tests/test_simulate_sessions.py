"""Quick end-to-end chain: one simulated pilot participant (quit + resume) -> exports -> collation -> checks."""

import csv
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

os.environ["SDL_VIDEODRIVER"] = "dummy"
sys.path.insert(0, str(Path(__file__).resolve().parent))
import simulate_sessions as sim  # noqa: E402


class SimulatedPilotChainTests(unittest.TestCase):
    def test_pilot_participant_through_the_whole_chain(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "sim"
            report = sim.simulate([2], out, pilot=True, seed=11, abort=True, run_r=bool(shutil.which("Rscript")))
            self.assertEqual(report["problems"], [], report["problems"][:5])
            checks = report["checks"]
            self.assertEqual(checks.get("mismatches", 0), 0)
            self.assertEqual(checks["unexpected_rows"], 0)
            self.assertGreater(checks["aborted_not_exported"], 0)
            self.assertEqual(checks["aborted_run_saved_in_block_file"], 10)     # the finished run only
            for label in sim.EDGE_RATES:
                self.assertGreaterEqual(checks.get(label, 0), sim.MIN_PER_LABEL, label)
            self.assertEqual(report["questplus_next_stim"]["calls_inside_response_window"], 0)
            self.assertTrue((out / "ground_truth.csv").exists())
            saved = json.loads((out / "simulation_report.json").read_text())
            self.assertEqual(saved["passed"], report["passed"])
            if not shutil.which("Rscript"):
                self.skipTest("Rscript required for collation and the R checks")
            failed = [s for s in report["steps"] if s["returncode"] != 0]
            self.assertEqual(failed, [], failed[:1] and failed[0]["output_tail"][-3000:])
            self.assertEqual([s["step"] for s in report["steps"]],
                             ["collate", "validate_collated_data", "prepare_dmc_trials", "check_dmc_input",
                              "check_linear_models"])
            self.assertTrue(report["passed"])
            self.assertTrue((out / "dmc" / "trials.csv").exists())
            self.assert_validator_rejects_corruptions(out / "data")

    def assert_validator_rejects_corruptions(self, data):
        """The contract must fail on data it should not accept (not only pass on good data)."""
        source = data / "data_complementarity_all.csv"
        with source.open(newline="") as f:
            rows = list(csv.DictReader(f))
        answered = next(i for i, r in enumerate(rows) if r["response"] != "TIMEOUT" and r["block_type"] == "AIDED")

        def rt_off(rs):
            rs[answered]["rt_s"] = repr(float(rs[answered]["rt_s"]) + 1e-6)

        def unsynced(rs):
            rs[answered]["display_sync"] = "unverified_override"

        def gap(rs):
            del rs[answered]

        def wrong_aid(rs):
            r = rs[answered]
            r["aid_correct"] = "FALSE" if r["aid_correct"] == "TRUE" else "TRUE"

        def wrong_border(rs):
            rs[answered]["border_colour"] = {"skyblue": "vermillion", "vermillion": "skyblue"}[rs[answered]["border_colour"]]

        propensity = "data_complementarity_propensity.csv"
        for name, corrupt, message in (
            ("border", wrong_border, "border colour differs from the mapping"),
            ("rt", rt_off, "rt_s != response_timestamp_s - stimulus_onset_s"),
            ("sync", unsynced, "display_sync not in"),
            ("gap", gap, "global_trial is not 1.."),
            ("aid", wrong_aid, "aid_correct != (aid_label == stimulus)"),
        ):
            with self.subTest(corruption=name), tempfile.TemporaryDirectory() as td:
                bad = [dict(r) for r in rows]
                corrupt(bad)
                shutil.copytree(data, td, dirs_exist_ok=True)
                with (Path(td) / source.name).open("w", newline="") as f:
                    w = csv.DictWriter(f, fieldnames=list(rows[0]))
                    w.writeheader()
                    w.writerows(bad)
                run = subprocess.run([shutil.which("Rscript"), str(sim.ROOT / "tests/validate_collated_data.R"), td,
                                      "--allow-dummy-display", "--expect-pilot"], capture_output=True, text=True,
                                     timeout=120)
                self.assertEqual(run.returncode, 1, run.stdout[-2000:])
                self.assertIn(message, run.stdout)

        # Propensity answers: exactly one complete, correctly scored set per participant.
        with (data / propensity).open(newline="") as f:
            answers = list(csv.DictReader(f))
        for name, rows_out, message in (
            ("missing item", answers[:-1], "not exactly one complete set"),
            ("two sets", answers + answers, "not exactly one complete set"),
            ("scoring", [dict(r, response_scored=r["response"], response="1") for r in answers], "reverse scoring"),
            ("no file", None, f"missing {propensity}"),
        ):
            with self.subTest(propensity=name), tempfile.TemporaryDirectory() as td:
                shutil.copytree(data, td, dirs_exist_ok=True)
                if rows_out is None:
                    (Path(td) / propensity).unlink()
                else:
                    with (Path(td) / propensity).open("w", newline="") as f:
                        w = csv.DictWriter(f, fieldnames=list(answers[0]))
                        w.writeheader()
                        w.writerows(rows_out)
                run = subprocess.run([shutil.which("Rscript"), str(sim.ROOT / "tests/validate_collated_data.R"), td,
                                      "--allow-dummy-display", "--expect-pilot"], capture_output=True, text=True,
                                     timeout=120)
                self.assertEqual(run.returncode, 1, run.stdout[-2000:])
                self.assertIn(message, run.stdout)


if __name__ == "__main__":
    unittest.main()
