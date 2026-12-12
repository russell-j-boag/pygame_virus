"""analysis/gaze_measures.py on ASC files with known answers: a hand-built trial
(circular STIM AOI, blink, clipped fixations, offset messages), a binocular file, and
trials written by the simulated tracker compared with its true measures."""

import random
from pathlib import Path
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
sys.path.insert(0, str(ROOT / "analysis"))
import gaze_measures as gm  # noqa: E402
import eyetracker as et  # noqa: E402

# Padded AOIs (x, y, w, h): STIM is the circle inscribed in its box (centre 640, 390; radius 250).
AOIS = {"aid": (540, 20, 200, 100), "stim": (390, 140, 500, 500), "timer": (0, 0, 100, 60),
        "progress": (1100, 0, 180, 70), "resp_d": (300, 650, 120, 60), "resp_j": (860, 650, 120, 60)}


def aoi_row(**extra):
    row = {f"aoi_{n}_{p}": str(v) for n, vals in AOIS.items() for p, v in zip(("x", "y", "w", "h"), vals)}
    row.update({f"aoi_{n}_pad": "20" for n in AOIS})
    row.update(participant_id="1", et_trialid="B2T1", edf_file="x.edf", et_onset_tracker_ms="2000.3",
               et_clock_gap_ms="0.02", stim_lum_diff_pct="-3.5")
    row.update(extra)
    return row


def iareas(offset_ms):
    out = []
    for i, (name, (x, y, w, h)) in enumerate(AOIS.items(), 1):
        shape = "ELLIPSE" if name == "stim" else "RECTANGLE"
        out.append(f"!V IAREA {shape} {i} {x} {y} {x + w} {y + h} {name.upper()}")
    return out


def hand_asc():
    lines = ["** CONVERTED FROM TEST", "MSG\t900 DISPLAY_COORDS 0 0 1279 719",
             "MSG\t1000 TRIALID B2T1", "START\t1000 \tRIGHT\tSAMPLES\tEVENTS",
             "MSG\t1250 0 FIXATION_ONSET", "MSG\t2000 0 STIM_ONSET B2T1", "MSG\t4005 5 RESPONSE BLACK D"]
    for t in range(1800, 2000, 10):
        lines.append(f"{t}\t  640.0\t  390.0\t  900.0\t...")
    for t in range(2000, 4000, 10):
        p = 0.0 if 3000 <= t < 3100 else 1000.0
        lines.append(f"{t}\t  640.0\t  390.0\t  {p:.1f}\t...")
    fix = [(1500, 2099, 600, 640.0, 390.0),    # fixation cross on the dish centre: STIM 100 ms after onset
           (2150, 2449, 300, 640.0, 70.0),     # AID (first at 150 ms)
           (2500, 2899, 400, 640.0, 600.0),    # STIM (210 px from the centre)
           (2950, 2999, 50, 400.0, 160.0),     # inside STIM's box but outside the circle: no AOI
           (3150, 3449, 300, 640.0, 70.0),     # AID
           (3460, 3489, 30, 1150.0, 30.0),     # PROGRESS
           (3500, 4199, 700, 50.0, 30.0)]      # TIMER, clipped at the response (500 ms)
    for s, e, d, x, y in fix:
        lines.append(f"SFIX R   {s}")
        lines.append(f"EFIX R   {s}\t{e}\t{d}\t  {x:.1f}\t  {y:.1f}\t   950")
    lines += ["SBLINK R 3000", "EBLINK R 3000\t3099\t100"]
    lines += [f"MSG\t4300 {m}" for m in iareas(0)]
    lines += ["END\t4300 \tSAMPLES\tEVENTS\tRES\t 38.00\t 36.00"]
    return "\n".join(lines) + "\n"


class HandBuiltTests(unittest.TestCase):
    def measures(self, text, row=None, eye=None, trialid="B2T1"):
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "x.asc"
            p.write_text(text)
            return gm.trial_measures(gm.parse_asc(p, eye)[trialid], row or aoi_row())

    def test_known_answers(self):
        m = self.measures(hand_asc())
        self.assertEqual((m["onset_ms"], m["end_ms"], m["window_ms"]), (2000.0, 4000.0, 2000.0))
        self.assertEqual(m["first_fix_latency_aid_ms"], 150.0)
        self.assertEqual((m["dwell_aid_ms"], m["dwell_stim_ms"], m["dwell_timer_ms"], m["dwell_progress_ms"]),
                         (600.0, 500.0, 500.0, 30.0))
        self.assertAlmostEqual(m["prop_aid"], .3)
        self.assertAlmostEqual(m["prop_stim"], .25)
        self.assertEqual(m["n_transitions_aid_stim"], 3)          # STIM > AID > STIM > AID
        self.assertEqual(m["n_blinks"], 1)
        self.assertEqual(m["n_fixations"], 7)
        self.assertEqual((m["pupil_baseline"], m["pupil_mean"], m["pupil_bc"]), (900.0, 1000.0, 100.0))
        self.assertAlmostEqual(m["prop_missing_samples"], .05)
        self.assertAlmostEqual(m["onset_vs_clock_pair_ms"], -0.3)
        self.assertEqual(m["stim_lum_diff_pct"], "-3.5")

    def test_response_label_dwell(self):
        text = ("MSG\t1000 TRIALID B2T3\nSTART\t1000 \tRIGHT\tSAMPLES\tEVENTS\nMSG\t2000 0 STIM_ONSET B2T3\n"
                "MSG\t3000 0 RESPONSE WHITE D\n"
                "EFIX R   2100\t2299\t200\t  350.0\t  680.0\t 900\n"      # RESP_D (left column)
                "EFIX R   2300\t2599\t300\t  900.0\t  700.0\t 900\n"      # RESP_J (right column)
                "EFIX R   2600\t2699\t100\t  640.0\t  690.0\t 900\n")     # between the columns: none
        # WHITE pressed; the white key is D for this participant, so the chosen label is RESP_D.
        m = self.measures(text, aoi_row(et_trialid="B2T3", response="WHITE", key_black="J", key_white="D"),
                          trialid="B2T3")
        self.assertEqual((m["dwell_resp_d_ms"], m["dwell_resp_j_ms"]), (200.0, 300.0))
        self.assertEqual((m["prop_resp_d"], m["prop_resp_j"]), (0.2, 0.3))
        self.assertEqual((m["response_key"], m["dwell_resp_chosen_ms"], m["dwell_resp_other_ms"]), ("D", 200.0, 300.0))
        # Flipped keys (J = V-BLACK): the V-BLACK label is the right column (RESP_J), V-WHITE the left.
        self.assertEqual((m["key_black"], m["dwell_resp_black_ms"], m["dwell_resp_white_ms"]), ("J", 300.0, 200.0))
        m = self.measures(text, aoi_row(et_trialid="B2T3", response="WHITE", key_black="D", key_white="J"),
                          trialid="B2T3")
        self.assertEqual((m["response_key"], m["dwell_resp_chosen_ms"], m["dwell_resp_other_ms"]), ("J", 300.0, 200.0))
        self.assertEqual((m["key_black"], m["dwell_resp_black_ms"], m["dwell_resp_white_ms"]), ("D", 200.0, 300.0))
        m = self.measures(text.replace("RESPONSE WHITE D", "TIMEOUT"),
                          aoi_row(et_trialid="B2T3", response="TIMEOUT", key_black="D", key_white="J"), trialid="B2T3")
        self.assertEqual((m["response_key"], m["dwell_resp_chosen_ms"], m["dwell_resp_other_ms"]), ("", "", ""))
        self.assertEqual(m["dwell_resp_d_ms"], 200.0)
        # Label columns are defined without a response: on timeouts too.
        self.assertEqual((m["dwell_resp_black_ms"], m["dwell_resp_white_ms"]), (200.0, 300.0))

    def test_circle_not_box(self):
        self.assertEqual(gm.aoi_at(gm._aoi_rects(aoi_row()), 400.0, 160.0), None)    # box corner
        self.assertEqual(gm.aoi_at(gm._aoi_rects(aoi_row()), 640.0, 141.0), "STIM")  # top of the circle
        self.assertEqual(gm.aoi_at(gm._aoi_rects(aoi_row()), 889.0, 390.0), "STIM")  # right edge

    def test_timeout_and_binocular(self):
        text = ("MSG\t1000 TRIALID B2T2\nSTART\t1000 \tLEFT\tRIGHT\tSAMPLES\tEVENTS\nMSG\t2000 0 STIM_ONSET B2T2\n"
                "MSG\t12003 3 TIMEOUT\n"
                "EFIX L   2100\t2399\t300\t  640.0\t  70.0\t 900\n"
                "EFIX R   2100\t2399\t300\t  640.0\t  400.0\t 900\n"
                "2100\t 640.0\t 70.0\t 800.0\t 640.0\t 400.0\t 1200.0\t.....\n")
        right = self.measures(text, aoi_row(et_trialid="B2T2"), trialid="B2T2")
        left = self.measures(text, aoi_row(et_trialid="B2T2"), eye="L", trialid="B2T2")
        self.assertEqual(right["window_ms"], 10000.0)
        self.assertEqual((right["dwell_stim_ms"], right["dwell_aid_ms"], right["pupil_mean"]), (300.0, 0.0, 1200.0))
        self.assertEqual((left["dwell_stim_ms"], left["dwell_aid_ms"], left["pupil_mean"]), (0.0, 300.0, 800.0))


class SimulatedTrackerTests(unittest.TestCase):
    def test_measures_match_simulated_truth(self):
        class Clock:
            t = 3000.0
        c = Clock()

        def wait(s):
            c.t += s
        tr = et.SimulatedTracker(lambda: c.t, wait, seed=11, drift_ppm=40.0)
        tr.open_session((1280, 720), {"px_per_deg": 30.0, "fixation_xy": (640, 390)})
        rng = random.Random(2)
        rows = []
        with tempfile.TemporaryDirectory() as td:
            tr.open_block_file("B0000001", str(Path(td) / "blk.edf"))
            for i in range(1, 41):
                tid = f"B2T{i}"
                key_black = rng.choice("DJ")
                row = aoi_row(et_trialid=tid, edf_file="blk.asc", key_black=key_black,
                              key_white="J" if key_black == "D" else "D")
                tr.message(f"TRIALID {tid}")
                tr.start_recording()
                c.t += 0.75
                onset = c.t
                tr.message(f"STIM_ONSET {tid}", 0.0)
                rt = rng.choice([0.0, rng.uniform(0.3, 9.0), None])
                c.t += 10.0 if rt is None else rt
                if rt is None:
                    tr.message("TIMEOUT", c.t - (onset + 10.0))
                    row["response"] = "TIMEOUT"
                else:
                    tr.message(f"RESPONSE BLACK {key_black}", 0.0)
                    row["response"] = "BLACK"
                c.t += 0.6
                for m in iareas(0):
                    tr.message(m, c.t - onset)
                tr.trial_var("block", "AUTOMATION1")
                tr.trial_var("response_key", "NA" if rt is None else key_black)
                tr.trial_var("key_black", key_black)
                tr.message("TRIAL_RESULT 1")
                tr.stop_recording()
                rows.append(row)
            out = tr.close_and_transfer()
            trials = gm.parse_asc(out["edf_local_path"])
        truth = {t["et_trialid"]: t for t in tr.truth}
        n_aid = n_resp = 0
        for row in rows:
            m = gm.trial_measures(trials[row["et_trialid"]], row)
            t = truth[row["et_trialid"]]
            n_aid += float(m["dwell_aid_ms"] or 0) > 0
            n_resp += float(m["dwell_resp_d_ms"] or 0) + float(m["dwell_resp_j_ms"] or 0) > 0
            for k in gm.TRUTH_FIELDS:
                if t[k] is None:
                    self.assertEqual(m[k], "", (row["et_trialid"], k))
                else:
                    self.assertAlmostEqual(float(m[k]), float(t[k]), places=6, msg=(row["et_trialid"], k))
        self.assertGreater(n_aid, 5)
        self.assertGreater(n_resp, 0)


if __name__ == "__main__":
    unittest.main()
