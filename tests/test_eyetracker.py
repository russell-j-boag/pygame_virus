"""python/eyetracker.py (ported from the ATC eye-tracking task): helpers, timing-rule
guard, simulated tracker (clock, messages, synthetic ASC, the virus task's elliptical
STIM AOI) and, when SR Research's pylink is installed, pylink's dummy mode
(pylink.EyeLink(None)), a pilot session through it, and the pygame calibration
display. pylink-only tests are skipped in a Python without pylink
(0-setup_pygame.R installs it into the r-pygame env).
"""

import contextlib
import csv
import importlib.util
import io
import os
from pathlib import Path
import sys
import tempfile
import types
import unittest
from unittest.mock import patch

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ.setdefault("SDL_VIDEODRIVER", "dummy")
os.environ.setdefault("SDL_AUDIODRIVER", "dummy")
ROOT = Path(__file__).resolve().parents[1]
for folder in ("tests", "python"):
    sys.path.insert(0, str(ROOT / folder))
import pygame
import eyetracker as et

HAVE_PYLINK = importlib.util.find_spec("pylink") is not None


class Clock:
    def __init__(self, t=5000.0):
        self.t = t

    def now(self):
        return self.t

    def wait(self, s):
        self.t += s


class HelperTests(unittest.TestCase):
    def test_pixels_per_degree(self):
        ppd = et.pixels_per_degree(1920, 53.0, 60.0)
        self.assertAlmostEqual(ppd, 1920 / 53.0 * 2 * 60 * 0.00872686779, places=4)
        with self.assertRaises(ValueError):
            et.pixels_per_degree(1920, 0, 60)

    def test_edf_host_names(self):
        a = et.edf_host_name(1, "20270301_101500")
        b = et.edf_host_name(2, "20270301_101500")
        c = et.edf_host_name(1, "20270301_101501")
        self.assertEqual(len(a), 8)
        self.assertRegex(a, r"^A[0-9A-Z]{7}$")
        self.assertEqual(b[0], "B")
        self.assertEqual(a[1:], b[1:])
        self.assertNotEqual(a, c)

    def test_message_offsets_are_floored_whole_ms(self):
        self.assertEqual(et.format_message("STIM_ONSET B1T1", 0.0129), "12 STIM_ONSET B1T1")
        self.assertEqual(et.format_message("X", 0.0), "0 X")
        self.assertEqual(et.format_message("X", -0.001), "0 X")
        self.assertEqual(et.format_message("TRIALID B1T1"), "TRIALID B1T1")

    def test_validation_parsing_and_recommendation(self):
        msg = ("VALIDATION HV9 L LEFT  GOOD ERROR 0.41 avg. 0.88 max OFFSET 0.2 deg.\n"
               "VALIDATION HV9 R RIGHT FAIR ERROR 0.62 avg. 1.31 max OFFSET 0.3 deg.")
        out = et.parse_validation_message(msg)
        self.assertEqual((out["validation_avg_err_deg"], out["validation_max_err_deg"]), (0.62, 1.31))
        self.assertEqual((out["validation_eye"], out["calibration_result"]), ("RIGHT", "FAIR"))
        self.assertEqual(et.meets_recommendation(0.32, 0.71), "1")
        self.assertEqual(et.meets_recommendation(0.62, 1.31), "0")
        self.assertEqual(et.meets_recommendation("", ""), "")
        self.assertEqual(et.parse_validation_message("")["validation_avg_err_deg"], "")

    def test_setup_commands_use_surface_pixels(self):
        cmds = et.setup_commands(1920, 1080)
        self.assertIn("screen_pixel_coords = 0 0 1919 1079", cmds)
        self.assertIn("sample_rate 1000", cmds)
        self.assertIn("calibration_type = HV9", cmds)
        self.assertTrue(any(c.startswith("file_sample_data") and "AREA" in c for c in cmds))
        # EyeLink default target area unless the task widens it; logged in the block rows.
        self.assertIn("calibration_area_proportion = 0.88 0.83", cmds)
        self.assertIn("validation_area_proportion = 0.88 0.83", cmds)
        cmds = et.setup_commands(1920, 1080, calibration_area=(0.88, 0.98))
        self.assertIn("calibration_area_proportion = 0.88 0.98", cmds)
        self.assertIn("validation_area_proportion = 0.88 0.98", cmds)
        tr = et.make_tracker("simulated", write_asc=False)
        tr.open_session((1920, 1080), {"px_per_deg": 37.9, "calibration_area_proportion": (0.88, 0.98)})
        self.assertIn("calibration_area_proportion = 0.88 0.98", tr.commands)
        fields = tr.session_fields()
        self.assertEqual((fields["calibration_area_proportion"], fields["validation_area_proportion"]),
                         ("0.88 0.98", "0.88 0.98"))
        self.assertIn("calibration_area_proportion", et.ET_BLOCK_FIELDS)

    def test_make_tracker_modes(self):
        self.assertIsInstance(et.make_tracker("none"), et.NullTracker)
        self.assertIsInstance(et.make_tracker("simulated"), et.SimulatedTracker)
        self.assertEqual(et.make_tracker("dummy").mode, "dummy")
        with self.assertRaises(et.EyeTrackerError):
            et.make_tracker("tobii")

    @patch.dict(sys.modules, {"pylink": None})      # None makes "import pylink" raise ImportError
    def test_eyelink_without_pylink_fails_loudly(self):
        for mode in ("eyelink", "dummy"):
            with self.subTest(mode=mode), self.assertRaises(et.EyeTrackerError) as cm:
                et.make_tracker(mode).open_session((1280, 720), {})
            self.assertIsInstance(cm.exception.__cause__, ImportError)
            self.assertIn("sr-research-pylink", str(cm.exception))


class TimingRuleTests(unittest.TestCase):
    def test_blocking_call_inside_window_raises_and_is_logged(self):
        c = Clock()
        tr = et.SimulatedTracker(c.now, c.wait)
        tr.open_session((1280, 720), {"px_per_deg": 30})
        tr.begin_response_window(c.now())
        with self.assertRaises(et.EyeTrackerError):
            tr.start_recording()
        self.assertEqual(tr.window_violations, ["start_recording"])
        dur = tr.message("STIM_ONSET T1", 0.0)
        stats = tr.end_response_window()
        self.assertEqual(stats["et_n_msgs_in_window"], 1)
        self.assertEqual(stats["et_msg_max_send_ms"], round(dur, 4))
        tr.start_recording()          # fine outside the window
        self.assertTrue(tr.recording)
        names = [n for n, _, _ in tr.blocking_log]
        self.assertIn("start_recording", names)

    def test_null_tracker_is_inert(self):
        tr = et.NullTracker()
        tr.open_session((800, 600), {})
        tr.start_recording()
        tr.begin_response_window(1000.0)
        tr.message("STIM_ONSET B1P1T1", 0.0)        # CALIBRATION trials (untracked) run the same code
        self.assertEqual(tr.end_response_window(), {"et_msg_max_send_ms": "", "et_n_msgs_in_window": ""})
        tr.message("x")
        self.assertEqual(tr.clock_pair()["et_clock_tracker_ms"], "")
        self.assertEqual(tr.close_and_transfer()["edf_transfer_status"], "no_tracker")


class SimulatedTrackerTests(unittest.TestCase):
    def test_clock_offset_drift_and_message_stamps(self):
        c = Clock(1000.0)
        tr = et.SimulatedTracker(c.now, c.wait, offset_ms=4_000_000.0, drift_ppm=50.0)
        t0 = tr.tracker_ms_at(1000.0)
        self.assertAlmostEqual(tr.tracker_ms_at(1010.0) - t0, 10_000.0 * 1.00005)
        c.t = 1001.2345
        tr.message("STIM_ONSET T1", 0.0025)
        stamp, line = tr.messages[-1]
        self.assertEqual(line, "2 STIM_ONSET T1")
        self.assertEqual(stamp, int(tr.tracker_ms_at(1001.2345) // 1))
        pair = tr.clock_pair()
        self.assertAlmostEqual(pair["et_clock_tracker_ms"], tr.tracker_ms_at(pair["et_clock_getsecs_s"]))

    def test_trial_writes_asc_with_events_and_truth(self):
        c = Clock(2000.0)
        tr = et.SimulatedTracker(c.now, c.wait, seed=3)
        tr.open_session((1280, 720), {"px_per_deg": 30.0})
        with tempfile.TemporaryDirectory() as td:
            tr.open_block_file("A0000001", str(Path(td) / "b01.edf"))
            tr.calibrate()
            tr.message("TRIALID B1T1")
            tr.start_recording()
            c.wait(0.75)
            onset = c.now()
            tr.message("STIM_ONSET B1T1", 0.0)
            c.wait(2.5)
            tr.message("RESPONSE BLACK D", 0.0)
            tr.message("!V IAREA RECTANGLE 1 500 20 780 140 AID", c.now() - onset)
            for k, v in (("aoi_aid_x", 500), ("aoi_aid_y", 20), ("aoi_aid_w", 280), ("aoi_aid_h", 120),
                         ("aoi_aid_vx", 0), ("aoi_aid_vy", 0)):
                tr.trial_var(k, v)
            tr.message("TRIAL_RESULT 1")
            tr.stop_recording()
            out = tr.close_and_transfer()
            self.assertEqual(out["edf_transfer_status"], "simulated_asc")
            text = Path(out["edf_local_path"]).read_text()
            self.assertTrue(out["edf_local_path"].endswith(".asc"))
        for token in ("START\t", "SFIX R", "EFIX R", "ESACC R", "MSG\t", "END\t", "TRIALID B1T1"):
            self.assertIn(token, text)
        truth = tr.truth[-1]
        self.assertEqual(truth["et_trialid"], "B1T1")
        self.assertAlmostEqual(truth["end_ms"] - truth["onset_ms"], 2500.0, delta=1.0)
        self.assertIsNotNone(truth["pupil_baseline"])


    def test_elliptical_stim_aoi_and_fixation_point(self):
        """Gaze labelled STIM lies inside the circle (not just its bounding box); the
        pre-stimulus fixation is at geometry fixation_xy (the dish centre) and counts as STIM."""
        c = Clock(3000.0)
        tr = et.SimulatedTracker(c.now, c.wait, seed=11, sample_rate_hz=500)
        tr.open_session((1280, 720), {"px_per_deg": 25.0, "fixation_xy": (640, 380)})
        tr.open_block_file("A0000002", "unused.edf")
        for trial in range(1, 31):
            tr.message(f"TRIALID B1T{trial}")
            tr.start_recording()
            c.wait(0.75)
            onset = c.now()
            tr.message(f"STIM_ONSET B1T{trial}", 0.0)
            c.wait(1.8)
            tr.message("RESPONSE WHITE J", 0.0)
            tr.message("!V IAREA RECTANGLE 1 560 4 720 98 AID", c.now() - onset)
            tr.message("!V IAREA ELLIPSE 2 358 98 922 662 STIM", c.now() - onset)
            tr.message("!V IAREA RECTANGLE 3 0 0 90 60 TIMER", c.now() - onset)
            tr.message("!V IAREA RECTANGLE 4 1010 0 1280 70 PROGRESS", c.now() - onset)
            tr.message("!V IAREA RECTANGLE 5 300 660 420 720 RESP_D", c.now() - onset)
            tr.message("!V IAREA RECTANGLE 6 860 660 980 720 RESP_J", c.now() - onset)
            tr.trial_var("block", "AUTOMATION1")
            tr.trial_var("response_key", "J")
            tr.trial_var("key_black", "D")
            tr.trial_var("reliability", "0.95")
            tr.message("TRIAL_RESULT 1")
            tr.stop_recording()
        lines = [line for _, _, line in tr._block_lines if line.startswith("EFIX")]
        self.assertGreater(len(lines), 100)
        n_stim = n_aid = n_corner = 0
        for line in lines:
            x, y = (float(v) for v in line.split("\t")[3:5])
            inside = ((x - 640) / 282) ** 2 + ((y - 380) / 282) ** 2 <= 1
            n_corner += 358 <= x <= 922 and 98 <= y <= 662 and not inside
            n_stim += inside
            n_aid += 560 <= x < 720 and 4 <= y < 98
        self.assertGreater(n_stim, n_aid)
        self.assertGreater(n_aid, 0)
        # "Elsewhere" fixations may land in the bounding square's corners: they are outside the circle.
        self.assertGreater(n_corner, 0)
        truth = tr.truth
        self.assertEqual(set(k for k in truth[0] if k.startswith("dwell_")),
                         {"dwell_aid_ms", "dwell_stim_ms", "dwell_timer_ms", "dwell_progress_ms",
                          "dwell_resp_d_ms", "dwell_resp_j_ms", "dwell_resp_chosen_ms", "dwell_resp_other_ms",
                          "dwell_resp_black_ms", "dwell_resp_white_ms"})
        # The response was J: the chosen label is RESP_J, the other RESP_D.
        self.assertEqual([t["dwell_resp_chosen_ms"] for t in truth], [t["dwell_resp_j_ms"] for t in truth])
        self.assertEqual([t["dwell_resp_other_ms"] for t in truth], [t["dwell_resp_d_ms"] for t in truth])
        # key_black = D: the V-BLACK label is the left column (RESP_D), V-WHITE the right.
        self.assertEqual([t["dwell_resp_black_ms"] for t in truth], [t["dwell_resp_d_ms"] for t in truth])
        self.assertEqual([t["dwell_resp_white_ms"] for t in truth], [t["dwell_resp_j_ms"] for t in truth])
        self.assertGreater(sum(t["dwell_resp_d_ms"] + t["dwell_resp_j_ms"] for t in truth), 0)
        self.assertGreater(sum(t["dwell_stim_ms"] for t in truth), sum(t["dwell_aid_ms"] for t in truth))
        self.assertGreater(sum(t["n_transitions_aid_stim"] for t in truth), 0)
        first = [line for _, _, line in tr._block_lines if line.startswith("EFIX")][0]
        self.assertEqual([float(v) for v in first.split("\t")[3:5]], [640.0, 380.0])


@unittest.skipUnless(HAVE_PYLINK, "SR Research pylink not installed in this Python")
class PylinkDummyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        pygame.init()

    def test_dummy_session_block_trial_and_transfer(self):
        c = Clock()
        tr = et.make_tracker("dummy", clock_fn=c.now, wait_fn=c.wait)
        screen = pygame.display.set_mode((1280, 720))
        tr.open_session((1280, 720), {"px_per_deg": 30.0}, screen=screen)
        self.assertEqual(tr.tracker_version, "DUMMY")
        with tempfile.TemporaryDirectory() as td:
            tr.open_block_file(et.edf_host_name(1, "20270301_101500"), str(Path(td) / "x.edf"), preamble="test")
            cal = tr.calibrate()
            self.assertEqual(cal["calibration_done"], 0)
            self.assertEqual(tr.drift_check(640, 360)["drift_check_status"], "dummy")
            tr.message("TRIALID T1")
            tr.start_recording()
            self.assertIsNone(tr.tracker_time())
            self.assertEqual(tr.clock_pair()["et_clock_tracker_ms"], "")
            tr.begin_response_window(c.now())
            tr.message("STIM_ONSET T1", 0.0)
            self.assertEqual(tr.end_response_window()["et_n_msgs_in_window"], 1)
            tr.stop_recording()
            out = tr.close_and_transfer()
            self.assertEqual(out["edf_transfer_status"], "dummy_no_file")
        tr.close_session()
        self.assertFalse(tr.session_open)
        self.assertEqual(tr.window_violations, [])

    def test_pilot_session_in_dummy_mode(self):
        """run_experiment, pilot size, through the real pylink (pylink.EyeLink(None)): nothing raises, and the order
        of screens and tracker calls, logged as they happen. Not covered, because dummy mode never reaches them:
        doTrackerSetup, doDriftCorrect, the tracker clock and a real EDF transfer."""
        import pylink
        import simulate_sessions as sim
        log, shown = [], [0]
        with tempfile.TemporaryDirectory() as td, contextlib.redirect_stdout(io.StringIO()):
            (Path(td) / "output").mkdir()
            session = sim.SessionSimulator(sim.Participant.make(5, 11), Path(td), True, 11)

            def note(entry):
                for screen in session.screens[shown[0]:]:           # shown since the last tracker call
                    log.append(f"screen {screen[1]}")
                shown[0] = len(session.screens)
                if entry not in log[-1:]:
                    log.append(entry)

            class Recorder:
                """The real EyeLink object, with its calls noted."""
                def __init__(self, el):
                    self.el = el

                def __getattr__(self, name):
                    method = getattr(self.el, name)

                    def call(*args):
                        text = str(args[0]) if args else ""
                        if name == "openDataFile":
                            note(f"open EDF {text[0]} after {len(session.gt)} trials")
                        elif name in ("receiveDataFile", "close"):
                            note(name)
                        elif name == "sendMessage" and text.startswith("BLOCK_"):
                            note(text)
                        elif name == "sendMessage" and text.startswith("TRIALID"):
                            note("trials " + text.split()[1].split("T")[0])
                        return method(*args)
                    return call

            module = types.SimpleNamespace(**{**vars(pylink), "EyeLink": lambda ip: Recorder(pylink.EyeLink(ip))})
            tracker = et.make_tracker("dummy", clock_fn=session.timing.now, pylink_module=module,
                                      wait_fn=lambda s: setattr(session.timing, "t", session.timing.t + s))
            for name in ("calibrate", "drift_check"):
                def wrapped(*args, _name=name, _method=getattr(tracker, name)):
                    note(_name)
                    return _method(*args)
                setattr(tracker, name, wrapped)
            session.run_launch(["--pilot"], "20270301_070000", "dummy", eyetracker="dummy", tracker=tracker)
            with open(Path(td) / "output/results_p005_20270301_070000_PILOT_EYETRACKING.csv", newline="") as fh:
                parts = [(r["block_idx"], r["part"], r["et_mode"], r["edf_transfer_status"], r["n_trials_recorded"],
                          r["blocking_calls_in_window"]) for r in csv.DictReader(fh)]

        self.assertEqual(len(session.gt), 160)
        expected, trials = [], 40                                     # the whole staircase before the first EDF
        for k, (name, b_idx, part) in enumerate((b["name"], b["SESSION_IDX"], b["PART"]) for b in session.blocks[1:]):
            expected += ["screen break"] if part == 2 else []
            expected += ["screen experimenter"] if k == 0 else []
            expected += [f"open EDF {'ABCDEF'[k]} after {trials} trials"]
            # k = 1: the simulated experimenter recalibrates at the launch's first operator screen only
            expected += ["calibrate"] if k in (0, 1) else []
            expected += ["drift_check", f"BLOCK_START {name} {b_idx} PART {part}", f"trials B{b_idx}P{part}",
                         f"BLOCK_END {name} {b_idx} PART {part}", "receiveDataFile"]
            trials += 20
        self.assertEqual(log, expected + ["close"])
        self.assertEqual(parts, [(str(b), str(p), "dummy", "dummy_no_file", "20", "0")
                                 for b in (2, 3, 4) for p in (1, 2)])
        self.assertEqual(tracker.window_violations, [])
        self.assertFalse(tracker.session_open)

    def test_real_custom_display_subclass(self):
        import pylink
        import eyelink_pygame_display as eld
        screen = pygame.display.set_mode((800, 600))
        disp = eld.make_pygame_display(pylink, screen, bg_color=(128, 128, 128), fg_color=(30, 30, 30),
                                       flip=lambda: None, event_source=lambda: [])
        self.assertIsInstance(disp, pylink.EyeLinkCustomDisplay)
        disp.setup_cal_display()
        disp.draw_cal_target(400, 300)
        self.assertEqual(disp.targets_drawn, [(400, 300)])
        disp.setup_image_display(192, 160)
        disp.set_image_palette([0, 255], [0, 255], [0, 255])
        for row in range(1, 161):
            disp.draw_image_line(192, row, 160, bytes([row % 2] * 192))
        disp.exit_image_display()
        self.assertEqual(eld.pylink_key_code(pylink, pygame.K_RETURN, "\r"), pylink.ENTER_KEY)
        self.assertEqual(eld.pylink_key_code(pylink, pygame.K_ESCAPE, "\x1b"), pylink.ESC_KEY)


if __name__ == "__main__":
    unittest.main()
