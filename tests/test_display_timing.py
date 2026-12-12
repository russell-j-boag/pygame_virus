"""Display sync, flip statistics, motion clock and staircase placement (dummy driver / fake clocks only)."""

from contextlib import ExitStack
import json
import os
from pathlib import Path
import random
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ["SDL_VIDEODRIVER"] = "dummy"
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
sys.path.insert(0, str(ROOT / "tests"))
import numpy as np
import pygame
import display_timing as dt
import virus_task as task
from fake_timing import VsyncFakeTiming, session_block

CAL = (0.03, 0.005)   # (delta mean, delta sd) of a finished CALIBRATION block


def clock_from(intervals, start=50.0):
    """A clock_fn that returns start, start+i1, start+i1+i2, ... on successive calls."""
    stamps = list(np.cumsum([start] + list(intervals)))
    calls = iter(stamps)
    return lambda: float(next(calls))


def run_verify(intervals, **kwargs):
    # verify_vsync reads n_frames + discard + 1 timestamps.
    n = len(intervals) - 10
    return dt.verify_vsync(None, clock_fn=clock_from(intervals), n_frames=n, discard=10,
                           flip_fn=lambda: None, **kwargs)


def locked(hz, n=100, jitter=0.0002, seed=0):
    rng = np.random.default_rng(seed)
    return list(1 / hz + rng.normal(0, jitter, n))


class VerifyVsyncTests(unittest.TestCase):
    def test_locked_60_120_144_hz_pass_and_estimate_refresh(self):
        for hz in (60, 120, 144):
            with self.subTest(hz=hz):
                info = run_verify(locked(hz))
                self.assertEqual(info.sync_mode, dt.SYNC_VERIFIED)
                self.assertAlmostEqual(info.refresh_hz, hz, delta=hz * .01)
                self.assertEqual(info.n_frames, 90)

    def test_unlocked_jittery_flips_fail_loudly(self):
        rng = np.random.default_rng(1)
        jittery = list(np.clip(rng.normal(.004, .004, 100), .0002, None))   # the measured non-vsync Mac case
        with self.assertRaises(dt.DisplayTimingError) as ctx:
            run_verify(jittery, driver="cocoa")
        self.assertIn("cocoa", str(ctx.exception))
        self.assertIn("allow-no-vsync", str(ctx.exception))

    def test_single_dropped_frame_still_passes(self):
        intervals = locked(60)
        intervals[50] = 2 / 60
        self.assertEqual(run_verify(intervals).sync_mode, dt.SYNC_VERIFIED)

    def test_fast_flips_or_implausible_rates_fail(self):
        for name, intervals in (
            ("one very short interval", locked(60)[:49] + [0.002] + locked(60)[50:]),
            ("too fast (1000 Hz)", locked(1000, jitter=0)),
            ("too slow (20 Hz)", locked(20, jitter=0)),
            ("many dropped frames", [1 / 60 if i % 4 else 2 / 60 for i in range(100)]),
        ):
            with self.subTest(name):
                with self.assertRaises(dt.DisplayTimingError):
                    run_verify(intervals)

    def test_override_continues_with_flag_and_warning(self):
        rng = np.random.default_rng(2)
        jittery = list(np.clip(rng.normal(.004, .004, 100), .0002, None))
        with patch("sys.stderr") as err:
            info = run_verify(jittery, allow_no_vsync=True)
        self.assertEqual(info.sync_mode, dt.SYNC_OVERRIDE)
        self.assertTrue(info.allow_no_vsync)
        self.assertIn("Vsync could not be verified", info.message)
        self.assertTrue(err.write.called)

    def test_dummy_driver_creates_plain_window_without_vsync(self):
        pygame.display.init()
        try:
            screen, info = dt.create_task_display(fullscreen=True, windowed_size=(640, 360))
            self.assertEqual(screen.get_size(), (640, 360))
            self.assertEqual(info.sync_mode, dt.SYNC_DUMMY)
            self.assertIsNone(info.refresh_hz)
            self.assertEqual(set(info.as_row()), set(dt.DISPLAY_CHECK_FIELDS))
        finally:
            pygame.display.quit()

    def test_real_driver_path_requests_scaled_vsync_window_then_verifies(self):
        calls = []
        def set_mode(size, flags=0, vsync=0):
            calls.append((size, flags, vsync))
            return pygame.Surface(size)
        with ExitStack() as stack:
            stack.enter_context(patch.object(pygame.display, "get_init", return_value=True))
            stack.enter_context(patch.object(dt, "video_driver", return_value="windows"))
            stack.enter_context(patch.object(pygame.display, "get_desktop_sizes", return_value=[(1920, 1080)]))
            stack.enter_context(patch.object(pygame.display, "set_mode", set_mode))
            stack.enter_context(patch.object(pygame.display, "flip"))
            stack.enter_context(patch("builtins.print"))
            screen, info = dt.create_task_display(clock_fn=clock_from(locked(60, n=101)))
            self.assertEqual(calls, [((1920, 1080), pygame.FULLSCREEN | pygame.SCALED, 1)])
            self.assertEqual(info.sync_mode, dt.SYNC_VERIFIED)
            self.assertEqual((info.driver, info.window_size, info.desktop_size), ("windows", "1920x1080", "1920x1080"))
            calls.clear()
            dt.create_task_display(fullscreen=False, windowed_size=(1280, 720), clock_fn=clock_from(locked(60, n=101)))
            self.assertEqual(calls, [((1280, 720), pygame.SCALED, 1)])

    def test_renderer_failure_raises_unless_overridden(self):
        def set_mode(size, flags=0, vsync=0):
            if vsync:
                raise pygame.error("failed to create renderer")
            return pygame.Surface(size)
        with ExitStack() as stack:
            stack.enter_context(patch.object(pygame.display, "get_init", return_value=True))
            stack.enter_context(patch.object(dt, "video_driver", return_value="cocoa"))
            stack.enter_context(patch.object(pygame.display, "get_desktop_sizes", return_value=[(1512, 982)]))
            stack.enter_context(patch.object(pygame.display, "set_mode", set_mode))
            stack.enter_context(patch.object(pygame.display, "flip"))
            stack.enter_context(patch("builtins.print"))
            with self.assertRaises(dt.DisplayTimingError):
                dt.create_task_display()
            jitter = list(np.clip(np.random.default_rng(3).normal(.004, .004, 101), .0002, None))
            _, info = dt.create_task_display(allow_no_vsync=True, clock_fn=clock_from(jitter))
            self.assertEqual(info.sync_mode, dt.SYNC_OVERRIDE)


class FlipStatsTests(unittest.TestCase):
    def test_late_flips_are_intervals_over_one_and_a_half_periods(self):
        stats = dt.FlipStats(1 / 60)
        t = 10.0
        for interval in (1 / 60, 1 / 60, 2 / 60, 1 / 60, 1.49 / 60, 4 / 60):
            stats.record(t)
            t += interval
        stats.record(t)
        summary = stats.summary()
        self.assertEqual(summary["n_late_flips"], 2)
        self.assertAlmostEqual(summary["max_flip_interval_s"], 4 / 60, places=12)

    def test_single_flip_has_no_intervals(self):
        stats = dt.FlipStats(1 / 120)
        stats.record(1.0)
        self.assertEqual(stats.summary(), {"n_late_flips": 0, "max_flip_interval_s": None})
        with self.assertRaises(ValueError):
            dt.FlipStats(0)

    def test_nominal_period_prefers_measured_refresh(self):
        self.assertAlmostEqual(dt.nominal_period_s(dt.DisplayInfo(dt.SYNC_VERIFIED, refresh_hz=60.0), 120), 1 / 60)
        self.assertAlmostEqual(dt.nominal_period_s(dt.DisplayInfo(dt.SYNC_DUMMY), 120), 1 / 120)


class MotionClockTests(unittest.TestCase):
    def test_motion_steps_follow_a_fixed_120_hz_clock(self):
        self.assertEqual(task.MOTION_STEP_HZ, 120)
        for hz, frames in ((60, 120), (120, 240), (144, 288), (75, 150)):
            with self.subTest(hz=hz):
                done = 1
                for k in range(1, frames + 1):
                    done += task.motion_steps_due(k / hz, done)
                    self.assertEqual(done, int(np.floor(k / hz * 120 + 1e-6)) + 1)
        self.assertEqual(task.motion_steps_due(1.0, 1), task.MAX_MOTION_STEPS_PER_FRAME)
        self.assertEqual(task.motion_steps_due(-1.0, 1), 0)


def run_vsync_trial(timing, pid=1, block_idx=2, calibration=CAL, state=None, info=None):
    cfg = session_block(pid, block_idx)
    state = state or task.prepare_block_state(cfg, pid, calibration, (None, None, None))
    with ExitStack() as stack:
        timing.install(stack, task)
        task.set_display_info(info or dt.DisplayInfo(dt.SYNC_VERIFIED, refresh_hz=timing.refresh_hz))
        try:
            fonts = dict.fromkeys(("title", "body", "body_bold", "small", "aid_label", "aid", "feedback"))
            row = task.run_single_trial(None, timing, None, (0, 0), fonts, task.key_mapping_for_participant(pid),
                                        cfg, state, 10, 1, 1, "20270101_120000", timing)
        finally:
            task.set_display_info(dt.DisplayInfo(dt.SYNC_UNINITIALISED))
    return row, state


class VsyncTrialLoopTests(unittest.TestCase):
    """The real trial loop with a fake display whose flips block until the next 60 Hz vblank."""

    def test_fake_flip_always_waits_for_the_next_blank(self):
        # Two flips with no time in between (a 0 ms response): one frame apart at every blank,
        # although rounding puts some blanks just below a whole number of frames.
        timing = VsyncFakeTiming(refresh_hz=60)
        timing.flip()
        for _ in range(20000):
            before = timing.t
            timing.flip()
            self.assertAlmostEqual(timing.t - before, timing.period, places=6)

    def test_onset_is_the_first_vblank_and_rt_uses_native_timestamps(self):
        timing = VsyncFakeTiming(refresh_hz=60, draw_s=.004)
        timing.respond_at(.4567895, "D")
        row, _ = run_vsync_trial(timing)
        self.assertEqual(row["stimulus_onset_s"], timing.flips[0])
        self.assertAlmostEqual((row["stimulus_onset_s"] - timing.epoch) * 60, round((row["stimulus_onset_s"] - timing.epoch) * 60), places=6)
        self.assertEqual(row["rt_s"], row["response_timestamp_s"] - row["stimulus_onset_s"])
        self.assertAlmostEqual(row["rt_s"], .4567895, places=12)
        self.assertEqual((row["display_sync"], row["display_refresh_hz"]), ("vsync_verified", 60))
        self.assertEqual(row["n_late_flips"], 0)
        self.assertAlmostEqual(row["max_flip_interval_s"], 1 / 60, places=9)
        # 60 Hz display: two 120 Hz motion steps per frame.
        frames = len(timing.flips)
        self.assertEqual(row["n_motion_steps"], 1 + 2 * (frames - 1))
        self.assertEqual(timing.motion_steps, row["n_motion_steps"])

    def test_stalls_produce_late_flips_without_changing_rt(self):
        for stall, max_frames in ((.008, 1), (.020, 2), (.050, 4)):
            with self.subTest(stall=stall):
                timing = VsyncFakeTiming(refresh_hz=60, draw_s=.004, stall_s=stall)
                timing.respond_at(.9000005, "J")
                row, _ = run_vsync_trial(timing)
                self.assertAlmostEqual(row["rt_s"], .9000005, places=12)
                self.assertAlmostEqual(row["max_flip_interval_s"], max_frames / 60, places=9)
                self.assertEqual(row["n_late_flips"] > 0, max_frames > 1)
                self.assertGreater(row["response_readout_delay_s"], 0)

    def test_staircase_update_runs_outside_the_response_window(self):
        timing = VsyncFakeTiming(refresh_hz=60)
        cfg = session_block(1, 1)                       # CALIBRATION: staircase
        self.assertEqual(cfg["name"], "CALIBRATION")
        state = task.prepare_block_state(cfg, 1, (None, None), (None, None, None))
        calls = []
        original = task.update_staircase_state
        def update(*a, **k):
            calls.append(timing.active)
            return original(*a, **k)
        timing.respond_at(.5, "D")
        with patch.object(task, "update_staircase_state", update):
            row, state = run_vsync_trial(timing, block_idx=1, state=state)
        self.assertEqual(calls, [False])
        self.assertNotEqual(state["delta_mean"], task.DELTA_INIT)


class DisplayCheckOutputTests(unittest.TestCase):
    def test_display_check_csv_has_one_row_with_all_fields(self):
        info = dt.DisplayInfo(dt.SYNC_VERIFIED, refresh_hz=59.94, median_interval_s=1 / 59.94, driver="windows")
        with tempfile.TemporaryDirectory() as td:
            path = task.write_display_check(td, 7, "20270101_120000_PILOT", info)
            self.assertTrue(path.endswith("results_p007_20270101_120000_PILOT_DISPLAY_CHECK.csv"))
            import csv
            with open(path) as f:
                rows = list(csv.DictReader(f))
        self.assertEqual(len(rows), 1)
        self.assertEqual(set(rows[0]), {"participant_id", "run_timestamp", *dt.DISPLAY_CHECK_FIELDS})
        self.assertEqual(rows[0]["sync_mode"], "vsync_verified")

    def test_cli_flag_is_recorded(self):
        self.assertTrue(task.parse_cli_args(["--allow-no-vsync"]).allow_no_vsync)
        self.assertFalse(task.parse_cli_args([]).allow_no_vsync)


class CheckDisplayTimingScriptTests(unittest.TestCase):
    def test_summary_pass_fail_rules(self):
        import check_display_timing as cdt
        ok = dt.DisplayInfo(dt.SYNC_VERIFIED, refresh_hz=60.0)
        intervals = [1 / 60] * 600
        work = [.004] * 600
        self.assertTrue(cdt.summarise(ok, intervals, work)["passed"])
        late = intervals[:]
        late[:7] = [2 / 60] * 7                                  # > 1% late
        self.assertFalse(cdt.summarise(ok, late, work)["passed"])
        self.assertFalse(cdt.summarise(ok, intervals, [.009] * 600)["passed"])   # > 50% of the period
        self.assertFalse(cdt.summarise(dt.DisplayInfo(dt.SYNC_OVERRIDE, refresh_hz=60.0), intervals, work)["passed"])

    def test_dummy_driver_run_writes_json_and_fails(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "display.json"
            run = subprocess.run([sys.executable, str(ROOT / "python" / "check_display_timing.py"), "--windowed",
                                  "--seconds", "0.3", "--output", str(out)],
                                 env={**os.environ, "SDL_VIDEODRIVER": "dummy"}, capture_output=True, text=True,
                                 timeout=120)
            self.assertEqual(run.returncode, 1, run.stderr[-2000:])
            report = json.loads(out.read_text())
            self.assertEqual(report["display"]["sync_mode"], "dummy_driver")
            self.assertFalse(report["summary"]["passed"])
            self.assertGreater(report["summary"]["n_frames"], 5)
            self.assertEqual(report["n_dots"], task.N_DOTS)
            # Never overwritten.
            again = subprocess.run([sys.executable, str(ROOT / "python" / "check_display_timing.py"), "--windowed",
                                    "--seconds", "0.1", "--output", str(out)],
                                   env={**os.environ, "SDL_VIDEODRIVER": "dummy"}, capture_output=True, text=True,
                                   timeout=120)
            self.assertEqual(again.returncode, 2)
            self.assertIn("already exists", again.stderr)


if __name__ == "__main__":
    unittest.main()
