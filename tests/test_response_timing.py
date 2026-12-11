"""Timestamp invariants, task integration and design checks; no native input or study writes."""

from contextlib import contextmanager, ExitStack
import csv
from collections import Counter
import hashlib
import os
from pathlib import Path
import random
import shutil
import subprocess
import sys
import tempfile
import types
import unittest
from unittest.mock import patch

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import numpy as np
import pygame
import questplus_np as q
import response_timing as rt
import virus_task as task

KEYMAP = {"key_black_name": "D", "key_white_name": "J"}


def event(key, time, pressed=True, lag=.05):
    return rt.KeyEvent(key, pressed, time, time + lag)


def window(held=(), duration=5.0):
    w = rt.ResponseWindow(99, held, KEYMAP, rt.PTB_VERSION)
    w.mark_onset(100, duration)
    return w


class TimestampTests(unittest.TestCase):
    def test_original_failure_early_press_is_not_relabelled_as_positive_rt(self):
        w = window()
        w.consume([event("D", 99.990), event("D", 99.995, False), event("J", 100.0005)])
        self.assertEqual(w.response, "WHITE")
        self.assertAlmostEqual(w.result()["rt_s"], .0005, places=12)
        self.assertEqual(w.result()["n_ignored_pre_onset_keydowns"], 1)

    def test_held_key_must_be_released_other_key_is_available(self):
        w = window(held={"D"})
        w.consume([event("D", 100.1), event("J", 100.2)])
        self.assertEqual(w.response, "WHITE")
        w = window(held={"D"})
        w.consume([event("D", 100.1), event("D", 100.2, False), event("D", 100.3)])
        self.assertAlmostEqual(w.result()["rt_s"], .3)

    def test_early_press_held_across_onset_requires_release(self):
        w = window()
        w.consume([event("D", 99.9), event("D", 100.1)])
        self.assertIsNone(w.response)
        w.consume([event("D", 100.2, False), event("D", 100.25)])
        self.assertAlmostEqual(w.result()["rt_s"], .25)

    def test_first_press_by_time_and_stable_equal_time_tie(self):
        w = window()
        w.consume([event("J", 100.2), event("D", 100.1)])
        self.assertEqual(w.response, "BLACK")
        w = window()
        w.consume([event("J", 100.1), event("D", 100.1)])
        self.assertEqual(w.response, "WHITE")
        w.expire(110)
        self.assertEqual(w.response, "WHITE")

    def test_no_floor_and_half_millisecond_difference_survives_csv(self):
        results = []
        for delta in (.000001, .150123456789, .150623456789):
            w = window()
            w.consume([event("D", 100 + delta)])
            results.append(w.result())
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "trial.csv"
            task.write_csv_rows(path, results)
            with path.open() as f:
                restored = list(csv.DictReader(f))
        for before, after in zip(results, restored):
            self.assertEqual(before["rt_s"], float(after["rt_s"]))
            self.assertEqual(before["response_timestamp_s"], float(after["response_timestamp_s"]))
        self.assertAlmostEqual(float(restored[2]["rt_s"]) - float(restored[1]["rt_s"]), .0005, places=12)

    def test_rendering_delays_do_not_change_rt(self):
        for lag in (.008, .020, .050):
            with self.subTest(lag=lag):
                w = window()
                w.consume([event("D", 100.1234567, lag=lag)])
                self.assertAlmostEqual(w.result()["rt_s"], .1234567, places=12)
                self.assertAlmostEqual(w.result()["response_readout_delay_s"], lag, places=12)

    def test_deadline_uses_event_time_not_processing_time(self):
        for delta, expected in ((4.999999, "BLACK"), (5., "TIMEOUT"), (5.000001, "TIMEOUT")):
            w = window()
            w.consume([event("D", 100 + delta, lag=.05)])
            w.expire(105.1)
            self.assertEqual(w.response, expected)
            if expected == "TIMEOUT":
                self.assertIsNone(w.result()["rt_s"])
                self.assertIsNone(w.result()["response_timestamp_s"])
                self.assertIsNone(w.result()["response_readout_delay_s"])

    def test_onset_exactly_is_eligible_and_no_deadline_works(self):
        w = window(duration=None)
        w.expire(10000)
        self.assertIsNone(w.response)
        w.consume([event("D", 100)])
        self.assertEqual(w.result()["rt_s"], 0)

    def test_invalid_clock_or_event_order_fails(self):
        for e in (event("D", float("nan")), rt.KeyEvent("D", True, 101, 100)):
            with self.assertRaises(rt.TimingError):
                window().consume([e])
        w = window()
        w.consume([event("D", 99.9)])
        with self.assertRaises(rt.TimingError):
            w.consume([event("D", 99.8)])

    def test_snapshot_events_and_repeated_downs_are_ignored(self):
        w = window(held={"D"})
        w.consume([event("D", 98.9), event("D", 99), event("D", 100.1)])
        self.assertIsNone(w.response)
        self.assertEqual(w.ignored_early, 0)
        w.consume([event("D", 100.2, False), event("D", 100.3), event("D", 100.4)])
        self.assertAlmostEqual(w.result()["rt_s"], .3)

    def test_deadline_boundaries(self):
        for duration in (1., 3., 5.):
            for offset in (-.000001, 0., .000001):
                with self.subTest(duration=duration, offset=offset):
                    w = window(duration=duration)
                    w.consume([event("D", 100 + duration + offset, lag=.05)])
                    w.expire(100 + duration + .1)
                    self.assertEqual(w.response, "BLACK" if offset < 0 else "TIMEOUT")

    def test_onset_boundaries(self):
        for offset in (-.000001, 0., .000001):
            w = window()
            w.consume([event("D", 100 + offset)])
            if offset < 0:
                self.assertIsNone(w.response)
                self.assertEqual(w.ignored_early, 1)
            else:
                self.assertAlmostEqual(w.result()["rt_s"], offset, places=12)



class FakeTiming:
    """Events happen on an independent clock while drawing/tick advances time."""
    backend_version = rt.PTB_VERSION

    def __init__(self, events=(), stall=0, held=()):
        self.t = 1000.
        self.events = list(events)
        self.stall = stall
        self.held = held
        self.active = False
        self.closed = False
        self.frames = []
        self.borders = []
        self.flips = []

    def now(self):
        return self.t

    @contextmanager
    def trial(self, keymap):
        self.active = True
        try:
            yield rt.ResponseWindow(self.t, self.held, keymap, self.backend_version)
        finally:
            self.active = False
            self.closed = True

    def drain(self):
        ready = [e for e in self.events if e.timestamp_s <= self.t]
        self.events = [e for e in self.events if e.timestamp_s > self.t]
        return [rt.KeyEvent(e.key, e.pressed, e.timestamp_s, self.t) for e in ready]

    def tick(self, fps):
        self.t += 1 / fps + self.stall

    def draw(self, screen, layer, dots, center, payload, ui, ms_left=None):
        self.frames.append((dict(payload), ms_left, self.t))
        self.borders.append(ui.get("border_colour"))
        self.t += .004

    def flip(self):
        self.t += .003
        self.flips.append(self.t)


class ObserverTiming(FakeTiming):
    """
    FakeTiming that answers each trial once, rt_s after onset, like a Weibull
    observer viewing the stimulus the task actually generated.
    """

    def __init__(self, keymap, alpha=.03, beta=2., lapse=.02, seed=0, rt_s=.4):
        super().__init__()
        self.keymap = keymap
        self.params = (alpha, beta, lapse)
        self.rng = np.random.default_rng(seed)
        self.rt_s = rt_s
        self.current = None
        self.window = None

    @contextmanager
    def trial(self, keymap):
        self.active = True
        self.events = []
        try:
            self.window = rt.ResponseWindow(self.t, self.held, keymap, self.backend_version)
            yield self.window
        finally:
            self.active = False
            self.closed = True

    def make_dots(self, n, prop, center, radius):
        n_black = int(round(n * prop))
        stimulus = "BLACK" if n_black > n - n_black else "WHITE"
        self.current = (stimulus, abs(n_black - n // 2) / float(n))
        return [], n_black, n - n_black

    def drain(self):
        w = self.window
        if w is not None and w.onset_s is not None and not self.events and self.current is not None:
            stimulus, delta = self.current
            correct = self.rng.random() < q.weibull_pc(delta, *self.params)
            chosen = stimulus if correct else ("WHITE" if stimulus == "BLACK" else "BLACK")
            key = self.keymap["key_black_name"] if chosen == "BLACK" else self.keymap["key_white_name"]
            self.events = [event(key, w.onset_s + self.rt_s)]
            self.current = None
        return super().drain()


CAL = {"delta_hard": 72 / 3600, "delta_easy": 288 / 3600, "easy_capped": 0, "source": "current", "path": None}


def session_block(pid, block_idx, pilot=False):
    cfg = task.build_blocks_for_participant(pid, pilot=pilot)[block_idx - 1]
    cfg.update(participant_id=pid, block_idx=block_idx)
    return cfg


def fake_dots(n, prop, center, radius):
    n_black = int(round(n * prop))
    return [], n_black, n - n_black


class TaskIntegrationTests(unittest.TestCase):
    def run_trial(self, timing, pid=1, block_idx=2, trial_number=1, cfg_changes=None, pygame_events=None,
                  aid_onset_ms=0, run_timestamp="20270101_120000", state=None, patch_stimulus=True):
        cfg = session_block(pid, block_idx)
        cfg.update(cfg_changes or {})
        if state is None:
            state = task.prepare_block_state(cfg, calibration=CAL)
        def feedback(*args):
            self.assertFalse(timing.active, "Stop acquisition before waiting for feedback.")
            return "TOO SLOW" if args[3] == "TIMEOUT" else "CORRECT"
        patches = [
            ("update_dots", lambda *a: None),
            ("draw_trial_frame", timing.draw),
            ("maybe_show_feedback", feedback),
        ]
        if patch_stimulus:
            patches += [
                ("pick_trial_vblack_prop", lambda *a: (.6, .1)),
                ("make_trial_dots", lambda *a: ([], 60, 40)),
                ("make_aid_recommendation", lambda *a, **k: ("BLACK", True)),
            ]
        else:
            patches.append(("make_trial_dots", fake_dots))
        with ExitStack() as stack:
            stack.enter_context(patch.object(task, "DISH_RADIUS", 200, create=True))
            stack.enter_context(patch.object(task, "AID_ONSET_MS", aid_onset_ms))
            for name, value in patches:
                stack.enter_context(patch.object(task, name, value))
            stack.enter_context(patch.object(pygame.display, "flip", timing.flip))
            stack.enter_context(patch.object(pygame.event, "get", side_effect=pygame_events or (lambda: [])))
            stack.enter_context(patch.object(task, "quit_clean", side_effect=SystemExit))
            row = task.run_single_trial(None, timing, None, (0, 0), {}, task.key_mapping_for_participant(pid),
                                       cfg, state, 10, trial_number, 301, run_timestamp, timing)
        return row, state

    def test_bug_reproduction_and_post_flip_press_is_preserved(self):
        timing = FakeTiming([event("D", 1000.001), event("D", 1000.002, False), event("J", 1000.0075)])
        row, _ = self.run_trial(timing)
        self.assertAlmostEqual(row["stimulus_onset_s"], 1000.007, places=12)
        self.assertAlmostEqual(row["rt_s"], .0005, places=12)
        self.assertEqual(row["n_ignored_pre_onset_keydowns"], 1)
        self.assertEqual(row["response"], "WHITE")

    def test_real_trial_loop_does_not_use_pygame_key_or_frame_timestamp(self):
        for stall in (.008, .02, .05):
            with self.subTest(stall=stall):
                timing = FakeTiming([event("D", 1000.157123456)], stall=stall)
                row, _ = self.run_trial(timing, pygame_events=lambda: [pygame.event.Event(pygame.KEYDOWN, key=pygame.K_j, mod=0)])
                self.assertEqual(row["response"], "BLACK")
                self.assertAlmostEqual(row["rt_s"], .150123456, places=11)
                self.assertGreaterEqual(row["response_readout_delay_s"], 0)

    def test_both_mappings_and_every_block_type_record_design_fields(self):
        for pid in (1, 2, 7, 36):
            for block_idx in (1, 2, 3, 4, 5, 14, 15):
                with self.subTest(pid=pid, block=block_idx):
                    cfg = session_block(pid, block_idx)
                    state = task.prepare_block_state(cfg, calibration=CAL)
                    plan = dict(state["trial_plan"][0])
                    km = task.key_mapping_for_participant(pid)
                    key = km["key_black_name"] if plan["stimulus"] == "BLACK" else km["key_white_name"]
                    timing = FakeTiming([event(key, 1000.1)])
                    row, state = self.run_trial(timing, pid, block_idx, state=state, patch_stimulus=False)
                    btype = task.block_type(cfg)
                    self.assertTrue(row["correct"])
                    self.assertEqual(row["stimulus"], plan["stimulus"])
                    self.assertEqual(row["trial_deadline_s"], 5.0)
                    self.assertEqual(timing.frames[0][1], 5000)
                    self.assertEqual(row["keymap_flip"], pid % 2 == 0)
                    self.assertEqual(row["block_type"], btype)
                    self.assertEqual(row["counterbalance_row"], (pid - 1) % 36 + 1)
                    self.assertEqual(row["auto_on"], int(cfg["AUTOMATION_ON"]))
                    self.assertEqual(abs(row["n_vblack"] - 1800), round(row["delta_used"] * 3600))
                    if btype == "RUN":
                        self.assertEqual(row["run_type"], cfg["RUN_TYPE"])
                        self.assertEqual(row["border_colour"], cfg["BORDER_COLOUR_NAME"])
                        self.assertEqual(row["aid_correct"], plan["aid_correct_planned"])
                        self.assertEqual(row["aid_label"] == row["stimulus"], plan["aid_correct_planned"])
                        self.assertEqual(row["delta_used"], CAL[f"delta_{plan['difficulty']}"])
                        self.assertTrue(timing.frames[0][0]["visible"])
                        self.assertEqual(row["aid_onset_ms_rel"], 0)
                        self.assertEqual(set(timing.borders), {cfg["BORDER_COLOUR"]})
                    else:
                        self.assertIsNone(row["aid_label"])
                        self.assertIsNone(row["aid_onset_ms_rel"])
                        self.assertEqual(set(timing.borders), {None})
                    if btype == "CALIBRATION":
                        self.assertEqual(row["qp_is_warmup"], 1)
                        self.assertEqual(row["delta_used"], .2)
                        self.assertIsNone(row["qp_delta_chosen"])
                        self.assertIsNone(row["delta_hard"])
                        self.assertEqual(state["n_fit_trials"], 0)
                    if btype == "MANUAL":
                        self.assertEqual(timing.frames[0][0]["mode"], "masked")
                        self.assertEqual(row["calibration_source"], "current")
                        self.assertEqual((row["delta_hard"], row["delta_easy"]), (CAL["delta_hard"], CAL["delta_easy"]))

    def test_timeout_and_pre_deadline_response_retrieved_after_deadline(self):
        row, _ = self.run_trial(FakeTiming(stall=.05), cfg_changes={"TRIAL_DEADLINE_MS": 25})
        self.assertEqual(row["response"], "TIMEOUT")
        self.assertIs(row["correct"], False)   # timeouts count as incorrect
        self.assertIsNone(row["rt_s"])
        timing = FakeTiming([event("D", 1000.0319)], stall=.05)
        row, _ = self.run_trial(timing, cfg_changes={"TRIAL_DEADLINE_MS": 25})
        self.assertEqual(row["response"], "BLACK")
        self.assertAlmostEqual(row["rt_s"], .0249, places=11)

    def test_initial_render_time_does_not_consume_deadline(self):
        timing = FakeTiming([event("D", 1000.040)])
        original_draw = timing.draw
        def slow_first(*a, **k):
            if not timing.frames:
                timing.t += .030
            return original_draw(*a, **k)
        timing.draw = slow_first
        row, _ = self.run_trial(timing, cfg_changes={"TRIAL_DEADLINE_MS": 25})
        self.assertEqual(row["response"], "BLACK")
        self.assertAlmostEqual(row["rt_s"], .003, places=11)

    def test_five_second_deadline_in_real_trial_loop(self):
        duration = 5.
        for block_idx in (2, 3):
            for offset in (-.000001, 0., .000001):
                with self.subTest(block=block_idx, offset=offset):
                    # A binary-exact first flip makes equality at the deadline
                    # independent of accumulated fake draw/flip float additions.
                    onset = 1000.125
                    timing = FakeTiming([event("D", onset + duration + offset)], stall=.05)
                    original_flip = timing.flip
                    def flip():
                        original_flip()
                        if len(timing.flips) == 1:
                            timing.t = onset
                            timing.flips[-1] = onset
                    timing.flip = flip
                    row, _ = self.run_trial(timing, block_idx=block_idx)
                    self.assertEqual(row["stimulus_onset_s"], onset)
                    self.assertEqual(row["trial_deadline_s"], duration)
                    self.assertEqual(row["response"], "BLACK" if offset < 0 else "TIMEOUT")
                    self.assertGreater(timing.now(), row["stimulus_onset_s"] + duration)
                    if offset < 0:
                        self.assertAlmostEqual(row["rt_s"], duration + offset, places=11)
                    else:
                        for field in ("rt_s", "response_timestamp_s", "response_readout_delay_s"):
                            self.assertIsNone(row[field])
                        self.assertIs(row["correct"], False)

    def test_queue_is_active_during_preparation_and_first_flip(self):
        timing = FakeTiming([event("D", 1000.15)])
        original_draw = timing.draw
        def slow_first(*args, **kwargs):
            self.assertTrue(timing.active)
            if not timing.frames:
                timing.t += .1
                timing.events[:0] = [event("J", 1000.05), event("J", 1000.06, False)]
            return original_draw(*args, **kwargs)
        timing.draw = slow_first
        row, _ = self.run_trial(timing)
        self.assertAlmostEqual(row["stimulus_onset_s"], 1000.107, places=11)
        self.assertAlmostEqual(row["rt_s"], .043, places=11)
        self.assertEqual(row["n_ignored_pre_onset_keydowns"], 1)

    def test_held_keys_and_first_response_in_actual_trial(self):
        cases = [
            ([event("D", 1000.1), event("J", 1000.101)], {"D"}, "WHITE", .094),
            ([event("D", 1000.1), event("D", 1000.11, False), event("D", 1000.12)], {"D"}, "BLACK", .113),
            ([event("D", 1000.1), event("J", 1000.101)], set(), "BLACK", .093),
            ([event("J", 1000.1), event("D", 1000.1)], set(), "WHITE", .093),
        ]
        for events, held, expected, expected_rt in cases:
            with self.subTest(expected=expected, held=held):
                row, _ = self.run_trial(FakeTiming(events, stall=.2, held=held))
                self.assertEqual(row["response"], expected)
                self.assertAlmostEqual(row["rt_s"], expected_rt, places=11)

    def test_delayed_advice_and_no_deadline(self):
        timing = FakeTiming([event("D", 1000.2)])
        row, _ = self.run_trial(timing, block_idx=3, aid_onset_ms=50, cfg_changes={"TRIAL_DEADLINE_MS": None})
        self.assertFalse(timing.frames[0][0]["visible"])
        self.assertTrue(any(p["visible"] for p, _, _ in timing.frames))
        self.assertTrue(all(left is None for _, left, _ in timing.frames))
        self.assertEqual(row["response"], "BLACK")
        first_aid_index = next(i for i, (p, _, _) in enumerate(timing.frames) if p["visible"])
        expected = (timing.flips[first_aid_index] - 1000.007) * 1000
        self.assertAlmostEqual(row["aid_onset_ms_rel"], expected, places=9)
        self.assertGreaterEqual(row["aid_onset_ms_rel"], 50)

    def test_response_before_delayed_advice_leaves_realised_onset_missing(self):
        timing = FakeTiming([event("D", 1000.008)])
        row, _ = self.run_trial(timing, block_idx=3, aid_onset_ms=500)
        self.assertTrue(all(not p["visible"] for p, _, _ in timing.frames))
        self.assertEqual(row["aid_onset_ms"], 500)
        self.assertIsNone(row["aid_onset_ms_rel"])

    def test_advanced_advice_has_signed_onset_and_ignores_preview_keys(self):
        timing = FakeTiming([event("J", 1000.02), event("J", 1000.03, False), event("D", 1000.2)])
        def preview(screen, clock, aid, ui, delay, now):
            self.assertTrue(timing.active)
            self.assertEqual(delay, -50)
            timing.t += .05
            return True, 1000.01
        with patch.object(task, "maybe_run_advanced_aid_phase", preview):
            row, _ = self.run_trial(timing, block_idx=3, aid_onset_ms=-50)
        self.assertAlmostEqual(row["stimulus_onset_s"], 1000.057, places=11)
        self.assertAlmostEqual(row["aid_onset_ms_rel"], -47., places=8)
        self.assertAlmostEqual(row["rt_s"], .143, places=11)
        self.assertEqual(row["n_ignored_pre_onset_keydowns"], 1)
        self.assertTrue(timing.frames[0][0]["visible"])

    def test_hard_quit_before_and_after_onset_always_stops_queue(self):
        quit_event = pygame.event.Event(pygame.KEYDOWN, key=pygame.K_q, mod=pygame.KMOD_ALT)
        for batches in ([[quit_event]], [[], [quit_event]]):
            timing = FakeTiming()
            with self.assertRaises(SystemExit):
                self.run_trial(timing, pygame_events=batches)
            self.assertTrue(timing.closed)
            self.assertFalse(timing.active)

    def test_render_error_stops_acquisition(self):
        timing = FakeTiming()
        def fail(*a, **k):
            raise ValueError("render failed")
        timing.draw = fail
        with self.assertRaisesRegex(ValueError, "render failed"):
            self.run_trial(timing)
        self.assertTrue(timing.closed)

    def test_advanced_advice_timestamp_is_after_first_flip(self):
        timing = FakeTiming()
        screen = types.SimpleNamespace(fill=lambda *a: None)
        ui = {"fonts": {"small": None, "aid_label": None, "aid": None}, "trials_left": 10, "n_trials": 10,
              "border_colour": None}
        aid = dict(label="BLACK")
        with ExitStack() as stack:
            for name in ("draw_progress_bar", "draw_samples_left_label", "draw_aid_recommendation_top_center"):
                stack.enter_context(patch.object(task, name))
            stack.enter_context(patch.object(pygame.event, "get", return_value=[]))
            stack.enter_context(patch.object(pygame.display, "flip", timing.flip))
            visible, onset = task.maybe_run_advanced_aid_phase(screen, timing, aid, ui, -20, timing.now)
        self.assertTrue(visible)
        self.assertAlmostEqual(onset, 1000 + 1/task.FPS + .003, places=10)
        self.assertGreaterEqual(timing.t - onset, .020)


class BlockAndSessionTests(unittest.TestCase):
    """Whole blocks and a whole pilot session through the real trial loop."""

    def block_patches(self, stack, timing):
        stack.enter_context(patch.object(task, "DISH_RADIUS", 200, create=True))
        for name, value in (
            ("make_trial_dots", timing.make_dots),
            ("update_dots", lambda *a: None),
            ("draw_trial_frame", timing.draw),
            ("maybe_show_feedback", lambda *a: None),
        ):
            stack.enter_context(patch.object(task, name, value))
        stack.enter_context(patch.object(pygame.display, "flip", timing.flip))
        stack.enter_context(patch.object(pygame.event, "get", return_value=[]))
        stack.enter_context(patch.object(task, "quit_clean", side_effect=SystemExit))

    def run_block(self, cfg, timing, calibration=CAL):
        state = task.prepare_block_state(cfg, calibration=calibration, rng=random.Random(5), qp_seed=5)
        km = task.key_mapping_for_participant(cfg["participant_id"])
        rows = []
        with ExitStack() as stack:
            self.block_patches(stack, timing)
            for t in range(cfg["N_TRIALS"]):
                rows.append(task.run_single_trial(None, timing, None, (0, 0), {}, km, cfg, state,
                                                  cfg["N_TRIALS"] - t, t + 1, t + 1, "20270301_100000", timing))
        return rows, state

    def test_calibration_block_fits_quest_plus_and_round_trips_levels(self):
        cfg = session_block(3, 1)
        timing = ObserverTiming(task.key_mapping_for_participant(3), alpha=.03, beta=2., lapse=.02, seed=3)
        rows, state = self.run_block(cfg, timing)
        n_warm = task.CALIBRATION_WARMUP_TRIALS
        self.assertEqual(len(rows), n_warm + task.CALIBRATION_FIT_TRIALS)
        self.assertEqual(state["n_fit_trials"], task.CALIBRATION_FIT_TRIALS)
        warm = [r["delta_used"] for r in rows[:n_warm]]
        self.assertEqual(warm, sorted(warm, reverse=True))
        self.assertTrue(all(r["qp_is_warmup"] == 1 and r["qp_delta_chosen"] is None for r in rows[:n_warm]))
        domain = set(np.round(q.default_stim_domain() * 3600).astype(int))
        for r in rows[n_warm:]:
            self.assertEqual(r["qp_is_warmup"], 0)
            self.assertEqual(r["qp_delta_chosen"], r["delta_used"])
            self.assertIn(round(r["delta_used"] * 3600), domain)
            self.assertEqual(abs(r["n_vblack"] - 1800), round(r["delta_used"] * 3600))
        self.assertEqual(Counter(r["stimulus"] for r in rows), {"BLACK": 210, "WHITE": 210})
        with tempfile.TemporaryDirectory() as td:
            cfg["block_idx"] = 1
            cal = task.write_calibration_summary(td, 3, "20270301_100000", cfg, state)
            acc_hard = float(q.weibull_pc(cal["delta_hard"], .03, 2., .02))
            acc_easy = float(q.weibull_pc(cal["delta_easy"], .03, 2., .02))
            self.assertLess(abs(acc_hard - .65), .07)
            self.assertLess(abs(acc_easy - .95), .04)
            self.assertEqual(cal["source"], "current")
            loaded = task.resolve_saved_calibration(3, output_dir=td)
            self.assertEqual((loaded["delta_hard"], loaded["delta_easy"], loaded["easy_capped"], loaded["source"]),
                             (cal["delta_hard"], cal["delta_easy"], cal["easy_capped"], "file"))
            fallback = task.resolve_saved_calibration(3, output_dir=td, pilot=True)
            self.assertEqual(fallback["source"], "fallback")
            with open(cal["path"]) as f:
                summary = next(csv.DictReader(f))
            self.assertEqual(summary["qp_selection"], task.QP_SELECTION)
            self.assertEqual(summary["qp_prior"], "calibration_prior.json")
            self.assertEqual(int(summary["n_fit_trials"]), task.CALIBRATION_FIT_TRIALS)

    def test_aided_runs_deliver_the_planned_aid_accuracy_and_border(self):
        for block_idx in (3, 4, 5):
            cfg = session_block(8, block_idx)
            with self.subTest(run_type=cfg["RUN_TYPE"]):
                timing = ObserverTiming(task.key_mapping_for_participant(8), seed=block_idx)
                rows, _ = self.run_block(cfg, timing)
                hard_expected, easy_expected = task.aid_correct_counts(cfg["RUN_TYPE"], cfg["RUN_OCCURRENCE"], 100)
                cells = Counter((r["difficulty"], r["aid_correct"]) for r in rows)
                self.assertEqual((cells[("hard", True)], cells[("easy", True)]), (hard_expected, easy_expected))
                self.assertEqual(sum(r["aid_correct"] for r in rows), 80)
                self.assertEqual(set(Counter((r["difficulty"], r["stimulus"]) for r in rows).values()), {25})
                for r in rows:
                    self.assertEqual(r["aid_correct"], r["aid_correct_planned"])
                    self.assertEqual(r["aid_label"] == r["stimulus"], r["aid_correct"])
                    self.assertEqual(r["delta_used"], CAL[f"delta_{r['difficulty']}"])
                    self.assertEqual(r["border_colour"], cfg["BORDER_COLOUR_NAME"])
                    self.assertEqual(r["run_idx"], block_idx - 2)
                self.assertEqual(set(timing.borders), {cfg["BORDER_COLOUR"]})

    def test_manual_block_masks_aid_and_writes_check_summary(self):
        cfg = session_block(4, 2)
        timing = ObserverTiming(task.key_mapping_for_participant(4), seed=9)
        rows, _ = self.run_block(cfg, timing)
        self.assertTrue(all(r["aid_label"] is None and r["auto_on"] == 0 for r in rows))
        self.assertEqual({p["mode"] for p, _, _ in timing.frames}, {"masked"})
        self.assertEqual(Counter((r["difficulty"], r["stimulus"]) for r in rows),
                         {("hard", "BLACK"): 25, ("hard", "WHITE"): 25, ("easy", "BLACK"): 25, ("easy", "WHITE"): 25})
        with tempfile.TemporaryDirectory() as td:
            summary = task.write_manual_check_summary(td, 4, "20270301_100000", cfg, rows, CAL)
            self.assertEqual([s["difficulty"] for s in summary], ["hard", "easy"])
            self.assertEqual([s["n_trials"] for s in summary], [50, 50])
            self.assertEqual([s["delta_used"] for s in summary], [CAL["delta_hard"], CAL["delta_easy"]])
            self.assertEqual(len(list(Path(td).glob("*_b02_MANUAL_PRE_MANUAL_CHECK.csv"))), 1)

    def run_session(self, workdir, argv, pid=5, run_ts="20270301_100000"):
        """run_experiment() for a pilot session with screens stubbed out."""
        args = task.parse_cli_args(argv)
        def fake_display(allow_no_vsync=False):
            info = task.display_timing.DisplayInfo(task.display_timing.SYNC_DUMMY, driver="dummy")
            task.set_display_info(info)
            return pygame.Surface((1280, 720)), info
        timing = ObserverTiming(task.key_mapping_for_participant(pid), seed=pid)
        intros = []
        def intro(screen, clock, fonts, cfg, *keys):
            intros.append((cfg["name"], cfg["SHOW_FULL_INTRO"], cfg.get("BORDER_COLOUR")))
            task.set_active_border(cfg.get("BORDER_COLOUR") if task.is_run_block(cfg) else None)
        cwd = os.getcwd()
        os.chdir(workdir)
        try:
            with ExitStack() as stack:
                self.block_patches(stack, timing)
                for name, value in (("WIDTH", 1280), ("HEIGHT", 720), ("UI_SCALE", 1.0)):
                    stack.enter_context(patch.object(task, name, value, create=True))
                for name, value in (
                    ("run_ts", run_ts),
                    ("create_display_surface", fake_display),
                    ("initialize_ui_metrics", lambda screen: None),
                    ("load_ui_fonts", lambda: dict.fromkeys(("title", "body", "body_bold", "small", "aid_label", "aid"))),
                    ("run_participant_number_screen", lambda *a: {"participant": pid}),
                    ("show_block_intro", intro),
                    ("fixation_cross_screen", lambda *a: None),
                    ("show_block_complete_screen", lambda *a, **k: None),
                    ("run_slider_question_screen", lambda **k: 70),
                    ("run_likert_question", lambda *a, **k: 4),
                    ("run_questionnaire_intro_screen", lambda **k: None),
                    ("draw_center_lines", lambda *a, **k: None),
                    ("wait_for_keypress", lambda *a, **k: None),
                ):
                    stack.enter_context(patch.object(task, name, value))
                stack.enter_context(patch.object(pygame.time, "Clock", return_value=timing))
                stack.enter_context(patch.object(pygame.display, "set_caption"))
                stack.enter_context(patch.object(pygame.event, "set_grab"))
                stack.enter_context(patch.object(pygame.mouse, "set_visible"))
                with self.assertRaises(SystemExit):
                    task.run_experiment(args, timing)
        finally:
            os.chdir(cwd)
            task.set_active_border(None)
        return intros

    def collate(self, source, dest, *extra):
        return subprocess.run([shutil.which("Rscript"), str(ROOT / "collate_data.R"), str(source), str(dest), *extra],
                              capture_output=True, text=True, timeout=120)

    def test_pilot_session_end_to_end_with_resume_and_collation(self):
        with tempfile.TemporaryDirectory() as td:
            td = Path(td)
            intros = self.run_session(td, ["--pilot"])
            out = td / "output"
            ts = "20270301_100000_PILOT"
            self.assertEqual([name for name, _, _ in intros], list(task.SESSION_BLOCK_NAMES))
            full = {name: flag for name, flag, _ in intros}
            self.assertTrue(full["CALIBRATION"] and full["RUN01"])
            self.assertFalse(full["MANUAL_PRE"] or full["RUN02"] or full["MANUAL_POST"])
            with (out / f"results_p005_{ts}_b00_ALL.csv").open() as f:
                rows = list(csv.DictReader(f))
            pilot = task.PILOT_SETTINGS
            n_cal = pilot["CALIBRATION_WARMUP_TRIALS"] + pilot["CALIBRATION_FIT_TRIALS"]
            self.assertEqual(len(rows), n_cal + 2 * pilot["MANUAL_N_TRIALS"] + 12 * pilot["RUN_N_TRIALS"])
            self.assertEqual({r["pilot"] for r in rows}, {"1"})
            self.assertEqual({r["run_timestamp"] for r in rows}, {ts})
            self.assertTrue((out / f"calibration_p005_{ts}_PF.csv").exists())
            self.assertEqual(len(list(out.glob(f"results_p005_{ts}_b*_MANUAL_*_MANUAL_CHECK.csv"))), 2)
            run_rows = [r for r in rows if r["block_type"] == "RUN"]
            self.assertEqual(sum(r["aid_correct"] == "True" for r in run_rows), 12 * 8)
            self.assertEqual({r["block_idx"] for r in rows if r["block"] == "RUN05"}, {"7"})

            # A resumed launch reloads the saved calibration ...
            self.run_session(td, ["--pilot", "--start-block", "MANUAL_POST"], run_ts="20270301_120000")
            ts2 = "20270301_120000_PILOT"
            with (out / f"results_p005_{ts2}_b00_ALL.csv").open() as f:
                resumed = list(csv.DictReader(f))
            with (out / f"calibration_p005_{ts}_PF.csv").open() as f:
                pf = next(csv.DictReader(f))
            self.assertEqual({r["calibration_source"] for r in resumed}, {"file"})
            self.assertEqual({float(r["delta_easy"]) for r in resumed}, {float(pf["delta_easy"])})
            self.assertEqual({r["block_idx"] for r in resumed}, {"15"})
            # ... and continues the session's global_trial numbering.
            self.assertEqual([int(r["global_trial"]) for r in resumed],
                             list(range(len(rows) - pilot["MANUAL_N_TRIALS"] + 1, len(rows) + 1)))
            self.assertEqual([int(r["global_trial"]) for r in rows], list(range(1, len(rows) + 1)))
            self.assertTrue((out / f"results_p005_{ts2}_DISPLAY_CHECK.csv").exists())

            if not shutil.which("Rscript"):
                self.skipTest("Rscript required for collation")
            dest = td / "collated"
            # ... collation refuses pilot data by default and duplicate blocks always.
            run = self.collate(out, dest)
            self.assertNotEqual(run.returncode, 0)
            self.assertIn("No complete trial exports", run.stderr)
            run = self.collate(out, dest, "--include-pilot")
            self.assertNotEqual(run.returncode, 0)
            self.assertIn("p5 MANUAL_POST", run.stderr)
            for path in out.glob(f"*{ts2}*"):
                path.unlink()
            run = self.collate(out, dest, "--include-pilot")
            self.assertEqual(run.returncode, 0, run.stderr[-4000:])
            with (dest / "data_complementarity_all.csv").open() as f:
                collated = list(csv.DictReader(f))
            self.assertEqual(len(collated), len(rows))
            for before, after in zip(rows, collated):
                for field in ("rt_s", "stimulus_onset_s", "response_timestamp_s", "delta_used", "run_type"):
                    self.assertEqual(after[field], before[field] if before[field] != "" else "NA")
            counts = {}
            for name in ("data_complementarity.csv", "data_complementarity_sliders_all.csv",
                         "data_complementarity_postrun_all.csv", "data_complementarity_calibration.csv",
                         "data_complementarity_display_checks.csv", "input_manifest.csv", "source_checksums.csv"):
                with (dest / name).open() as f:
                    counts[name] = len(list(csv.DictReader(f)))
            self.assertEqual(counts["data_complementarity.csv"], len(rows))
            self.assertEqual(counts["data_complementarity_sliders_all.csv"], 3 + 12 * 2)
            self.assertEqual(counts["data_complementarity_postrun_all.csv"], 12 * len(task.QUESTION_ITEMS))
            self.assertEqual(counts["data_complementarity_calibration.csv"], 1)
            self.assertEqual(counts["input_manifest.csv"], 5)
            self.assertEqual(counts["data_complementarity_display_checks.csv"], 1)
            self.assertEqual({r["display_sync"] for r in collated}, {"dummy_driver"})
            self.assertEqual({r["correct"] for r in collated} | {"TRUE", "FALSE"}, {"TRUE", "FALSE"})
            with (dest / "input_manifest.csv").open() as f:
                for record in csv.DictReader(f):
                    self.assertEqual(record["md5"], hashlib.md5(Path(record["path"]).read_bytes()).hexdigest())

            sliders = next(out.glob(f"*{ts}_b00_POSTBLOCK_SLIDERS_ALL.csv"))
            contents = sliders.read_text()
            sliders.write_text(contents.replace(ts, "20270302_100000_PILOT"))
            run = self.collate(out, dest, "--include-pilot")
            self.assertNotEqual(run.returncode, 0)
            self.assertIn("Mismatched run", run.stderr)


class NativeAdapterContractTests(unittest.TestCase):
    def fake_ptb(self, fail=None, events=()):
        calls = []
        pending = list(events)
        def hid(name, *args):
            calls.append((name, args))
            if name == fail:
                raise RuntimeError("native failure")
            if name == "KbCheck":
                return 0, 100., np.zeros((1, 256))
            if name == "KbQueueGetEvent":
                return (pending.pop(0), len(pending)) if pending else (np.empty((0, 0)), 0)
        return types.SimpleNamespace(GetSecs=lambda: 100.1, PsychHID=hid, pending=pending), calls

    def context(self, ptb, platform="darwin", backend_version=rt.PTB_VERSION):
        stack = ExitStack()
        stack.enter_context(patch.dict(sys.modules, psychtoolbox=ptb))
        stack.enter_context(patch.object(rt, "version", return_value=backend_version))
        stack.enter_context(patch.object(sys, "platform", platform))
        return stack

    def test_native_shapes_masks_and_cleanup_both_platforms(self):
        for platform in ("darwin", "win32"):
            ptb, calls = self.fake_ptb()
            with self.context(ptb, platform), rt.PsychtoolboxKeyboard() as backend:
                with backend.trial(KEYMAP) as w:
                    self.assertEqual(w.held_keys, set())
                    self.assertEqual(backend.drain(), [])
            mask = next(args[1] for name, args in calls if name == "KbQueueCreate")
            self.assertEqual(set(np.flatnonzero(mask) + 1), set(rt.KEY_CODES[platform].values()))
            self.assertEqual(calls[-1][0], "KbQueueRelease")
            self.assertEqual(sum(n == "KbQueueStart" for n, _ in calls), 2)

    def test_failed_startup_releases_queue_and_does_not_fallback(self):
        ptb, calls = self.fake_ptb(fail="KbCheck")
        with self.context(ptb), self.assertRaisesRegex(rt.TimingError, "No frame-polling fallback"):
            with rt.PsychtoolboxKeyboard():
                self.fail("Must not enter task with failed native input")
        self.assertEqual([n for n, _ in calls][-2:], ["KbQueueStop", "KbQueueRelease"])

    def test_adapter_preserves_native_timestamp_and_records_readout_separately(self):
        ptb, _ = self.fake_ptb()
        with self.context(ptb), rt.PsychtoolboxKeyboard() as backend:
            with backend.trial(KEYMAP) as w:
                w.mark_onset(100.05, 5)
                ptb.pending.extend([
                    dict(Keycode=7, Pressed=1, Time=100.075123456),
                    dict(Keycode=13, Pressed=1, Time=100.075623456),
                ])
                w.consume(backend.drain())
                self.assertEqual(w.response, "BLACK")
                self.assertAlmostEqual(w.result()["rt_s"], .025123456, places=12)
                self.assertAlmostEqual(w.result()["response_readout_delay_s"], .024876544, places=12)

    def test_exception_inside_trial_stops_and_releases_native_queue(self):
        ptb, calls = self.fake_ptb()
        with self.context(ptb), self.assertRaises(SystemExit):
            with rt.PsychtoolboxKeyboard() as backend:
                with backend.trial(KEYMAP):
                    raise SystemExit()
        self.assertEqual([n for n, _ in calls][-2:], ["KbQueueStop", "KbQueueRelease"])

    def test_unvalidated_version_is_rejected(self):
        ptb, calls = self.fake_ptb()
        with self.context(ptb, backend_version="0.0"), self.assertRaises(rt.TimingError):
            with rt.PsychtoolboxKeyboard():
                self.fail()
        self.assertEqual(calls, [])

    def test_missing_backend_fails_without_entering_task(self):
        from importlib.metadata import PackageNotFoundError
        with patch.object(rt, "version", side_effect=PackageNotFoundError("psychtoolbox")):
            with self.assertRaisesRegex(rt.TimingError, "No frame-polling fallback"):
                with rt.PsychtoolboxKeyboard():
                    self.fail("Missing backend must prevent task entry")

    def test_native_held_snapshot_uses_platform_key_codes(self):
        for platform in ("darwin", "win32"):
            ptb, calls = self.fake_ptb()
            original = ptb.PsychHID
            def hid(name, *args):
                if name == "KbCheck":
                    state = np.zeros((1, 256))
                    state[0, rt.KEY_CODES[platform]["D"] - 1] = 1
                    return 1, 100., state
                return original(name, *args)
            ptb.PsychHID = hid
            with self.context(ptb, platform), rt.PsychtoolboxKeyboard() as backend:
                with backend.trial(KEYMAP) as w:
                    self.assertEqual(w.held_keys, {"D"})

    def test_main_releases_backend_and_pygame_on_completion_or_exception(self):
        for failure in (None, SystemExit(), ValueError("render failed"), rt.TimingError("queue failed")):
            ptb, calls = self.fake_ptb()
            with self.subTest(failure=failure), self.context(ptb), ExitStack() as stack:
                stack.enter_context(patch.object(task, "parse_cli_args"))
                stack.enter_context(patch.object(pygame, "init"))
                repeat = stack.enter_context(patch.object(pygame.key, "set_repeat"))
                quit_mock = stack.enter_context(patch.object(pygame, "quit"))
                stack.enter_context(patch.object(task, "run_experiment", side_effect=failure))
                if failure is None:
                    task.main()
                else:
                    expected = SystemExit if isinstance(failure, rt.TimingError) else type(failure)
                    with self.assertRaises(expected):
                        task.main()
                repeat.assert_called_once_with()
                quit_mock.assert_called_once_with()
                self.assertEqual(calls[-1][0], "KbQueueRelease")


class DesignAndImportTests(unittest.TestCase):
    def test_counterbalance_cycle_is_complete_and_repeats_every_36(self):
        allocations = [task.counterbalance_allocation_for_participant(p) for p in range(1, 37)]
        cells = [(a["run_order_idx"], a["colour_mapping_idx"], a["key_flip"]) for a in allocations]
        expected = [(order, colour, flip) for order in range(6) for colour in range(3) for flip in (False, True)]
        self.assertEqual(cells, expected)
        self.assertEqual([a["counterbalance_row"] for a in allocations], list(range(1, 37)))
        self.assertEqual(task.counterbalance_allocation_for_participant(37), allocations[0])
        self.assertEqual(task.counterbalance_allocation_for_participant(72), allocations[-1])
        for pid in (1, 2):
            self.assertEqual(task.key_mapping_for_participant(pid)["flip"], pid == 2)

    def test_run_sequences_rotate_without_back_to_back_repeats(self):
        seen_first = Counter()
        for pid in range(1, 37):
            blocks = task.build_blocks_for_participant(pid)
            runs = [b for b in blocks if task.is_run_block(b)]
            sequence = [b["RUN_TYPE"] for b in runs]
            self.assertEqual(len(sequence), 12)
            self.assertEqual(Counter(sequence), {t: 4 for t in task.RUN_TYPE_ORDER})
            self.assertTrue(all(a != b for a, b in zip(sequence, sequence[1:])), sequence)
            for cycle in range(4):
                self.assertEqual(set(sequence[3 * cycle:3 * cycle + 3]), set(task.RUN_TYPE_ORDER))
            self.assertEqual([b["RUN_IDX"] for b in runs], list(range(1, 13)))
            for run_type in task.RUN_TYPE_ORDER:
                self.assertEqual([b["RUN_OCCURRENCE"] for b in runs if b["RUN_TYPE"] == run_type], [0, 1, 2, 3])
            seen_first[sequence[0]] += 1
        self.assertEqual(set(seen_first.values()), {12})

    def test_colour_mapping_fixed_within_and_balanced_across_participants(self):
        pairs = Counter()
        for pid in range(1, 37):
            runs = [b for b in task.build_blocks_for_participant(pid) if task.is_run_block(b)]
            mapping = {}
            for b in runs:
                mapping.setdefault(b["RUN_TYPE"], set()).add((b["BORDER_COLOUR_NAME"], b["BORDER_COLOUR"]))
            self.assertTrue(all(len(v) == 1 for v in mapping.values()))
            colours = [next(iter(v))[0] for v in mapping.values()]
            self.assertEqual(sorted(colours), ["skyblue", "vermillion", "yellow"])
            pairs.update((t, next(iter(v))[0]) for t, v in mapping.items())
        self.assertEqual(set(pairs.values()), {12})

    def test_run_schedules_have_exact_counts(self):
        targets = {"shared": (.65, .95), "complementary": (.95, .65), "independent": (.80, .80)}
        for n_trials in (100, task.PILOT_SETTINGS["RUN_N_TRIALS"]):
            for run_type, (acc_hard, acc_easy) in targets.items():
                with self.subTest(n=n_trials, run_type=run_type):
                    totals = Counter()
                    for occurrence in range(4):
                        plan = task.build_run_schedule(run_type, occurrence, n_trials, rng=random.Random(occurrence))
                        cells = Counter((t["difficulty"], t["aid_correct_planned"]) for t in plan)
                        self.assertEqual(len(plan), n_trials)
                        self.assertEqual(cells[("hard", True)] + cells[("hard", False)], n_trials // 2)
                        self.assertEqual(cells[("hard", True)] + cells[("easy", True)], round(.8 * n_trials))
                        colours = Counter((t["difficulty"], t["stimulus"]) for t in plan)
                        for difficulty in ("hard", "easy"):
                            self.assertLessEqual(abs(colours[(difficulty, "BLACK")] - colours[(difficulty, "WHITE")]), 1)
                        totals.update(cells)
                    per_type = 4 * (n_trials // 2)
                    self.assertAlmostEqual(totals[("hard", True)] / per_type, acc_hard, places=9)
                    self.assertAlmostEqual(totals[("easy", True)] / per_type, acc_easy, places=9)
        self.assertEqual([task.aid_correct_counts("shared", i, 100) for i in range(4)],
                         [(33, 47), (32, 48), (33, 47), (32, 48)])
        self.assertEqual([task.aid_correct_counts("complementary", i, 100) for i in range(4)],
                         [(47, 33), (48, 32), (47, 33), (48, 32)])
        full = task.build_run_schedule("shared", 0, 100, rng=random.Random(1))
        self.assertEqual(set(Counter((t["difficulty"], t["stimulus"]) for t in full).values()), {25})

    def test_session_structure_and_pilot_scaling(self):
        blocks = task.build_blocks_for_participant(11)
        self.assertEqual(tuple(b["name"] for b in blocks), task.SESSION_BLOCK_NAMES)
        self.assertEqual([b["SESSION_IDX"] for b in blocks], list(range(1, 16)))
        self.assertEqual([b["N_TRIALS"] for b in blocks], [420, 100] + [100] * 12 + [100])
        self.assertEqual(blocks[0]["N_WARMUP"], 20)
        self.assertEqual({b["TRIAL_DEADLINE_MS"] for b in blocks}, {5000})
        self.assertTrue(all(b["SHOW_AID_MASKED"] and not b["AUTOMATION_ON"] for b in (blocks[1], blocks[-1])))
        self.assertTrue(all(b["AUTOMATION_ON"] for b in blocks[2:14]))
        self.assertEqual({b["COUNTERBALANCE_ROW"] for b in blocks}, {11})
        self.assertTrue(all(task.output_block_metadata(b)["pilot"] == 0 for b in blocks))
        pilot = task.build_blocks_for_participant(11, pilot=True)
        self.assertEqual([b["N_TRIALS"] for b in pilot], [60, 20] + [10] * 12 + [20])
        self.assertEqual(pilot[0]["N_WARMUP"], 10)
        self.assertEqual([b["RUN_TYPE"] for b in pilot], [b["RUN_TYPE"] for b in blocks])
        self.assertTrue(all(task.output_block_metadata(b)["pilot"] == 1 for b in pilot))

    def test_block_plans_use_calibrated_levels_and_balanced_stimuli(self):
        blocks = task.build_blocks_for_participant(1)
        cal_state = task.prepare_block_state(blocks[0], rng=random.Random(2), qp_seed=2)
        plan = cal_state["trial_plan"]
        self.assertEqual(sum(p["is_warmup"] for p in plan), 20)
        warm = [p["delta"] for p in plan[:20]]
        self.assertEqual((warm[0], warm[-1]), (.2, .08))
        self.assertEqual(warm, sorted(warm, reverse=True))
        self.assertTrue(all(p["delta"] is None for p in plan[20:]))
        self.assertIn(cal_state["next_delta"], set(q.default_stim_domain()))
        for cfg in (blocks[1], blocks[2], blocks[-1]):
            state = task.prepare_block_state(cfg, calibration=CAL, rng=random.Random(3))
            self.assertEqual({(p["difficulty"], p["delta"]) for p in state["trial_plan"]},
                             {("hard", CAL["delta_hard"]), ("easy", CAL["delta_easy"])})
        with self.assertRaises(ValueError):
            task.prepare_block_state(blocks[1], calibration=None)
        for delta in (1 / 3600, 72 / 3600, .15):
            for stimulus in ("BLACK", "WHITE"):
                prop = task.pick_vblack_prop_from_delta(delta, stimulus)
                n_black = int(round(3600 * prop))
                self.assertEqual(abs(n_black - 1800), round(delta * 3600))
                self.assertEqual(n_black > 1800, stimulus == "BLACK")

    def test_cli_selects_named_blocks_and_rejects_others(self):
        args = task.parse_cli_args(["--block", "run05", "--pilot"])
        self.assertEqual((args.block, args.start_block, args.pilot), ("RUN05", None, True))
        selected = task.select_session_blocks(3, block="RUN05")
        self.assertEqual([b["name"] for b in selected], ["RUN05"])
        self.assertEqual(selected[0]["SESSION_IDX"], 7)
        resumed = task.select_session_blocks(3, start_block="RUN11")
        self.assertEqual([b["name"] for b in resumed], ["RUN11", "RUN12", "MANUAL_POST"])
        for bad in (["--block", "AUTOMATION"], ["--block", "RUN13"], ["--block", "RUN01", "--start-block", "RUN02"],
                    ["--deadline-s", "1"]):
            with self.subTest(argv=bad), patch("sys.stderr"), self.assertRaises(SystemExit):
                task.parse_cli_args(bad)

    def test_shipped_prior_matches_task_grid(self):
        alphas, betas, lapses, prior, meta = q.load_prior(task.QP_PRIOR_FILE)
        qp = task.make_calibration_questplus(seed=0)
        self.assertEqual(qp.posterior.shape, prior.shape)
        self.assertEqual(qp.prior_source, "calibration_prior.json")
        self.assertIn(task.QP_SELECTION, ("min_entropy", "target_variance"))

    def test_import_and_help_paths_do_not_load_native_backend(self):
        code = "import sys; sys.modules['psychtoolbox'] = None; from python import virus_task; assert 'psychtoolbox.PsychHID' not in sys.modules"
        run = subprocess.run([sys.executable, "-c", code], cwd=ROOT, capture_output=True, text=True, timeout=15)
        self.assertEqual(run.returncode, 0, run.stderr)
        for script in ("virus_task.py", "check_response_timing.py", "capture_virus_task_screenshots.py",
                       "capture_instruction_screenshots.py"):
            code = ("import runpy, sys; sys.modules['psychtoolbox'] = None; "
                    "sys.path.insert(0, 'python'); "
                    f"sys.argv = ['{script}', '--help']; runpy.run_path('python/{script}', run_name='__main__')")
            run = subprocess.run([sys.executable, "-c", code], cwd=ROOT, capture_output=True, text=True, timeout=15)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("usage:", run.stdout)


if __name__ == "__main__":
    unittest.main()
