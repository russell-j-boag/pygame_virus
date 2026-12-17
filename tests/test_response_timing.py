"""Timestamp invariants, task integration and design checks; no native input or study writes."""

from contextlib import contextmanager, ExitStack
import csv
from collections import Counter
import hashlib
import os
import re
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


def trial_config(cfg, trial_number):
    """The configuration run_experiment passes for this trial (its run's border and number)."""
    if not task.has_runs(cfg):
        return cfg
    return task.run_config(cfg, (trial_number - 1) // cfg["RUN_N_TRIALS"] + 1)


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
                                       trial_config(cfg, trial_number), state, 10, trial_number, 301,
                                       run_timestamp, timing)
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
        for pid in (1, 2, 7, 48):
            for block_idx, trial_number in [(1, 1)] + [(b, t) for b in (2, 3, 4, 5) for t in (1, 51)]:
                with self.subTest(pid=pid, block=block_idx, trial=trial_number):
                    cfg = session_block(pid, block_idx)
                    state = task.prepare_block_state(cfg, calibration=CAL)
                    plan = dict(state["trial_plan"][trial_number - 1])
                    km = task.key_mapping_for_participant(pid)
                    alloc = task.counterbalance_allocation_for_participant(pid)
                    key = km["key_black_name"] if plan["stimulus"] == "BLACK" else km["key_white_name"]
                    timing = FakeTiming([event(key, 1000.1)])
                    row, state = self.run_trial(timing, pid, block_idx, trial_number=trial_number, state=state,
                                                patch_stimulus=False)
                    btype = task.block_type(cfg)
                    self.assertTrue(row["correct"])
                    self.assertEqual(row["stimulus"], plan["stimulus"])
                    self.assertEqual(row["trial_deadline_s"], 5.0)
                    self.assertEqual(timing.frames[0][1], 5000)
                    self.assertEqual(row["keymap_flip"], alloc["key_flip"])
                    self.assertEqual(row["block_type"], btype)
                    self.assertEqual(row["counterbalance_row"], (pid - 1) % 48 + 1)
                    self.assertEqual(row["block_order"], alloc["block_order_str"])
                    self.assertEqual(row["auto_on"], int(cfg["AUTOMATION_ON"]))
                    self.assertEqual(abs(row["n_vblack"] - 1800), round(row["delta_used"] * 3600))
                    if btype == "CALIBRATION":
                        for field in ("condition", "run_idx", "border_colour", "start_difficulty"):
                            self.assertIsNone(row[field])
                        self.assertEqual(set(timing.borders), {None})
                    else:
                        # Both conditions with and without the aid: border and level follow the run.
                        start = alloc["start_difficulties"][block_idx - 2]
                        level = start if trial_number == 1 else {"hard": "easy", "easy": "hard"}[start]
                        name, colour = alloc["colour_mapping"][level]
                        self.assertEqual(row["condition"], cfg["name"].lower())
                        self.assertEqual(row["start_difficulty"], start)
                        self.assertEqual(row["run_idx"], 1 if trial_number == 1 else 2)
                        self.assertEqual(row["difficulty"], level)
                        self.assertEqual(row["border_colour"], name)
                        self.assertEqual(set(timing.borders), {colour})
                        self.assertEqual(row["delta_used"], CAL[f"delta_{level}"])
                    if btype == "AIDED":
                        self.assertEqual(row["aid_correct"], plan["aid_correct_planned"])
                        self.assertEqual(row["aid_label"] == row["stimulus"], plan["aid_correct_planned"])
                        self.assertTrue(timing.frames[0][0]["visible"])
                        self.assertEqual(row["aid_onset_ms_rel"], 0)
                    else:
                        self.assertIsNone(row["aid_label"])
                        self.assertIsNone(row["aid_onset_ms_rel"])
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
                rows.append(task.run_single_trial(None, timing, None, (0, 0), {}, km, trial_config(cfg, t + 1), state,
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
        self.assertEqual(Counter(r["stimulus"] for r in rows), {"BLACK": 200, "WHITE": 200})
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

    def test_aided_blocks_deliver_the_planned_aid_accuracy_and_borders(self):
        expected = {"shared": (130, 190), "independent": (160, 160), "complementary": (190, 130)}
        for block_idx in (2, 3, 4, 5):
            cfg = session_block(8, block_idx)
            if not task.is_aided_block(cfg):
                continue
            with self.subTest(condition=cfg["CONDITION"]):
                timing = ObserverTiming(task.key_mapping_for_participant(8), seed=block_idx)
                rows, _ = self.run_block(cfg, timing)
                cells = Counter((r["difficulty"], r["aid_correct"]) for r in rows)
                self.assertEqual((cells[("hard", True)], cells[("easy", True)]), expected[cfg["CONDITION"]])
                self.assertEqual(sum(r["aid_correct"] for r in rows), 320)
                self.assertEqual(set(Counter((r["run_idx"], r["stimulus"]) for r in rows).values()), {25})
                colours = {}
                for t, r in enumerate(rows):
                    self.assertEqual(r["aid_correct"], r["aid_correct_planned"])
                    self.assertEqual(r["aid_label"] == r["stimulus"], r["aid_correct"])
                    self.assertEqual(r["delta_used"], CAL[f"delta_{r['difficulty']}"])
                    self.assertEqual(r["run_idx"], t // 50 + 1)
                    colours.setdefault(r["difficulty"], set()).add(r["border_colour"])
                self.assertEqual({d: {name for name, _ in [cfg["COLOUR_MAPPING"][d]]} for d in colours}, colours)
                self.assertEqual(set(timing.borders), {colour for _, colour in task.RUN_BORDER_COLOURS})

    def test_manual_block_masks_aid_and_writes_check_summary(self):
        cfg = session_block(1, 2)
        self.assertEqual(cfg["name"], "MANUAL")
        timing = ObserverTiming(task.key_mapping_for_participant(1), seed=9)
        rows, _ = self.run_block(cfg, timing)
        self.assertEqual(len(rows), 400)
        self.assertTrue(all(r["aid_label"] is None and r["auto_on"] == 0 for r in rows))
        self.assertEqual({p["mode"] for p, _, _ in timing.frames}, {"masked"})
        self.assertEqual(Counter((r["difficulty"], r["stimulus"]) for r in rows),
                         {("hard", "BLACK"): 100, ("hard", "WHITE"): 100, ("easy", "BLACK"): 100, ("easy", "WHITE"): 100})
        with tempfile.TemporaryDirectory() as td:
            summary = task.write_manual_check_summary(td, 1, "20270301_100000", cfg, rows, CAL)
            self.assertEqual([s["difficulty"] for s in summary], ["hard", "easy"])
            self.assertEqual([s["n_trials"] for s in summary], [200, 200])
            self.assertEqual([s["delta_used"] for s in summary], [CAL["delta_hard"], CAL["delta_easy"]])
            self.assertEqual(len(list(Path(td).glob("*_b02_MANUAL_CHECK.csv"))), 1)

    def run_session(self, workdir, argv, pid=5, run_ts="20270301_100000", quit_at_run=None):
        """
        run_experiment() (or --propensity) for a pilot session with screens stubbed
        out. Returns the screens shown, in order; ``quit_at_run`` = (block, run)
        quits at that run's start screen.
        """
        args = task.parse_cli_args(argv)
        def fake_display(allow_no_vsync=False):
            info = task.display_timing.DisplayInfo(task.display_timing.SYNC_DUMMY, driver="dummy")
            task.set_display_info(info)
            return pygame.Surface((1280, 720)), info
        timing = ObserverTiming(task.key_mapping_for_participant(pid), seed=pid)
        shown = []
        def intro(screen, clock, fonts, cfg, *keys):
            shown.append(("intro", cfg["name"], cfg["SHOW_FULL_INTRO"]))
            self.assertIsNone(task.ACTIVE_BORDER_COLOUR)
        def run_start(screen, font, run_cfg):
            shown.append(("run", run_cfg["name"], run_cfg["RUN_IDX"]))
            self.assertEqual(task.ACTIVE_BORDER_COLOUR, run_cfg["BORDER_COLOUR"])
            if quit_at_run == (run_cfg["name"], run_cfg["RUN_IDX"]):
                task.quit_clean()
        def fixation(*a):
            shown.append(("fixation", task.ACTIVE_BORDER_COLOUR))
        def block_complete(*a, **k):
            shown.append(("complete", a[3]))
            self.assertIsNone(task.ACTIVE_BORDER_COLOUR)
        def slider(**k):
            shown.append(("slider", k["question"]))
            self.assertIsNone(task.ACTIVE_BORDER_COLOUR)
            return 70
        def questionnaire_intro(*a, **k):
            shown.append(("questionnaire", k.get("title", task.TRUST_INTRO_TITLE)))
        def likert(screen, clock, font, item, **k):
            shown.append(("likert", item.get("key")))
            return 4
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
                    ("draw_run_start_screen_state", run_start),
                    ("fixation_cross_screen", fixation),
                    ("show_block_complete_screen", block_complete),
                    ("run_slider_question_screen", slider),
                    ("run_likert_question", likert),
                    ("run_questionnaire_intro_screen", questionnaire_intro),
                    ("draw_center_lines", lambda *a, **k: None),
                    ("wait_for_keypress", lambda *a, **k: None),
                ):
                    stack.enter_context(patch.object(task, name, value))
                stack.enter_context(patch.object(pygame.time, "Clock", return_value=timing))
                stack.enter_context(patch.object(pygame.display, "set_caption"))
                stack.enter_context(patch.object(pygame.event, "set_grab"))
                stack.enter_context(patch.object(pygame.mouse, "set_visible"))
                if args.propensity:
                    task.run_propensity_only(args)
                else:
                    with self.assertRaises(SystemExit):
                        task.run_experiment(args, timing)
        finally:
            os.chdir(cwd)
            task.set_active_border(None)
        return shown

    def collate(self, source, dest, *extra):
        return subprocess.run([shutil.which("Rscript"), str(ROOT / "collate_data.R"), str(source), str(dest), *extra],
                              capture_output=True, text=True, timeout=120)

    def test_pilot_session_end_to_end_with_resume_and_collation(self):
        with tempfile.TemporaryDirectory() as td:
            td = Path(td)
            shown = self.run_session(td, ["--pilot"])
            out = td / "output"
            ts = "20270301_100000_PILOT"
            order = list(task.counterbalance_allocation_for_participant(5)["block_order"])
            self.assertEqual([x[1] for x in shown if x[0] == "intro"], ["CALIBRATION"] + order)
            full = {name: flag for kind, name, flag in (x for x in shown if x[0] == "intro")}
            aided = [name for name in order if name in task.AIDED_BLOCK_NAMES]
            self.assertEqual([name for name in full if full[name]], ["CALIBRATION", aided[0]])
            with (out / f"results_p005_{ts}_b00_ALL.csv").open() as f:
                rows = list(csv.DictReader(f))
            pilot = task.PILOT_SETTINGS
            n_cal = pilot["CALIBRATION_WARMUP_TRIALS"] + pilot["CALIBRATION_FIT_TRIALS"]
            n_block = task.RUNS_PER_BLOCK * pilot["RUN_N_TRIALS"]
            self.assertEqual(len(rows), n_cal + 4 * n_block)
            self.assertEqual({r["pilot"] for r in rows}, {"1"})
            self.assertEqual({r["run_timestamp"] for r in rows}, {ts})
            self.assertTrue((out / f"calibration_p005_{ts}_PF.csv").exists())
            self.assertEqual(len(list(out.glob(f"results_p005_{ts}_b*_MANUAL_CHECK.csv"))), 1)
            aided_rows = [r for r in rows if r["block_type"] == "AIDED"]
            self.assertEqual(sum(r["aid_correct"] == "True" for r in aided_rows), 3 * 64)
            for block_idx, name in enumerate(order, start=2):
                self.assertEqual({r["block_idx"] for r in rows if r["block"] == name}, {str(block_idx)})

            # Screens: one run screen per run with the new border already on, a fixation cross
            # before every trial in that border, and end-of-block questions without a border.
            self.assertEqual([x[1:] for x in shown if x[0] == "run"],
                             [(name, i) for name in order for i in range(1, 9)])
            fixations = [x[1] for x in shown if x[0] == "fixation"]
            colour_of = {name: rgb for name, rgb in task.RUN_BORDER_COLOURS}
            self.assertEqual(fixations, [colour_of.get(r["border_colour"]) for r in rows])
            first = [i for i, x in enumerate(shown) if x[0] in ("questionnaire", "intro")][:2]
            self.assertEqual(shown[first[0]], ("questionnaire", "TRUST IN MACHINES"))    # before the first block
            self.assertEqual([x[1] for x in shown if x[0] == "questionnaire"],
                             ["TRUST IN MACHINES"] + 3 * [task.TRUST_INTRO_TITLE])
            self.assertEqual([x[1] for x in shown if x[0] == "likert"][:6], [i["key"] for i in task.PROPENSITY_ITEMS])
            with (out / f"results_p005_{ts}_b00_POSTBLOCK_SLIDERS_ALL.csv").open() as f:
                sliders_out = list(csv.DictReader(f))
            mapping = task.counterbalance_allocation_for_participant(5)["colour_mapping"]
            difficulty_of = {name: d for d, (name, _) in mapping.items()}
            for name in ["CALIBRATION"] + order:
                items = [(r["question_key"], r["border_colour"], r["difficulty"]) for r in sliders_out if r["block"] == name]
                if name in task.AIDED_BLOCK_NAMES:
                    self.assertEqual(items, [
                        ("perc_auto_correct", "", ""),
                        ("perc_auto_correct_blue", "skyblue", difficulty_of["skyblue"]),
                        ("perc_auto_correct_orange", "vermillion", difficulty_of["vermillion"])])
                else:
                    self.assertEqual(items, [("perc_self_correct", "", "")])

            # A resumed launch reloads the saved calibration, does not ask the propensity items again ...
            resumed_shown = self.run_session(td, ["--pilot", "--start-block", order[3]], run_ts="20270301_120000")
            self.assertNotIn(("questionnaire", "TRUST IN MACHINES"), resumed_shown)
            ts2 = "20270301_120000_PILOT"
            with (out / f"results_p005_{ts2}_b00_ALL.csv").open() as f:
                resumed = list(csv.DictReader(f))
            with (out / f"calibration_p005_{ts}_PF.csv").open() as f:
                pf = next(csv.DictReader(f))
            self.assertEqual({r["calibration_source"] for r in resumed}, {"file"})
            self.assertEqual({float(r["delta_easy"]) for r in resumed}, {float(pf["delta_easy"])})
            self.assertEqual({r["block_idx"] for r in resumed}, {"5"})
            # ... and continues the session's global_trial numbering.
            self.assertEqual([int(r["global_trial"]) for r in resumed],
                             list(range(len(rows) - n_block + 1, len(rows) + 1)))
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
            self.assertIn(f"p5 {order[3]}", run.stderr)
            for path in out.glob(f"*{ts2}*"):
                path.unlink()
            run = self.collate(out, dest, "--include-pilot")
            self.assertEqual(run.returncode, 0, run.stderr[-4000:])
            with (dest / "data_complementarity_all.csv").open() as f:
                collated = list(csv.DictReader(f))
            self.assertEqual(len(collated), len(rows))
            for before, after in zip(rows, collated):
                for field in ("rt_s", "stimulus_onset_s", "response_timestamp_s", "delta_used", "condition",
                              "run_idx", "border_colour", "start_difficulty"):
                    self.assertEqual(after[field], before[field] if before[field] != "" else "NA")
            counts = {}
            for name in ("data_complementarity.csv", "data_complementarity_sliders_all.csv",
                         "data_complementarity_trust_all.csv", "data_complementarity_calibration.csv",
                         "data_complementarity_propensity.csv",
                         "data_complementarity_display_checks.csv", "input_manifest.csv", "source_checksums.csv"):
                with (dest / name).open() as f:
                    counts[name] = len(list(csv.DictReader(f)))
            self.assertEqual(counts["data_complementarity.csv"], len(rows))
            self.assertEqual(counts["data_complementarity_sliders_all.csv"], 2 + 3 * 3)
            self.assertEqual(counts["data_complementarity_trust_all.csv"], 3 * len(task.QUESTION_ITEMS))
            self.assertEqual(counts["data_complementarity_propensity.csv"], len(task.PROPENSITY_ITEMS))
            self.assertEqual(counts["data_complementarity_calibration.csv"], 1)
            self.assertEqual(counts["input_manifest.csv"], 6)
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

    def test_block_file_is_saved_after_every_run(self):
        """Quitting at the start of run 3 leaves runs 1 and 2 in the block file, and nothing in the exports."""
        with tempfile.TemporaryDirectory() as td:
            td = Path(td)
            order = task.counterbalance_allocation_for_participant(6)["block_order"]
            self.run_session(td, ["--pilot"], pid=6, quit_at_run=(order[0], 3))
            ts = "20270301_100000_PILOT"
            with (td / "output" / f"results_p006_{ts}_b02_{order[0]}.csv").open() as f:
                saved = list(csv.DictReader(f))
            self.assertEqual([r["run_idx"] for r in saved], ["1"] * 10 + ["2"] * 10)
            with (td / "output" / f"results_p006_{ts}_b00_ALL.csv").open() as f:
                self.assertEqual({r["block"] for r in csv.DictReader(f)}, {"CALIBRATION"})

    def read_propensity(self, workdir):
        out = []
        for path in sorted((Path(workdir) / "output").glob("*_PROPENSITY.csv")):
            with path.open() as f:
                out.append((path.name, list(csv.DictReader(f))))
        return out

    def test_propensity_questionnaire_is_separate_and_asked_once(self):
        with tempfile.TemporaryDirectory() as td:
            shown = self.run_session(td, ["--propensity"], pid=7)
            self.assertEqual(shown, [("questionnaire", "TRUST IN MACHINES")]
                             + [("likert", item["key"]) for item in task.PROPENSITY_ITEMS])
            (name, rows), = self.read_propensity(td)
            self.assertEqual(name, "results_p007_20270301_100000_PROPENSITY.csv")
            self.assertEqual(os.listdir(Path(td) / "output"), [name])     # no display check, no other file
            self.assertEqual(list(rows[0]), ["participant_id", "run_timestamp", "pilot", "item_idx", "item_key",
                                             "question", "response", "reverse_scored", "response_scored"])
            self.assertEqual([(r["item_idx"], r["item_key"], r["reverse_scored"], r["response"], r["response_scored"])
                              for r in rows],
                             [("1", "ptt_usually_trust", "0", "4", "4"), ("2", "ptt_distrust", "1", "4", "2"),
                              ("3", "ptt_rely", "0", "4", "4"), ("4", "ptt_tendency", "0", "4", "4"),
                              ("5", "ptt_easy", "0", "4", "4"), ("6", "ptt_little_knowledge", "0", "4", "4")])
            self.assertEqual({r["pilot"] for r in rows}, {"0"})

            # A pilot session does not count the non-pilot answers ...
            asked = ("questionnaire", "TRUST IN MACHINES")
            self.assertIn(asked, self.run_session(td, ["--pilot"], pid=7, run_ts="20270301_110000"))
            # ... but does not ask twice, and single blocks never ask.
            first = task.counterbalance_allocation_for_participant(7)["block_order"][0]
            self.assertNotIn(asked, self.run_session(td, ["--pilot"], pid=7, run_ts="20270301_120000",
                                                     quit_at_run=(first, 1)))
            self.assertNotIn(asked, self.run_session(td, ["--pilot", "--block", "CALIBRATION"], pid=8))
            self.assertEqual([name for name, _ in self.read_propensity(td)],
                             ["results_p007_20270301_100000_PROPENSITY.csv",
                              "results_p007_20270301_110000_PILOT_PROPENSITY.csv"])

    def test_propensity_launch_needs_no_native_keyboard(self):
        with ExitStack() as stack:
            stack.enter_context(patch.object(sys, "argv", ["virus_task.py", "--propensity"]))
            for name in ("init", "quit"):
                stack.enter_context(patch.object(pygame, name))
            stack.enter_context(patch.object(pygame.key, "set_repeat"))
            keyboard = stack.enter_context(patch.object(task, "PsychtoolboxKeyboard"))
            only = stack.enter_context(patch.object(task, "run_propensity_only"))
            task.main()
        only.assert_called_once()
        keyboard.assert_not_called()

    def test_only_calibration_has_a_begin_screen(self):
        """The conditions go from their slides straight to the screen of run 1."""
        for block_idx in range(1, 6):
            for full in (True, False):
                cfg = session_block(1, block_idx)
                cfg["SHOW_FULL_INTRO"] = full
                calls = []
                with ExitStack() as stack:
                    for name in ("run_instructions", "run_block_instructions", "draw_begin_block_screen_state",
                                 "flip_display", "wait_for_keypress"):
                        stack.enter_context(patch.object(
                            task, name, side_effect=lambda *a, _name=name, **k: calls.append(_name)))
                    task.show_block_intro(None, None, dict.fromkeys(("title", "body", "body_bold")), cfg, "D", "J")
                self.assertEqual(calls, (["run_instructions"] if full else []) + ["run_block_instructions"]
                                 + (["draw_begin_block_screen_state", "flip_display", "wait_for_keypress"]
                                    if block_idx == 1 else []))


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
                stack.enter_context(patch.object(task, "parse_cli_args",
                                                 return_value=types.SimpleNamespace(propensity=False)))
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
    ALLOCATIONS = [task.counterbalance_allocation_for_participant(p) for p in range(1, 49)]

    def balance(self, *factors):
        """Counts of each combination of the named factors over the 48 x 4 blocks of a cycle."""
        counts = Counter()
        for a in self.ALLOCATIONS:
            for position, (condition, start) in enumerate(zip(a["block_order"], a["start_difficulties"])):
                cell = {"condition": condition, "position": position, "start": start, "keys": a["key_flip"],
                        "colours": a["colour_mapping_idx"],
                        "start_colour": a["colour_mapping"][start][0]}
                counts[tuple(cell[f] for f in factors)] += 1
        return counts

    def assert_balanced(self, factors, n_cells, n_each):
        counts = self.balance(*factors)
        self.assertEqual((len(counts), set(counts.values())), (n_cells, {n_each}), factors)

    def test_condition_orders_form_latin_squares_and_repeat_every_48(self):
        self.assertEqual(len(set(a["block_order"] for a in self.ALLOCATIONS[:24])), 24)
        self.assertEqual([a["block_order"] for a in self.ALLOCATIONS[:24]],
                         [a["block_order"] for a in self.ALLOCATIONS[24:]])
        for start in range(0, 48, 4):
            orders = [a["block_order"] for a in self.ALLOCATIONS[start:start + 4]]
            for position in range(4):
                self.assertEqual({o[position] for o in orders}, set(task.MAIN_BLOCK_NAMES))
        self.assertEqual([a["counterbalance_row"] for a in self.ALLOCATIONS], list(range(1, 49)))
        self.assertEqual(task.counterbalance_allocation_for_participant(49), self.ALLOCATIONS[0])
        self.assertEqual(task.counterbalance_allocation_for_participant(96), self.ALLOCATIONS[-1])
        for pid in (1, 2):
            self.assertEqual(task.key_mapping_for_participant(pid)["flip"], pid == 2)
        self.assert_balanced(("condition", "position"), 16, 12)

    def test_keys_and_colours_are_crossed(self):
        cells = [(a["key_flip"], a["colour_mapping_idx"]) for a in self.ALLOCATIONS]
        self.assertEqual(Counter(cells), {(k, c): 12 for k in (False, True) for c in (1, 2)})
        for start in range(0, 48, 4):              # once in every four participants
            self.assertEqual(len(set(cells[start:start + 4])), 4)
        for i in range(24):                        # each order has both key mappings
            self.assertNotEqual(cells[i][0], cells[i + 24][0])
        self.assert_balanced(("condition", "position", "keys", "colours"), 64, 3)

    def test_starting_difficulty_is_balanced_within_participants(self):
        for a in self.ALLOCATIONS:
            self.assertEqual(Counter(a["start_difficulties"]), {"hard": 2, "easy": 2})
            self.assertIn(a["start_difficulties"], task.START_DIFFICULTY_PATTERNS)

    def test_starting_difficulty_is_not_confounded_with_any_other_factor(self):
        self.assert_balanced(("start",), 2, 96)
        self.assert_balanced(("condition", "start"), 8, 24)
        self.assert_balanced(("position", "start"), 8, 24)
        self.assert_balanced(("keys", "start"), 4, 48)
        self.assert_balanced(("colours", "start"), 4, 48)
        self.assert_balanced(("start_colour", "start"), 4, 48)
        self.assert_balanced(("condition", "position", "start"), 32, 6)
        self.assert_balanced(("condition", "keys", "colours", "start"), 32, 6)
        self.assert_balanced(("position", "keys", "colours", "start"), 32, 6)
        self.assert_balanced(("condition", "position", "keys", "start"), 64, 3)
        self.assert_balanced(("condition", "position", "colours", "start"), 64, 3)
        # Which two conditions start hard: each of the six pairs 8 times.
        pairs = Counter(frozenset(c for c, s in zip(a["block_order"], a["start_difficulties"]) if s == "hard")
                        for a in self.ALLOCATIONS)
        self.assertEqual((len(pairs), set(pairs.values())), (6, {8}))

    def test_runs_alternate_difficulty_and_borders_mark_it(self):
        for pid in range(1, 49):
            alloc = self.ALLOCATIONS[pid - 1]
            self.assertEqual({d: name for d, (name, _) in alloc["colour_mapping"].items()},
                             {"hard": "skyblue", "easy": "vermillion"} if alloc["colour_mapping_idx"] == 1 else
                             {"hard": "vermillion", "easy": "skyblue"})
            for cfg, start in zip(task.build_blocks_for_participant(pid)[1:], alloc["start_difficulties"]):
                other = {"hard": "easy", "easy": "hard"}[start]
                for run_idx in range(1, 9):
                    level = start if run_idx % 2 else other
                    run = task.run_config(cfg, run_idx)
                    self.assertEqual(task.run_difficulty(start, run_idx), level)
                    self.assertEqual((run["RUN_IDX"], run["BORDER_COLOUR_NAME"], run["BORDER_COLOUR"]),
                                     (run_idx,) + alloc["colour_mapping"][level])
                self.assertIsNone(cfg["BORDER_COLOUR"])        # run_config never changes the block

    def test_run_schedules_have_exact_counts(self):
        expected = {("shared", "hard"): (33, 32, 33, 32), ("shared", "easy"): (48, 47, 48, 47),
                    ("independent", "hard"): (40,) * 4, ("independent", "easy"): (40,) * 4,
                    ("complementary", "hard"): (48, 47, 48, 47), ("complementary", "easy"): (33, 32, 33, 32)}
        pilot = {("shared", "hard"): (7, 6, 7, 6), ("shared", "easy"): (10, 9, 10, 9),
                 ("independent", "hard"): (8,) * 4, ("independent", "easy"): (8,) * 4,
                 ("complementary", "hard"): (10, 9, 10, 9), ("complementary", "easy"): (7, 6, 7, 6)}
        for n_trials, table in ((50, expected), (task.PILOT_SETTINGS["RUN_N_TRIALS"], pilot)):
            for condition in ("manual",) + tuple(task.AID_ACCURACY):
                for start in task.DIFFICULTY_LEVELS:
                    with self.subTest(n=n_trials, condition=condition, start=start):
                        plan = task.build_condition_schedule(condition, start, n_trials, rng=random.Random(4))
                        self.assertEqual([t["run_idx"] for t in plan], [i for i in range(1, 9) for _ in range(n_trials)])
                        errors = Counter()
                        for run_idx in range(1, 9):
                            run = [t for t in plan if t["run_idx"] == run_idx]
                            level = task.run_difficulty(start, run_idx)
                            self.assertEqual({t["difficulty"] for t in run}, {level})
                            self.assertEqual(Counter(t["stimulus"] for t in run),
                                             {"BLACK": n_trials // 2, "WHITE": n_trials // 2})
                            if condition == "manual":
                                self.assertEqual({t["aid_correct_planned"] for t in run}, {None})
                                continue
                            self.assertEqual(sum(t["aid_correct_planned"] for t in run),
                                             table[(condition, level)][(run_idx - 1) // 2])
                            wrong = Counter(t["stimulus"] for t in run if not t["aid_correct_planned"])
                            self.assertLessEqual(abs(wrong["BLACK"] - wrong["WHITE"]), 1)
                            errors.update((level, t["stimulus"]) for t in run if not t["aid_correct_planned"])
                            if n_trials == 50:      # shuffled: not sorted by stimulus or aid accuracy
                                self.assertGreater(sum(a["stimulus"] != b["stimulus"] for a, b in zip(run, run[1:])), 10)
                        if condition != "manual":
                            n_level = 4 * n_trials
                            for level, accuracy in zip(task.DIFFICULTY_LEVELS, task.AID_ACCURACY[condition]):
                                n_wrong = errors[(level, "BLACK")] + errors[(level, "WHITE")]
                                self.assertEqual(n_level - n_wrong, round(accuracy * n_level))
                                self.assertLessEqual(abs(errors[(level, "BLACK")] - errors[(level, "WHITE")]), 1)
                            self.assertEqual(sum(errors.values()), round(.2 * 2 * n_level))   # 80% overall
        self.assertEqual(sum(task.aid_correct_counts("shared", "hard", 50)), 130)
        self.assertEqual(sum(task.aid_correct_counts("complementary", "hard", 50)), 190)

    def test_session_structure_and_pilot_scaling(self):
        for pid in (1, 11, 48):
            alloc = self.ALLOCATIONS[pid - 1]
            blocks = task.build_blocks_for_participant(pid)
            self.assertEqual(tuple(b["name"] for b in blocks), ("CALIBRATION",) + alloc["block_order"])
            self.assertEqual([b["SESSION_IDX"] for b in blocks], [1, 2, 3, 4, 5])
            self.assertEqual([b["N_TRIALS"] for b in blocks], [400] * 5)
            self.assertEqual(blocks[0]["N_WARMUP"], 20)
            self.assertFalse(blocks[0]["SHOW_AID_MASKED"] or blocks[0]["AUTOMATION_ON"] or task.has_runs(blocks[0]))
            self.assertEqual({b["TRIAL_DEADLINE_MS"] for b in blocks}, {5000})
            for b in blocks[1:]:
                self.assertTrue(task.has_runs(b))
                self.assertEqual(b["AUTOMATION_ON"], b["name"] != "MANUAL")
                self.assertEqual(b["SHOW_AID_MASKED"], b["name"] == "MANUAL")
            self.assertEqual({b["COUNTERBALANCE_ROW"] for b in blocks}, {pid})
            self.assertTrue(all(task.output_block_metadata(b)["pilot"] == 0 for b in blocks))
            pilot = task.build_blocks_for_participant(pid, pilot=True)
            self.assertEqual([b["N_TRIALS"] for b in pilot], [60] + [80] * 4)
            self.assertEqual(pilot[0]["N_WARMUP"], 10)
            self.assertEqual([(b["name"], b["START_DIFFICULTY"]) for b in pilot],
                             [(b["name"], b["START_DIFFICULTY"]) for b in blocks])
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
        for cfg in blocks[1:]:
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

    def test_post_block_slider_wording(self):
        """Same wording in all four Semester 1 2027 tasks; own accuracy after manual blocks only."""
        self.assertEqual(list(task.ACCURACY_SLIDER_ANCHORS), [
            (0, "All incorrect"), (50, "Half correct and half incorrect\n(guessing at random)"), (100, "All correct")])
        self.assertEqual([(i["key"], i["question"]) for i in task.SLIDER_ITEMS_MANUAL], [
            ("perc_self_correct",
             "For your responses, what percentage do you think were correct in the preceding block of trials?")])
        self.assertEqual([(i["key"], i["question"]) for i in task.SLIDER_ITEMS_AIDED], [
            ("perc_auto_correct", "For the automation's recommendations, what percentage do you think were correct "
                                  "in the preceding block of trials?"),
            ("perc_auto_correct_blue", "For the automation's recommendations, what percentage do you think were "
                                       "correct on the blue trials of the preceding block?"),
            ("perc_auto_correct_orange", "For the automation's recommendations, what percentage do you think were "
                                         "correct on the orange trials of the preceding block?")])

    def test_post_block_slider_emphasis(self):
        """Owner word in italics; the trials' colour word bold in its border colour. Saved text stays plain."""
        styles = {i["key"]: task.slider_word_styles(i) for i in task.SLIDER_ITEMS_MANUAL + task.SLIDER_ITEMS_AIDED}
        italic = {"italic": True}
        self.assertEqual(styles, {
            "perc_self_correct": {"your": italic},
            "perc_auto_correct": {"automation's": italic},
            "perc_auto_correct_blue": {"automation's": italic, "blue": {"bold": True, "colour": (86, 180, 233)}},
            "perc_auto_correct_orange": {"automation's": italic, "orange": {"bold": True, "colour": (213, 94, 0)}},
        })
        for item in task.SLIDER_ITEMS_MANUAL + task.SLIDER_ITEMS_AIDED:
            words = [task.split_token_word_punct(t)[0] for t in item["question"].split()]
            for word in task.slider_word_styles(item):
                self.assertEqual(words.count(word), 1, (item["key"], word))

    def test_participants_are_not_told_about_calibration_conditions_or_difficulty(self):
        import instructions
        texts = [task.TRUST_INTRO_TITLE, task.TRUST_INTRO_BODY, task.PROPENSITY_INTRO_TITLE, task.PROPENSITY_INTRO_BODY]
        for payload in task.BLOCK_INSTRUCTIONS.values():
            texts += [payload["title"]] + payload["slides"]
        for item in task.SLIDER_ITEMS_AIDED + task.SLIDER_ITEMS_MANUAL + task.QUESTION_ITEMS + task.PROPENSITY_ITEMS:
            texts.append(item["question"])
        for name in task.SESSION_BLOCK_NAMES:
            texts.append(task.block_title(name))
        for slide in instructions.SLIDES:
            texts += [slide.get("title", ""), slide.get("body", "")]
        texts += list(instructions.BORDER_CALLOUT)
        self.assertEqual(task.run_start_lines(task.run_config(session_block(1, 2), 3))[0], "TRIALS 101\u2013150 OF 400")
        for pilot in (False, True):
            cfg = session_block(1, 2, pilot=pilot)
            for run_idx in range(1, cfg["N_RUNS"] + 1):
                texts += task.run_start_lines(task.run_config(cfg, run_idx))
        for text in texts:
            # Participants hear about trials and blocks only, never "runs".
            self.assertIsNone(re.search(r"\bruns?\b", text, re.IGNORECASE), text)
            for word in ("calibrat", "staircase", "shared", "independent", "complementary", "easy", "easier",
                         "hard ", "harder", "yellow", "65%", "95%", "80%"):
                if text in [i["question"] for i in task.PROPENSITY_ITEMS] and word == "easy":
                    continue                    # "It is easy for me to trust machines ..."
                self.assertNotIn(word, text.lower(), text)
        self.assertEqual(task.block_title("CALIBRATION"), "MANUAL BLOCK")
        self.assertEqual(task.BLOCK_INSTRUCTIONS["CALIBRATION"]["title"], "MANUAL BLOCK")
        # The instruction slides and the task use the same colours and names.
        self.assertEqual(instructions.RUN_BORDER_COLOURS, task.RUN_BORDER_COLOURS)
        self.assertEqual({k: v.lower() for k, v in instructions.RUN_BORDER_LABELS.items()}, task.RUN_BORDER_LABELS)

    def test_later_aided_blocks_get_one_reminder_slide(self):
        cfg = session_block(1, 3)
        cfg["SHOW_FULL_INTRO"] = True
        self.assertEqual(len(task.get_block_instruction_payload(cfg["name"], cfg)["slides"]), 3)
        cfg["SHOW_FULL_INTRO"] = False
        slide, = task.get_block_instruction_payload(cfg["name"], cfg)["slides"]
        self.assertIn("blue or orange border", slide)
        self.assertIn("may change from block to block", slide)

    def test_cli_selects_named_blocks_and_rejects_others(self):
        args = task.parse_cli_args(["--block", "shared", "--pilot"])
        self.assertEqual((args.block, args.start_block, args.pilot, args.propensity), ("SHARED", None, True, False))
        self.assertTrue(task.parse_cli_args(["--propensity", "--pilot"]).propensity)
        order = self.ALLOCATIONS[2]["block_order"]
        selected = task.select_session_blocks(3, block=order[1])
        self.assertEqual([(b["name"], b["SESSION_IDX"]) for b in selected], [(order[1], 3)])
        resumed = task.select_session_blocks(3, start_block=order[2])
        self.assertEqual([b["name"] for b in resumed], list(order[2:]))
        for bad in (["--block", "AUTOMATION"], ["--block", "RUN01"], ["--block", "SHARED", "--start-block", "MANUAL"],
                    ["--propensity", "--block", "MANUAL"], ["--deadline-s", "1"]):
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
