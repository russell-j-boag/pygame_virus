"""Fake native keyboard + vsync display for running the real trial loop without hardware.

VsyncFakeTiming replaces the PsychtoolboxKeyboard (now/trial/drain), the
pygame clock (tick) and the display (flip): drawing costs ``draw_s``, every
flip blocks until the next vertical blank of a ``refresh_hz`` display, and
key events carry their own timestamps on the same clock, independently of
when the task loop reads them (as PTB's KbQueue does).
"""

from contextlib import contextmanager
import math
import os
from pathlib import Path
import sys

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
ROOT = Path(__file__).resolve().parents[1]
if str(ROOT / "python") not in sys.path:
    sys.path.insert(0, str(ROOT / "python"))

import pygame  # noqa: E402
import response_timing as rt  # noqa: E402
import virus_task as task  # noqa: E402

def session_block(pid, block_idx, pilot=False, part=1):
    """Part ``part`` of block ``block_idx`` (1-based session position) of participant ``pid``'s designed session."""
    cfg = next(b for b in task.build_blocks_for_participant(pid, pilot=pilot)
               if b["SESSION_IDX"] == block_idx and b["PART"] == part)
    cfg.update(participant_id=pid, block_idx=block_idx)
    return cfg


class VsyncFakeTiming:
    backend_version = rt.PTB_VERSION

    def __init__(self, refresh_hz=60.0, draw_s=0.004, stall_s=0.0, start_s=1000.0, vblank_phase_s=0.0031):
        self.refresh_hz = refresh_hz
        self.period = 1.0 / refresh_hz
        self.draw_s = draw_s
        self.stall_s = stall_s
        self.t = float(start_s)
        self.epoch = float(start_s) - vblank_phase_s
        self.active = False
        self.window = None
        self.events = []          # materialised rt.KeyEvent-like tuples (key, pressed, timestamp)
        self.pending = []         # (anchor, offset_s, key, pressed) until onset is known
        self.held = set()
        self.flips = []
        self.frames = []
        self.motion_steps = 0
        self.trial_start_s = None
        self.planner = None       # optional callable(self) -> None, run once per trial at the first drain
        self.fixations = []       # fixation onsets (one per trial)
        self.feedback_onsets = []  # feedback-screen onsets
        self.feedback_s = 0.6     # time on the self-paced feedback screen

    # ---- keyboard (PsychtoolboxKeyboard interface) ----
    def now(self):
        return self.t

    @contextmanager
    def trial(self, keymap):
        self.active = True
        self.flips = []
        self.motion_steps = 0
        self.events = []
        self.trial_start_s = self.t
        self._planned = False
        try:
            self.window = rt.ResponseWindow(self.t, set(self.held), keymap, self.backend_version)
            yield self.window
        finally:
            self.active = False

    def respond_at(self, offset_s, key, pressed=True, anchor="onset"):
        """Queue a key event at ``offset_s`` after stimulus onset (or after queue start: anchor='start')."""
        self.pending.append((anchor, float(offset_s), key, pressed))

    def _materialise(self):
        w = self.window
        if w is None or w.onset_s is None:
            return
        if not self._planned:
            self._planned = True
            if self.planner is not None:
                self.planner(self)
        for anchor, offset, key, pressed in self.pending:
            base = w.onset_s if anchor == "onset" else w.start_s
            self.events.append((key, pressed, base + offset))
        self.pending = []
        self.events.sort(key=lambda e: e[2])

    def drain(self):
        if not self.active:
            raise rt.TimingError("Cannot read a stopped keyboard queue.")
        self._materialise()
        ready = [e for e in self.events if e[2] <= self.t]
        self.events = [e for e in self.events if e[2] > self.t]
        return [rt.KeyEvent(key, pressed, ts, self.t) for key, pressed, ts in ready]

    # ---- pygame clock / display ----
    def tick(self, fps=0):
        self.t += self.stall_s
        return 0

    def flip(self):
        # The next blank strictly after now. The tolerance (1e-6 frames) matters when now is itself a
        # blank: rounding can put the quotient just below the integer, and the flip would return now.
        k = math.floor((self.t - self.epoch) / self.period + 1e-6) + 1
        self.t = self.epoch + k * self.period
        if self.active:
            self.flips.append(self.t)

    def draw(self, screen, layer, dots, center, payload, ui, ms_left=None):
        self.frames.append((dict(payload), ms_left, self.t))
        self.t += self.draw_s

    def update_dots(self, *args):
        self.motion_steps += 1

    def make_dots(self, n, prop, center, radius):
        n_black = int(round(n * prop))
        return [], n_black, n - n_black

    def fixation(self, screen, clock, ms, clock_fn=None):
        """The pre-stimulus fixation cross: first flip at the next vblank, then ``ms`` of frames."""
        self.flip()
        onset = self.t
        self.t += ms / 1000.0
        self.fixations.append(onset)
        return {"onset_s": onset}

    def feedback(self, **kwargs):
        """Self-paced feedback: first flip at the next vblank, then a key after ``feedback_s``."""
        self.flip()
        self.feedback_onsets.append(self.t)
        if kwargs.get("on_first_flip") is not None:
            kwargs["on_first_flip"]()
        self.t += self.feedback_s

    # ---- patches for one trial / block run ----
    def install(self, stack, task_module, real_dots=False, real_motion=False, real_draw=False):
        from unittest.mock import patch
        stack.enter_context(patch.object(task_module, "DISH_RADIUS", getattr(task_module, "DISH_RADIUS", 200),
                                         create=True))
        if not real_motion:
            stack.enter_context(patch.object(task_module, "update_dots", self.update_dots))
        else:
            original = task_module.update_dots
            def counted(*a):
                self.motion_steps += 1
                return original(*a)
            stack.enter_context(patch.object(task_module, "update_dots", counted))
        if not real_draw:
            stack.enter_context(patch.object(task_module, "draw_trial_frame", self.draw))
        else:
            original_draw = task_module.draw_trial_frame
            def drawn(*a, **k):
                self.frames.append((dict(a[4]), k.get("ms_left"), self.t))
                original_draw(*a, **k)
                self.t += self.draw_s
            stack.enter_context(patch.object(task_module, "draw_trial_frame", drawn))
        if not real_dots:
            stack.enter_context(patch.object(task_module, "make_trial_dots", self.make_dots))
        stack.enter_context(patch.object(task_module, "show_feedback_screen", self.feedback))
        stack.enter_context(patch.object(task_module, "fixation_cross_screen", self.fixation))
        stack.enter_context(patch.object(pygame.display, "flip", self.flip))
        stack.enter_context(patch.object(pygame.event, "get", return_value=[]))
        stack.enter_context(patch.object(task_module, "quit_clean", side_effect=SystemExit))
