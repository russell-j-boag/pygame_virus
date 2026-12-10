"""Vsync-locked task display creation and flip-timing audit.

Shared by the Semester 1 2027 task repos (identical module in each).

Why: in pygame 2.6 a plain ``set_mode`` (and ``DOUBLEBUF`` + ``vsync=1``) does
not block on vertical blank on every platform, so "flip time" need not be the
moment the frame reaches the screen. ``SCALED`` windows render through an SDL
renderer that honours ``vsync=1``; ``create_task_display`` asks for one, then
``verify_vsync`` measures flip intervals and refuses to continue unless they
are locked to a plausible refresh period (unless explicitly overridden).

Constant display/compositor latency after the vblank is NOT measured here (no
photodiode); see TIMING_VALIDATION.md.
"""

from dataclasses import asdict, dataclass, field
import math
import os
import platform
import statistics
import sys

import pygame


# verify_vsync acceptance criteria (see module docstring and the shared spec).
MEDIAN_INTERVAL_RANGE_S = (0.004, 0.042)   # 24-250 Hz
INTERVAL_TOLERANCE = 0.20                   # +/-20% of the median ...
MIN_FRACTION_WITHIN = 0.90                  # ... for at least 90% of intervals
MIN_INTERVAL_FRACTION = 0.5                 # no interval below half the median
LATE_FLIP_FACTOR = 1.5                      # FlipStats: late = interval > 1.5 periods

SYNC_VERIFIED = "vsync_verified"
SYNC_OVERRIDE = "unverified_override"
SYNC_DUMMY = "dummy_driver"
SYNC_UNINITIALISED = "uninitialised"


class DisplayTimingError(RuntimeError):
    """The display cannot provide vsync-locked presentation."""


@dataclass(frozen=True)
class DisplayInfo:
    sync_mode: str
    refresh_hz: float = None
    median_interval_s: float = None
    sd_interval_s: float = None
    n_frames: int = 0
    frac_within_tolerance: float = None
    min_interval_s: float = None
    max_interval_s: float = None
    driver: str = ""
    window_size: str = ""
    desktop_size: str = ""
    fullscreen: bool = None
    allow_no_vsync: bool = False
    pygame_version: str = field(default_factory=lambda: pygame.version.ver)
    sdl_version: str = field(default_factory=lambda: ".".join(map(str, pygame.get_sdl_version())))
    platform: str = field(default_factory=platform.platform)
    message: str = ""

    def as_row(self):
        return asdict(self)


def assess_intervals(intervals):
    """Summary statistics and the pass/fail verdict for a sequence of flip intervals (s)."""
    xs = [float(x) for x in intervals]
    if len(xs) < 2 or not all(math.isfinite(x) for x in xs):
        return {"passed": False, "reason": "too few or non-finite intervals", "n": len(xs),
                "median": None, "sd": None, "frac_within": None, "min": None, "max": None}
    med = statistics.median(xs)
    sd = statistics.stdev(xs)
    within = sum(abs(x - med) <= INTERVAL_TOLERANCE * med for x in xs) / len(xs)
    reasons = []
    lo, hi = MEDIAN_INTERVAL_RANGE_S
    if not lo <= med <= hi:
        reasons.append(f"median interval {med * 1000:.2f} ms outside {lo * 1000:.0f}-{hi * 1000:.0f} ms")
    if within < MIN_FRACTION_WITHIN:
        reasons.append(f"only {within:.0%} of intervals within +/-{INTERVAL_TOLERANCE:.0%} of the median "
                       f"(need {MIN_FRACTION_WITHIN:.0%})")
    if min(xs) < MIN_INTERVAL_FRACTION * med:
        reasons.append(f"shortest interval {min(xs) * 1000:.2f} ms < {MIN_INTERVAL_FRACTION:g} x median "
                       "(flips are not blocking on vertical blank)")
    return {"passed": not reasons, "reason": "; ".join(reasons), "n": len(xs), "median": med, "sd": sd,
            "frac_within": within, "min": min(xs), "max": max(xs)}


def _default_clock():
    from psychtoolbox import GetSecs   # lazy: importing this module never loads PTB
    return GetSecs


def _size_str(size):
    return "" if size is None else f"{int(size[0])}x{int(size[1])}"


def verify_vsync(screen, clock_fn=None, n_frames=90, discard=10, allow_no_vsync=False,
                 flip_fn=None, colour=(0, 0, 0), **info_fields):
    """
    Flip ``n_frames`` background frames, timestamping each return from flip with
    ``clock_fn`` (default: psychtoolbox GetSecs, the RT clock). The first
    ``discard`` frames are ignored. Returns DisplayInfo(sync_mode="vsync_verified")
    if the intervals are locked to a refresh period; otherwise raises
    DisplayTimingError, or with ``allow_no_vsync`` returns sync_mode
    "unverified_override" after a loud warning.
    """
    clock_fn = clock_fn or _default_clock()
    flip_fn = flip_fn or pygame.display.flip
    stamps = []
    for _ in range(int(n_frames) + int(discard) + 1):
        if pygame.display.get_init() and pygame.display.get_surface() is not None:
            pygame.event.pump()
        if screen is not None:
            screen.fill(colour)
        flip_fn()
        stamps.append(float(clock_fn()))
    stamps = stamps[int(discard):]
    intervals = [b - a for a, b in zip(stamps, stamps[1:])]
    verdict = assess_intervals(intervals)
    summary = dict(
        median_interval_s=verdict["median"], sd_interval_s=verdict["sd"], n_frames=verdict["n"],
        frac_within_tolerance=verdict["frac_within"], min_interval_s=verdict["min"],
        max_interval_s=verdict["max"], allow_no_vsync=bool(allow_no_vsync), **info_fields,
    )
    if verdict["passed"]:
        return DisplayInfo(SYNC_VERIFIED, refresh_hz=1.0 / verdict["median"], **summary)

    def ms(x):
        return "NA" if x is None else f"{x * 1000:.2f}"
    message = (
        f"Vsync could not be verified (driver {info_fields.get('driver') or '?'}): {verdict['reason']}. "
        f"Flip intervals: median {ms(verdict['median'])} ms, SD {ms(verdict['sd'])} ms, "
        f"min {ms(verdict['min'])} ms, max {ms(verdict['max'])} ms over {verdict['n']} frames. "
        "Check that the monitor runs at its native refresh rate, that the graphics driver does not force "
        "vsync off (NVIDIA/AMD control panel: 'Vertical sync' = application-controlled or on), close other "
        "programs, use the primary monitor, then retry. --allow-no-vsync is for development only."
    )
    if not allow_no_vsync:
        raise DisplayTimingError(message)
    print("\n" + "!" * 78 + f"\n[DISPLAY WARNING] {message}\n[DISPLAY WARNING] Continuing ONLY because "
          "--allow-no-vsync was given; this launch is recorded as 'unverified_override'.\n" + "!" * 78 + "\n",
          file=sys.stderr)
    refresh = None if not verdict["median"] else 1.0 / verdict["median"]
    return DisplayInfo(SYNC_OVERRIDE, refresh_hz=refresh, message=message, **summary)


def video_driver():
    try:
        return pygame.display.get_driver()
    except pygame.error:
        return os.environ.get("SDL_VIDEODRIVER", "")


def create_task_display(fullscreen=True, windowed_size=None, allow_no_vsync=False, clock_fn=None,
                        n_frames=90, discard=10):
    """
    Create the task window and return (screen, DisplayInfo).

    * SDL dummy driver (tests, screenshots): ordinary set_mode, sync_mode "dummy_driver".
    * Otherwise: a SCALED (+FULLSCREEN) window at the desktop size (or ``windowed_size``)
      with vsync=1, created once in this process, then verify_vsync().
    """
    if not pygame.display.get_init():
        pygame.display.init()
    driver = video_driver()
    windowed_size = tuple(windowed_size or (1280, 720))
    if driver == "dummy":
        screen = pygame.display.set_mode(windowed_size)
        return screen, DisplayInfo(SYNC_DUMMY, driver=driver, window_size=_size_str(screen.get_size()),
                                   fullscreen=False, allow_no_vsync=bool(allow_no_vsync),
                                   message="SDL dummy driver: no real display, no vsync")

    desktop = None
    try:
        desktop = pygame.display.get_desktop_sizes()[0]
    except (pygame.error, IndexError, AttributeError):
        pass
    if fullscreen:
        if desktop is None:
            raise DisplayTimingError("Could not read the desktop size for a fullscreen window.")
        size, flags = tuple(desktop), pygame.FULLSCREEN | pygame.SCALED
    else:
        size, flags = windowed_size, pygame.SCALED
    info_fields = dict(driver=driver, desktop_size=_size_str(desktop), fullscreen=bool(fullscreen))
    try:
        screen = pygame.display.set_mode(size, flags, vsync=1)
    except pygame.error as exc:
        message = (f"Could not create a vsync (SCALED) window on driver {driver}: {exc}. "
                   "Create the task window once per process; update the graphics driver.")
        if not allow_no_vsync:
            raise DisplayTimingError(message) from exc
        print(f"[DISPLAY WARNING] {message} Falling back to a non-vsync window (--allow-no-vsync).",
              file=sys.stderr)
        screen = pygame.display.set_mode(size, pygame.FULLSCREEN if fullscreen else 0)
    info_fields["window_size"] = _size_str(screen.get_size())
    info = verify_vsync(screen, clock_fn=clock_fn, n_frames=n_frames, discard=discard,
                        allow_no_vsync=allow_no_vsync, **info_fields)
    print(f"[DISPLAY] {info.sync_mode}: refresh {info.refresh_hz or float('nan'):.2f} Hz "
          f"(median flip interval {(info.median_interval_s or float('nan')) * 1000:.3f} ms, "
          f"SD {(info.sd_interval_s or float('nan')) * 1000:.3f} ms, {info.n_frames} intervals), "
          f"driver {driver}, window {info.window_size}")
    return screen, info


def nominal_period_s(info, fallback_hz):
    """Refresh period for late-flip counting: measured refresh, else the nominal frame rate."""
    hz = getattr(info, "refresh_hz", None)
    return 1.0 / (hz if hz else fallback_hz)


class FlipStats:
    """Flip timestamps (taken right after each flip) for one response window."""

    def __init__(self, period_s):
        if not (period_s and math.isfinite(period_s) and period_s > 0):
            raise ValueError("FlipStats needs a positive refresh period.")
        self.period_s = float(period_s)
        self.stamps = []

    def record(self, t):
        self.stamps.append(float(t))

    def intervals(self):
        return [b - a for a, b in zip(self.stamps, self.stamps[1:])]

    def summary(self):
        xs = self.intervals()
        return {
            "n_late_flips": sum(x > LATE_FLIP_FACTOR * self.period_s for x in xs),
            "max_flip_interval_s": max(xs) if xs else None,
        }


DISPLAY_CHECK_FIELDS = tuple(DisplayInfo(SYNC_UNINITIALISED).as_row())
