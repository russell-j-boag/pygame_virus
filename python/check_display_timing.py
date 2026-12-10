"""Display timing check: vsync and frame budget with the task's real trial frames.

Run on every collection computer, on the monitor used for testing, with the
same settings as a session (fullscreen by default). It creates the task window
exactly as virus_task.py does (python/display_timing.py), then for --seconds
renders real trial frames: 3600 moving dots on the 120 Hz motion clock, the
aid label and the run border (cycling through the run colours), with a new
dot field every second. It records every flip interval (PTB GetSecs, the RT
clock), the CPU time per frame for motion + drawing, and late flips.

PASS = vsync verified, late flips (interval > 1.5 refresh periods) < 1% of
frames, and median frame work < 50% of the refresh period. Exit code 1 on
FAIL. A JSON report is written (never overwriting an existing file).

This does not measure physical display latency (no photodiode).
"""

import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import platform
import statistics
import sys
import time

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
import pygame  # noqa: E402

import display_timing as dt  # noqa: E402
import virus_task as task  # noqa: E402

LATE_FRACTION_MAX = 0.01
WORK_FRACTION_MAX = 0.50


def summarise(info, intervals, work_s):
    """PASS/FAIL summary from the display info, flip intervals and per-frame work times (s)."""
    period = dt.nominal_period_s(info, task.FPS)
    n = len(intervals)
    late = sum(x > dt.LATE_FLIP_FACTOR * period for x in intervals)
    med_work = statistics.median(work_s) if work_s else None
    checks = {
        "vsync_verified": info.sync_mode == dt.SYNC_VERIFIED,
        "late_flips_below_1pct": n > 0 and late / n < LATE_FRACTION_MAX,
        "median_work_below_half_period": med_work is not None and med_work < WORK_FRACTION_MAX * period,
    }

    def q(xs, p):
        return sorted(xs)[min(len(xs) - 1, int(p * len(xs)))] if xs else None
    return {
        "passed": all(checks.values()),
        "checks": checks,
        "refresh_hz": info.refresh_hz,
        "period_s": period,
        "n_frames": n,
        "n_late_flips": late,
        "late_fraction": late / n if n else None,
        "median_flip_interval_s": statistics.median(intervals) if intervals else None,
        "sd_flip_interval_s": statistics.stdev(intervals) if n > 1 else None,
        "max_flip_interval_s": max(intervals) if intervals else None,
        "median_work_s": med_work,
        "p95_work_s": q(work_s, .95),
        "max_work_s": max(work_s) if work_s else None,
        "work_fraction_of_period": None if med_work is None else med_work / period,
    }


def default_output():
    stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    return Path("analysis_outputs/display_timing") / f"display_{sys.platform}_{stamp}.json"


def clock():
    try:
        from psychtoolbox import GetSecs
        return GetSecs, "psychtoolbox.GetSecs"
    except Exception:   # diagnostic still runs; recorded in the report
        return time.perf_counter, "time.perf_counter"


def run(seconds, fullscreen):
    pygame.init()
    pygame.display.set_caption("Virus display timing check")
    now, clock_name = clock()
    # allow_no_vsync: always finish and report; a non-verified display FAILS below.
    screen, info = dt.create_task_display(fullscreen=fullscreen, windowed_size=(task.BASE_W, task.BASE_H),
                                          allow_no_vsync=True)
    task.set_display_info(info)
    task.initialize_ui_metrics(screen)
    fonts = task.load_ui_fonts()
    layer = pygame.Surface((task.WIDTH, task.HEIGHT), pygame.SRCALPHA)
    center = (task.WIDTH // 2, task.HEIGHT // 2 + task.S(20))
    period = dt.nominal_period_s(info, task.FPS)
    ui = {"fonts": fonts, "key_names": {"black": "D", "white": "J"}, "trials_left": 50, "n_trials": 100,
          "border_colour": None}
    aid = {"mode": "automation", "label": "BLACK", "visible": True}
    pyclock = pygame.time.Clock()

    flips, work = [], []
    stamps = []
    start = now()
    trial_start = None
    steps_done = 0
    dots = []
    trial_idx = -1
    try:
        while now() - start < seconds:
            for ev in pygame.event.get():
                if ev.type == pygame.KEYDOWN and ev.key == pygame.K_ESCAPE:
                    raise KeyboardInterrupt
            pyclock.tick(task.FRAME_RATE_CAP)
            t0 = time.perf_counter()
            t_now = now()
            if trial_start is None or t_now - trial_start >= 1.0:
                trial_idx += 1
                prop = 0.5 + (0.08 if trial_idx % 2 else -0.02)
                dots, _, _ = task.make_trial_dots(task.N_DOTS, prop, center, task.DISH_RADIUS)
                ui["border_colour"] = task.RUN_BORDER_COLOURS[trial_idx % len(task.RUN_BORDER_COLOURS)][1]
                aid["label"] = "BLACK" if trial_idx % 2 else "WHITE"
                trial_start, steps_done = None, 0
                n_steps = 1
            else:
                n_steps = task.motion_steps_due(t_now - trial_start + period, steps_done)
            for _ in range(n_steps):
                task.update_dots(dots, center, task.DISH_RADIUS)
            steps_done += n_steps
            elapsed_ms = 0.0 if trial_start is None else (t_now - trial_start) * 1000.0
            task.draw_trial_frame(screen, layer, dots, center, aid, ui, ms_left=max(0.0, 5000 - elapsed_ms))
            work.append(time.perf_counter() - t0)
            pygame.display.flip()
            stamp = now()
            stamps.append(stamp)
            if trial_start is None:
                trial_start = stamp
    except KeyboardInterrupt:
        print("[DISPLAY CHECK] Stopped early with Esc.")
    finally:
        pygame.quit()
    flips = [b - a for a, b in zip(stamps, stamps[1:])]
    return info, flips, work[1:], clock_name


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--windowed", action="store_true", help="Windowed BASE_W x BASE_H instead of fullscreen.")
    parser.add_argument("--seconds", type=float, default=10.0, help="Duration of the rendering test (default 10).")
    parser.add_argument("--output", type=Path, default=None,
                        help="JSON report path (default analysis_outputs/display_timing/display_<platform>_<UTC>.json);"
                             " never overwritten.")
    args = parser.parse_args(argv)
    output = args.output or default_output()
    if output.exists():
        parser.error(f"Output already exists: {output}")

    info, intervals, work, clock_name = run(args.seconds, fullscreen=not args.windowed)
    summary = summarise(info, intervals, work)
    report = {
        "timestamp_utc": datetime.now(timezone.utc).isoformat(),
        "platform": platform.platform(),
        "python": sys.version,
        "clock": clock_name,
        "fullscreen": not args.windowed,
        "seconds": args.seconds,
        "n_dots": task.N_DOTS,
        "motion_step_hz": task.MOTION_STEP_HZ,
        "display": info.as_row(),
        "summary": summary,
        "flip_intervals_s": intervals,
        "frame_work_s": work,
        "physical_latency_validated": False,
    }
    output.parent.mkdir(parents=True, exist_ok=True)
    with output.open("x") as handle:
        json.dump(report, handle, indent=1, allow_nan=False, default=str)
        handle.write("\n")

    def ms(x):
        return "NA" if x is None else f"{x * 1000:.2f} ms"
    print(f"\nDisplay: {info.sync_mode}, refresh {info.refresh_hz or float('nan'):.2f} Hz, "
          f"driver {info.driver}, window {info.window_size}")
    print(f"Frames: {summary['n_frames']}, flip interval median {ms(summary['median_flip_interval_s'])} "
          f"(SD {ms(summary['sd_flip_interval_s'])}, max {ms(summary['max_flip_interval_s'])})")
    print(f"Late flips (> {dt.LATE_FLIP_FACTOR} periods): {summary['n_late_flips']} "
          f"({(summary['late_fraction'] or 0) * 100:.2f}%; must be < {LATE_FRACTION_MAX:.0%})")
    print(f"Frame work (motion + draw): median {ms(summary['median_work_s'])}, p95 {ms(summary['p95_work_s'])}, "
          f"max {ms(summary['max_work_s'])} (median must be < {WORK_FRACTION_MAX:.0%} of {ms(summary['period_s'])})")
    for name, ok in summary["checks"].items():
        print(f"  [{'PASS' if ok else 'FAIL'}] {name}")
    print(f"\n{'PASS' if summary['passed'] else 'FAIL'}  (report: {output})")
    return 0 if summary["passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
