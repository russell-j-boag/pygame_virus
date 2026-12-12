"""Pupil-ready display: greyscale, near-constant luminance between samples.

Renders (SDL dummy driver, no window) the task's in-block frames at two
resolutions:

  * trial frames with 50/50 samples: CALIBRATION (no banner), MANUAL (masked
    "#####" banner), AUTOMATION1 (95%) and AUTOMATION2 (65%) with BLACK and WHITE
    recommendations, early / mid / late in a block (the progress bar fills);
  * fixation (brightness disc + cross), feedback (CORRECT / INCORRECT / TOO SLOW),
    the in-block "Press any key to continue" prompt, the experimenter's eye-tracker
    check and the EyeLink drift-check target (calibration graphics with the
    brightness disc as backdrop);

and checks that

  * every pixel is grey (R == G == B; no coloured text, banners or flashes);
  * the mean luminance of every frame (linearised sRGB, Rec.709 weights) is within
    +/-2% of the mean over the 50/50 trial frames;
  * the per-trial luminance columns are exact (they equal a numpy measurement of
    the rendered trial frame) and have the expected sign for V-BLACK / V-WHITE;
  * the pre-task instruction slides are grey too.

The stimulus itself is not luminance-matched (that would remove the task): the
table also reports frames at the largest and a typical delta, so the size of the
stimulus-driven luminance change is documented.

Run as a script to print the luminance table:
  python tests/test_eye_tracking_display.py --table
"""

import os
from pathlib import Path
import random
import statistics
import sys
import unittest
from unittest.mock import patch

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ.setdefault("SDL_VIDEODRIVER", "dummy")
os.environ.setdefault("SDL_AUDIODRIVER", "dummy")
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
sys.path.insert(0, str(ROOT / "tests"))
import numpy as np
import pygame
import types
import virus_task as task
import instructions
import eyelink_pygame_display as eld

TOLERANCE = 0.02
RESOLUTIONS = ((1280, 720), (1920, 1080))
TYPICAL_DELTA = 0.03


def linear(a):
    a = np.asarray(a, dtype=float) / 255.0
    return np.where(a <= 0.04045, a / 12.92, ((a + 0.055) / 1.055) ** 2.4)


def mean_luminance(surface) -> float:
    lin = linear(pygame.surfarray.array3d(surface))
    return float((0.2126 * lin[..., 0] + 0.7152 * lin[..., 1] + 0.0722 * lin[..., 2]).mean())


def is_grey(surface) -> bool:
    a = pygame.surfarray.array3d(surface)
    return bool((a[..., 0] == a[..., 1]).all() and (a[..., 1] == a[..., 2]).all())


def text_box(surface) -> pygame.Rect:
    """Bounding box of everything drawn on the plain between-block background."""
    ys, xs = np.nonzero((pygame.surfarray.array3d(surface) != task.BG_INSTRUCTIONS[0]).any(axis=2).T)
    return pygame.Rect(xs.min(), ys.min(), xs.max() - xs.min() + 1, ys.max() - ys.min() + 1)


def dish_mask(w, h):
    tmp = pygame.Surface((w, h))
    tmp.fill((0, 0, 0))
    pygame.draw.circle(tmp, (255, 255, 255), task.dish_center(), task.DISH_RADIUS, 0)
    return pygame.surfarray.array3d(tmp)[..., 0] == 255


def aid_payload(block, label=None):
    if block in ("AUTOMATION1", "AUTOMATION2"):
        return {"mode": "automation", "label": label, "visible": True, "transparency_level": "none",
                "evidence_black_pct": None, "evidence_white_pct": None}
    return {"mode": "masked" if block == "MANUAL" else "none", "label": None, "visible": True,
            "transparency_level": "none", "evidence_black_pct": None, "evidence_white_pct": None}


def setup(w, h):
    screen = pygame.display.set_mode((w, h))
    task.initialize_ui_metrics(screen)
    fonts = task.load_ui_fonts()
    task.calibrate_brightness_disc()
    return screen, fonts


def render_frames(w, h, n_reps=2, seed=3):
    """{frame name: [(luminance, grey, extra), ...]} for one resolution."""
    screen, fonts = setup(w, h)
    layer = pygame.Surface((w, h), pygame.SRCALPHA)
    center = task.dish_center()
    random.seed(seed)
    frames = {}

    def add(name, extra=None):
        frames.setdefault(name, []).append((mean_luminance(screen), is_grey(screen), extra))

    n_trials = task.PART_N_TRIALS                    # the progress bar counts within the part
    for block, labels in (("CALIBRATION", (None,)), ("MANUAL", (None,)),
                          ("AUTOMATION1", ("BLACK", "WHITE")), ("AUTOMATION2", ("BLACK", "WHITE"))):
        acc = task.AID_ACCURACY_BY_BLOCK.get(block)
        for label in labels:
            for trials_left in (n_trials, n_trials // 2, 1):
                for _ in range(n_reps):
                    dots, _, _ = task.make_trial_dots(task.N_DOTS, 0.5, center, task.DISH_RADIUS)
                    ui = {"fonts": fonts, "key_names": {"black": "D", "white": "J"},
                          "trials_left": trials_left, "n_trials": n_trials}
                    task.draw_trial_frame(screen, layer, dots, center, aid_payload(block, label), ui, ms_left=6400)
                    name = f"trial {block}" + (f" ({acc:.2f}) aid {label}" if label else "")
                    add(name)
    # Stimulus frames (MANUAL banner, mid-block): 50/50 and +/- delta.
    ui = {"fonts": fonts, "key_names": {"black": "D", "white": "J"},
          "trials_left": n_trials // 2, "n_trials": n_trials}
    for name, prop in (("stim 50/50", 0.5),
                       (f"stim V-BLACK +{TYPICAL_DELTA:.2f}", 0.5 + TYPICAL_DELTA),
                       (f"stim V-WHITE -{TYPICAL_DELTA:.2f}", 0.5 - TYPICAL_DELTA),
                       (f"stim V-BLACK max +{task.DELTA_MAX:.2f}", 0.5 + task.DELTA_MAX),
                       (f"stim V-WHITE max -{task.DELTA_MAX:.2f}", 0.5 - task.DELTA_MAX)):
        for _ in range(n_reps):
            dots, _, _ = task.make_trial_dots(task.N_DOTS, prop, center, task.DISH_RADIUS)
            task.draw_trial_frame(screen, layer, dots, center, aid_payload("MANUAL"), ui, ms_left=6400)
            add(name, task.stimulus_luminance_fields(dots, center))
    task.draw_fixation_frame(screen)
    add("fixation")
    for msg in ("CORRECT", "INCORRECT", "TOO SLOW"):
        task.draw_feedback_screen_state(screen, fonts["feedback"], msg, prompt_font=fonts["body"])
        add(f"feedback {msg}")
    task.draw_press_any_key_state(screen, fonts["body"])
    add("press any key")
    task.draw_et_operator_state(screen, fonts["body"], list(task.ET_OPERATOR_LINES))
    add("eye-tracker check")
    disp = calibration_display(screen, task.current_px_per_deg() if task.AOI_LAYOUT else 37.9)
    disp.draw_cal_target(*task.dish_center())
    add("drift-check target")
    disp.draw_cal_target(int(w * .1), int(h * .1))
    add("calibration target (corner)")
    return frames


def fake_pylink():
    """Just enough of pylink for the custom display (pylink itself is tested in test_eyetracker)."""
    class KeyInput:
        def __init__(self, key, mod=0, state=0):
            self.key, self.mod, self.state = key, mod, state
    return types.SimpleNamespace(
        EyeLinkCustomDisplay=object, KeyInput=KeyInput, ENTER_KEY=13, ESC_KEY=27, CURS_UP=18432,
        CURS_DOWN=20480, CURS_LEFT=19200, CURS_RIGHT=19712, PAGE_UP=18688, PAGE_DOWN=20736,
        F1_KEY=15104, F2_KEY=15360, F3_KEY=15616, F4_KEY=15872, F5_KEY=16128, F6_KEY=16384, F7_KEY=16640,
        F8_KEY=16896, F9_KEY=17152, F10_KEY=17408, CR_HAIR_COLOR=1, PUPIL_HAIR_COLOR=2, PUPIL_BOX_COLOR=3,
        SEARCH_LIMIT_BOX_COLOR=4, MOUSE_CURSOR_COLOR=5,
    )


def calibration_display(screen, px_per_deg=30.0, events=()):
    """The task's calibration graphics as run_experiment configures them (tracker.open_session)."""
    return eld.make_pygame_display(fake_pylink(), screen, bg_color=task.BG, fg_color=task.ELEMENT_COLOR,
                                   px_per_deg=px_per_deg, flip=lambda: None, event_source=lambda: list(events),
                                   backdrop=task.draw_brightness_disc)


def luminance_table():
    pygame.init()
    out = []
    for w, h in RESOLUTIONS:
        frames = render_frames(w, h)
        trial = [v for k, vals in frames.items() if k.startswith("trial") for v, _, _ in vals]
        ref = statistics.mean(trial)
        for name, vals in frames.items():
            lum = [v for v, _, _ in vals]
            extras = [e for _, _, e in vals if e]
            out.append(dict(
                resolution=f"{w}x{h}", frame=name, n=len(vals), mean=statistics.mean(lum),
                dev_pct=100 * (statistics.mean(lum) / ref - 1),
                min_pct=100 * (min(lum) / ref - 1), max_pct=100 * (max(lum) / ref - 1),
                grey=all(g for _, g, _ in vals), ref=ref, disc_grey=task.BRIGHTNESS_DISC_COLOR[0],
                stim_lum_diff_pct=statistics.mean(e["stim_lum_diff_pct"] for e in extras) if extras else None,
                screen_lum_diff_pct=statistics.mean(e["screen_lum_diff_pct"] for e in extras) if extras else None,
            ))
    return out


class LuminanceTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.table = luminance_table()

    def rows(self, prefix=""):
        return [r for r in self.table if r["frame"].startswith(prefix)]

    def test_all_frames_are_grey(self):
        for row in self.table:
            self.assertTrue(row["grey"], row)

    def test_between_sample_frames_within_two_percent_of_trial_mean(self):
        for row in self.table:
            if row["frame"].startswith("stim") and row["frame"] != "stim 50/50":
                continue   # the stimulus itself: reported, not matched
            self.assertLessEqual(abs(row["min_pct"]), 100 * TOLERANCE, row)
            self.assertLessEqual(abs(row["max_pct"]), 100 * TOLERANCE, row)

    def test_every_condition_rendered(self):
        names = {r["frame"] for r in self.table}
        for needed in ("fixation", "trial CALIBRATION", "trial MANUAL", "feedback CORRECT", "feedback INCORRECT",
                       "feedback TOO SLOW", "press any key", "eye-tracker check", "drift-check target",
                       "trial AUTOMATION1 (0.95) aid BLACK", "trial AUTOMATION1 (0.95) aid WHITE",
                       "trial AUTOMATION2 (0.65) aid BLACK", "trial AUTOMATION2 (0.65) aid WHITE"):
            self.assertIn(needed, names)

    def test_stimulus_luminance_columns_have_the_expected_sign_and_size(self):
        for row in self.rows("stim"):
            if "V-BLACK" in row["frame"]:
                self.assertLess(row["stim_lum_diff_pct"], 0, row)
                self.assertLess(row["dev_pct"], 0, row)
            elif "V-WHITE" in row["frame"]:
                self.assertGreater(row["stim_lum_diff_pct"], 0, row)
                self.assertGreater(row["dev_pct"], 0, row)
            else:
                self.assertLess(abs(row["stim_lum_diff_pct"]), 1.0, row)
            # The logged whole-screen change tracks the measured frame change (HUD excluded).
            self.assertAlmostEqual(row["screen_lum_diff_pct"], row["dev_pct"], delta=1.0)

    def test_palette_is_greyscale(self):
        for name in ("BG", "BG_INSTRUCTIONS", "ELEMENT_COLOR", "TEXT_COLOR", "AID_TEXT_COLOR", "FIX_COLOR",
                     "FEEDBACK_CORRECT_COLOR", "FEEDBACK_ERROR_COLOR", "FEEDBACK_SLOW_COLOR", "DISH_FILL",
                     "BRIGHTNESS_DISC_COLOR", "BUTTON_FILL", "BUTTON_LABEL", "BUTTON_DISABLED_FILL",
                     "SLIDER_TRACK_COLOR", "INPUT_BORDER_INACTIVE"):
            c = getattr(task, name)
            self.assertEqual(len(set(c[:3])), 1, name)
        self.assertFalse(task.TEXT_COLORING_AID_ON)
        self.assertEqual(task.COLOR_TOKENS_AID, {})
        self.assertEqual(task.BG_INSTRUCTIONS, task.BG)


class StimulusLuminanceTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        pygame.init()

    def test_measurement_equals_the_rendered_dish(self):
        for w, h in RESOLUTIONS:
            screen, fonts = setup(w, h)
            layer = pygame.Surface((w, h), pygame.SRCALPHA)
            center = task.dish_center()
            mask = dish_mask(w, h)
            ui = {"fonts": fonts, "key_names": {"black": "D", "white": "J"}, "trials_left": 10, "n_trials": 200}
            random.seed(11)
            for prop in (0.25, 0.47, 0.5, 0.53, 0.75):
                dots, _, _ = task.make_trial_dots(task.N_DOTS, prop, center, task.DISH_RADIUS)
                task.draw_trial_frame(screen, layer, dots, center, aid_payload("CALIBRATION"), ui, ms_left=5000)
                truth = float(linear(pygame.surfarray.array3d(screen)[..., 0])[mask].mean())
                self.assertAlmostEqual(task.measure_dish_luminance(dots, center), truth, places=9,
                                       msg=f"{w}x{h} prop {prop}")

    def test_disc_matches_the_5050_reference(self):
        for w, h in RESOLUTIONS + ((1512, 982), (2560, 1440)):
            setup(w, h)
            grey = task.BRIGHTNESS_DISC_COLOR[0]
            self.assertLess(abs(task.grey_luminance(grey) / task.LUM_REF_DISH - 1), 0.01, (w, h, grey))
            self.assertGreater(grey, task.DISH_FILL[0])

    def test_calibration_leaves_the_random_stream_alone(self):
        setup(1280, 720)
        random.seed(5)
        a = [random.random() for _ in range(3)]
        random.seed(5)
        task.calibrate_brightness_disc()
        b = [random.random() for _ in range(3)]
        self.assertEqual(a, b)

    def test_fixation_frame_layout(self):
        screen, _ = setup(1280, 720)
        task.draw_fixation_frame(screen)
        cx, cy = task.dish_center()
        self.assertEqual(tuple(screen.get_at((cx, cy)))[:3], task.FIX_COLOR)
        self.assertEqual(tuple(screen.get_at((cx + task.DISH_RADIUS // 2, cy + task.DISH_RADIUS // 2)))[:3],
                         task.BRIGHTNESS_DISC_COLOR)
        self.assertEqual(tuple(screen.get_at((5, 5)))[:3], task.BG)

    def test_operator_text_fits_inside_the_disc(self):
        for w, h in ((1280, 720), (1920, 1080), (1512, 982)):
            _, fonts = setup(w, h)
            widest = max(fonts["body"].size(line)[0] for line in task.ET_OPERATOR_LINES)
            self.assertLess(widest, 1.8 * task.DISH_RADIUS, (w, h))

    def test_experimenter_screen_matches_the_other_plain_screens(self):
        """The wait before the first camera set-up: the agreed wording, one line each, drawn plain (no brightness
        disc, so outside the 2% rule for task frames): grey, as bright as the BREAK and block-complete screens, and
        inside the window."""
        self.assertEqual(task.ET_EXPERIMENTER_LINES, (
            "Eye tracking", "", "Please let the experimenter know you are ready to move to the chin rest.", "",
            "Experimenter: press ENTER to start the camera set-up."))
        for w, h in RESOLUTIONS:
            with self.subTest(res=(w, h)):
                screen, fonts = setup(w, h)
                task.draw_break_state(screen, fonts["title"], fonts["body"])
                plain = [mean_luminance(screen)]
                with patch.object(task, "wait_for_keypress"), patch.object(pygame.display, "flip"):
                    task.show_block_complete_screen(screen, None, fonts["body"], "MANUAL")
                plain.append(mean_luminance(screen))
                task.draw_et_experimenter_state(screen, fonts["body"])
                self.assertTrue(is_grey(screen))
                self.assertEqual(tuple(screen.get_at((5, 5)))[:3], task.BG_INSTRUCTIONS)
                for ref in plain:
                    self.assertLess(abs(mean_luminance(screen) / ref - 1), .01)
                box = text_box(screen)
                self.assertTrue(screen.get_rect().inflate(-2 * task.S(120), -2 * task.S(120)).contains(box), box)
                self.assertLessEqual(abs(box.centerx - w // 2), 2)

    def test_break_screen_between_the_parts(self):
        """The BREAK screen between a condition's two parts: the agreed wording, grey on the task background, and
        its text inside the window at every resolution, with each sentence on one line of its own."""
        self.assertEqual(task.BREAK_TITLE, "BREAK")
        self.assertEqual(task.BREAK_BODY, "You have finished the first half of this block.\nTake a short break, then "
                                          "press any key to start the second half.")
        for w, h in RESOLUTIONS:
            with self.subTest(res=(w, h)):
                screen, fonts = setup(w, h)
                task.draw_break_state(screen, fonts["title"], fonts["body"])
                self.assertTrue(is_grey(screen))
                self.assertEqual(tuple(screen.get_at((2, 2)))[:3], task.BG_INSTRUCTIONS)
                drawn = [(x, y) for y in range(0, h, 2) for x in range(0, w, 2)
                         if tuple(screen.get_at((x, y)))[:3] != task.BG_INSTRUCTIONS]
                xs, ys = [x for x, _ in drawn], [y for _, y in drawn]
                self.assertGreaterEqual(min(xs), task.S(100))
                self.assertLessEqual(max(xs), w - task.S(100))
                self.assertGreater(min(ys), h * .2)
                self.assertLess(max(ys), h * .8)
                lines = task.layout_rich_text_blocks(task.BREAK_BODY, fonts["body"], max_width=w - task.S(240))
                self.assertEqual(len(lines), 2)

    def test_luminance_fields_are_empty_before_calibration(self):
        saved = task.LUM_REF_DISH
        try:
            task.LUM_REF_DISH = None
            self.assertEqual(task.stimulus_luminance_fields([], (0, 0)), dict.fromkeys(task.LUMINANCE_FIELDS))
        finally:
            task.LUM_REF_DISH = saved

    def test_trial_rows_carry_the_luminance_columns(self):
        from test_display_timing import VsyncFakeTiming, run_vsync_trial
        setup(1280, 720)
        timing = VsyncFakeTiming(refresh_hz=60, draw_s=.004)
        timing.respond_at(.5, "D")
        install = timing.install
        timing.install = lambda stack, module: install(stack, module, real_dots=True)   # real samples
        row, _ = run_vsync_trial(timing)
        for field in task.LUMINANCE_FIELDS:
            self.assertIsNotNone(row[field], field)
        self.assertEqual(row["brightness_disc_grey"], task.BRIGHTNESS_DISC_COLOR[0])
        self.assertEqual(row["lum_ref_5050"], round(task.LUM_REF_DISH, 6))
        black = row["vblack_prop"] > 0.5
        self.assertEqual(row["stim_lum_diff_pct"] < 0, black)


class CalibrationDisplayTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        pygame.init()

    def test_backdrop_is_the_brightness_disc_and_targets_are_grey(self):
        screen, _ = setup(1280, 720)
        disp = calibration_display(screen, px_per_deg=25.0)
        disp.setup_cal_display()
        cx, cy = task.dish_center()
        self.assertEqual(tuple(screen.get_at((5, 5)))[:3], task.BG)
        self.assertEqual(tuple(screen.get_at((cx + 100, cy + 100)))[:3], task.BRIGHTNESS_DISC_COLOR)
        disp.draw_cal_target(cx, cy)
        ring = (disp.inner_r + disp.outer_r) // 2
        self.assertEqual(tuple(screen.get_at((cx + ring, cy)))[:3], task.ELEMENT_COLOR)
        self.assertEqual(tuple(screen.get_at((cx + disp.outer_r + 3, cy)))[:3], task.BRIGHTNESS_DISC_COLOR)
        self.assertTrue(is_grey(screen))
        disp.clear_cal_display()
        self.assertEqual(tuple(screen.get_at((cx, cy)))[:3], task.BRIGHTNESS_DISC_COLOR)
        self.assertEqual(disp.targets_drawn[-1], (cx, cy))

    def test_key_translation(self):
        pl = fake_pylink()
        self.assertEqual(eld.pylink_key_code(pl, pygame.K_RETURN, "\r"), 13)
        self.assertEqual(eld.pylink_key_code(pl, pygame.K_ESCAPE, "\x1b"), 27)
        self.assertEqual(eld.pylink_key_code(pl, pygame.K_UP, ""), 18432)
        self.assertEqual(eld.pylink_key_code(pl, pygame.K_c, "c"), ord("c"))
        screen = pygame.display.set_mode((640, 360))
        ev = [types.SimpleNamespace(type=pygame.KEYDOWN, key=pygame.K_RETURN, unicode="\r", mod=0)]
        disp = calibration_display(screen, events=ev)
        self.assertEqual([k.key for k in disp.get_input_key()], [13])


class InstructionSlideTests(unittest.TestCase):
    def test_slides_are_grey_and_on_the_task_background(self):
        pygame.init()
        screen = pygame.display.set_mode((1280, 720))
        fonts = instructions.configure_display(screen)
        title, body, button, small, aid_label, aid = fonts
        random.seed(1234)
        for i, slide in enumerate(instructions.SLIDES):
            instructions.draw_slide(screen, title, body, button, small, aid_label, aid, i)
            self.assertTrue(is_grey(screen), (i, slide.get("title"), slide.get("callout")))
            self.assertEqual(tuple(screen.get_at((3, 3)))[:3], task.BG, i)
            lum = mean_luminance(screen)
            self.assertLess(abs(lum / task.grey_luminance(128) - 1), 0.25, (i, lum))

    def test_slide_trial_frame_matches_the_task_layout(self):
        for name in ("DISH_CENTER_DY_BASE", "RESP_LABEL_BOTTOM_MARGIN_BASE", "RESP_LABEL_LINE_GAP_BASE",
                     "RESP_LABEL_INNER_X_BASE", "DISH_RADIUS_BASE", "N_DOTS"):
            self.assertEqual(getattr(instructions, name), getattr(task, name), name)
        pygame.init()
        for w, h in ((1280, 720), (1920, 1080)):
            with self.subTest(res=(w, h)):
                screen, fonts = setup(w, h)
                ifonts = instructions.configure_display(screen)
                meta = instructions.draw_example_task_display(screen, ifonts[0], ifonts[1], ifonts[3],
                                                              ifonts[4], ifonts[5])
                self.assertEqual(meta["dish_center"], task.dish_center())
                self.assertEqual(meta["dish_radius"], task.DISH_RADIUS)
                lay = task.response_label_layout(fonts["small"])
                self.assertEqual(meta["prompt_cols"], (lay["D"], lay["J"]))

    def test_text_slides_clear_the_buttons(self):
        """Every text slide's lowest drawn text row lies above the BACK / NEXT buttons."""
        for w, h in ((1280, 720), (1920, 1080), (1512, 982)):
            pygame.init()
            screen = pygame.display.set_mode((w, h))
            fonts = instructions.configure_display(screen)
            S = instructions.S
            button_top = h - S(34) - S(58)
            for i, slide in enumerate(instructions.SLIDES):
                if slide.get("kind", "text") != "text":
                    continue
                with self.subTest(res=(w, h), slide=i + 1):
                    instructions.draw_slide(screen, *fonts, i)
                    lowest = max(y for y in range(button_top) for x in range(S(40) + S(170), w - S(40) - S(170), 2)
                                 if tuple(screen.get_at((x, y)))[:3] != task.BG)
                    self.assertLess(lowest, button_top - S(10))

    def test_eye_tracking_slides_describe_the_dots(self):
        """Two EYE TRACKING slides, as in the ATC task (wording kept identical across the two tasks): eye
        tracking from the second block on (the staircase block is not tracked), then the calibration dots
        after the first block and the drift-check dot before every later block and after each mid-block break."""
        idx = [i for i, s in enumerate(instructions.SLIDES) if s.get("title") == "EYE TRACKING"]
        self.assertEqual(len(idx), 2)
        self.assertEqual(idx[1], idx[0] + 1)
        first, second = (instructions.SLIDES[i]["body"] for i in idx)
        self.assertEqual(first, (
            "From the second block onwards, we will record where you look on the screen with an eye tracker, a small "
            "camera below the display.\n\n"
            "In those blocks, please rest your chin on the chin rest and your forehead against the bar, and keep your "
            "head as still as you can while the trials are running.\n\n"
            "You can blink as usual. If you need to move or take a break, wait until the message 'Press any key to "
            "continue' is showing."))
        self.assertEqual(second, (
            "After the first block, you will move to the chin rest and see a series of dots. You may see them again "
            "between blocks. Look at the centre of each dot until it moves.\n\n"
            "A single dot will also appear at the start of every block from then on, and after the break in the "
            "middle of each block. Look at it until it disappears.\n\n"
            "The experimenter will check the camera between blocks."))
        self.assertNotIn("calibrat", (first + second).lower())

    def test_no_transparency_level_slides(self):
        callouts = {s.get("callout") for s in instructions.SLIDES}
        titles = {s.get("title") for s in instructions.SLIDES}
        self.assertFalse({"transparency_none", "transparency_low", "transparency_high"} & callouts)
        self.assertNotIn("TRANSPARENCY LEVELS", titles)
        self.assertIn("EYE TRACKING", titles)


def tearDownModule():
    """Leave the module state as a bare import has it (other test modules run trials uncalibrated)."""
    task.LUM_REF_DISH = None
    task.LUM_REF_SCREEN = None
    task.BRIGHTNESS_DISC_COLOR = task.DISH_FILL


def print_table():
    rows = luminance_table()
    for res in dict.fromkeys(r["resolution"] for r in rows):
        sub = [r for r in rows if r["resolution"] == res]
        print(f"\n{res}: 50/50 trial-frame mean luminance {sub[0]['ref']:.5f} (linear, Rec.709); "
              f"brightness disc grey {sub[0]['disc_grey']}")
        print(f"{'frame':<38}{'n':>4}{'mean':>10}{'dev %':>8}{'min %':>8}{'max %':>8}{'dish %':>9}  grey")
        for r in sub:
            dish = f"{r['stim_lum_diff_pct']:+9.2f}" if r["stim_lum_diff_pct"] is not None else " " * 9
            print(f"{r['frame']:<38}{r['n']:>4}{r['mean']:>10.5f}{r['dev_pct']:>+8.2f}"
                  f"{r['min_pct']:>+8.2f}{r['max_pct']:>+8.2f}{dish}  {r['grey']}")


if __name__ == "__main__":
    if "--table" in sys.argv:
        print_table()
    else:
        unittest.main()
