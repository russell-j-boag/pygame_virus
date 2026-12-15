"""Response labels: laid out as in pygame_virus_eye_tracking, inside the run border, identical on the slides."""

import math
import os
from pathlib import Path
import sys
import unittest

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
os.environ["SDL_VIDEODRIVER"] = "dummy"
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import pygame
import virus_task as task
import instructions
import capture_instruction_screenshots as cap_ins
import capture_virus_task_screenshots as cap_task

RESOLUTIONS = ((1280, 720), (1920, 1080), (1512, 982))


def task_layout(w, h):
    pygame.display.set_mode((w, h))
    cap_task.initialize_task_metrics(w, h)
    fonts = task.load_ui_fonts()
    return fonts, task.response_label_layout(fonts["small"])


class ResponseLabelLayoutTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        pygame.init()

    def test_constants_follow_the_eye_tracking_task_and_match_the_slides(self):
        # pygame_virus_eye_tracking: 3 px line gap, 120 px from the centre to each column, 8 px bottom
        # margin; here the margin also clears the run border.
        self.assertEqual((task.RESP_LABEL_LINE_GAP_BASE, task.RESP_LABEL_INNER_X_BASE), (3, 120))
        self.assertEqual(task.RESP_LABEL_BOTTOM_MARGIN_BASE, task.RUN_BORDER_WIDTH_BASE + 8)
        for name in ("RESP_LABEL_BOTTOM_MARGIN_BASE", "RESP_LABEL_LINE_GAP_BASE", "RESP_LABEL_INNER_X_BASE",
                     "RUN_BORDER_WIDTH_BASE", "DISH_RADIUS_BASE", "FONT_SMALL_BASE"):
            self.assertEqual(getattr(instructions, name), getattr(task, name), name)

    def test_columns_are_spread_apart_under_the_dish_and_inside_the_border(self):
        for w, h in RESOLUTIONS:
            with self.subTest(res=(w, h)):
                _, lay = task_layout(w, h)
                d, j = lay["D"], lay["J"]
                cx, cy = task.dish_center()
                self.assertEqual((cx - d.right, j.left - cx), (task.S(120), task.S(120)))
                self.assertEqual((d.size, d.top), (j.size, j.top))
                border = max(2, task.S(task.RUN_BORDER_WIDTH_BASE))
                self.assertGreaterEqual(h - border - d.bottom, task.S(8) - 1)
                ring = task.DISH_RADIUS + 3
                for col in (d, j):
                    nearest = (min(max(cx, col.left), col.right), min(max(cy, col.top), col.bottom))
                    self.assertGreater(math.dist(nearest, (cx, cy)), ring + task.S(8), col)

    def test_text_is_drawn_inside_the_columns_for_both_key_mappings(self):
        for w, h in RESOLUTIONS:
            for black, white in (("D", "J"), ("J", "D")):
                with self.subTest(res=(w, h), black=black):
                    fonts, lay = task_layout(w, h)
                    surface = pygame.Surface((w, h))
                    surface.fill(task.BG)
                    self.assertEqual(task.draw_trial_prompt_stacked(surface, fonts["small"], black, white), lay)
                    drawn = pygame.mask.from_threshold(surface, task.BG, (1, 1, 1, 255))
                    drawn.invert()
                    boxes = drawn.get_bounding_rects()
                    self.assertTrue(boxes)
                    for box in boxes:
                        self.assertTrue(lay["D"].contains(box) or lay["J"].contains(box), box)
                    # The column for the key that means V-BLACK has black text.
                    col = lay[black]
                    colours = {tuple(surface.get_at((x, y)))[:3] for x in range(col.left, col.right)
                               for y in range(col.top, col.bottom)}
                    self.assertIn(task.BLACK, colours)
                    self.assertNotIn(task.WHITE, colours)

    def test_trial_frame_and_slide_use_the_same_columns(self):
        for w, h in RESOLUTIONS:
            with self.subTest(res=(w, h)):
                _, lay = task_layout(w, h)
                cap_ins.initialize_instruction_metrics(w, h)
                screen = pygame.display.get_surface()
                title, body, _button, small, aid_label, aid = cap_ins.load_instruction_fonts()
                meta = instructions.draw_example_task_display(screen, title, body, small, aid_label, aid)
                self.assertEqual(meta["prompt_cols"], (lay["D"], lay["J"]))


if __name__ == "__main__":
    unittest.main()
