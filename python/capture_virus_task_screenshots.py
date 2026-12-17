"""
Render key Virus Detection Task screens to PNG without running full blocks.

Use the r-pygame interpreter from AGENTS.md, for example:

    ~/Library/r-miniconda-arm64/envs/r-pygame/bin/python \
        python/capture_virus_task_screenshots.py --overwrite

This renders the propensity-to-trust items and every block of the participant's
session in order. Each condition shows its first two runs (one per border
colour); --all-runs renders all 8.
"""

from __future__ import annotations

import argparse
import os
import random
import re
import shutil
import sys
import warnings
from pathlib import Path

os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
warnings.filterwarnings(
    "ignore",
    message="pkg_resources is deprecated as an API.*",
    category=UserWarning,
)

import pygame

import virus_task as task


DEFAULT_OUTPUT_DIR = Path("virus_task_screenshots")
DEFAULT_RESOLUTION = "1512x982"
DEFAULT_PARTICIPANT = 1
FILENAME_SAFE_RE = re.compile(r"[^a-z0-9]+")

FEEDBACK_EXAMPLES = (
    ("CORRECT", task.FEEDBACK_CORRECT_COLOR),
    ("INCORRECT", task.FEEDBACK_ERROR_COLOR),
    ("TOO SLOW", task.FEEDBACK_SLOW_COLOR),
)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description=(
            "Render key screens from python/virus_task.py to PNG without "
            "running full blocks."
        )
    )
    parser.add_argument(
        "--participant",
        type=int,
        default=DEFAULT_PARTICIPANT,
        help=f"Representative participant path to render. Default: {DEFAULT_PARTICIPANT}",
    )
    parser.add_argument(
        "--output-dir",
        default=str(DEFAULT_OUTPUT_DIR),
        help=f"Directory for PNG files. Default: {DEFAULT_OUTPUT_DIR}",
    )
    parser.add_argument(
        "--resolution",
        default=DEFAULT_RESOLUTION,
        help=(
            f"Capture size. Default: {DEFAULT_RESOLUTION}. Use 'current' for "
            "the current display size, or an explicit WIDTHxHEIGHT value."
        ),
    )
    parser.add_argument(
        "--overwrite",
        action="store_true",
        help="Replace an existing output directory before writing PNG files.",
    )
    parser.add_argument(
        "--all-runs",
        action="store_true",
        help="Render all 8 runs of each condition instead of the first two.",
    )
    return parser.parse_args()


def parse_explicit_resolution(value: str) -> tuple[int, int] | None:
    match = re.fullmatch(r"\s*(\d+)\s*x\s*(\d+)\s*", value.lower())
    if match is None:
        return None

    width = int(match.group(1))
    height = int(match.group(2))
    if width <= 0 or height <= 0:
        raise ValueError("resolution dimensions must be positive")
    return width, height


def detect_current_display_size() -> tuple[int, int]:
    try:
        pygame.display.init()
        if hasattr(pygame.display, "get_desktop_sizes"):
            sizes = pygame.display.get_desktop_sizes()
            sizes = [size for size in sizes if size[0] > 0 and size[1] > 0]
            if sizes:
                return sizes[0]

        info = pygame.display.Info()
        if info.current_w > 0 and info.current_h > 0:
            return info.current_w, info.current_h
    except pygame.error as exc:
        raise RuntimeError(str(exc)) from exc

    raise RuntimeError("Pygame could not determine the current display size")


def resolve_capture_size(value: str) -> tuple[int, int]:
    explicit = parse_explicit_resolution(value)
    if explicit is not None:
        return explicit

    if value.lower() == "current":
        return detect_current_display_size()

    raise ValueError(
        f"invalid --resolution {value!r}; use 'current' or WIDTHxHEIGHT"
    )


def initialize_task_metrics(width: int, height: int) -> None:
    task.WIDTH = width
    task.HEIGHT = height
    task.UI_SCALE = task.compute_ui_scale(width, height)

    task.DISH_RADIUS = task.S(task.DISH_RADIUS_BASE)
    task.DOT_RADIUS = max(1, task.S(task.DOT_RADIUS_BASE))

    task.VEL_WANDER_SD = task.SF(task.VEL_WANDER_SD_BASE)
    task.VEL_MAX = task.SF(task.VEL_MAX_BASE)
    task.VEL_INIT_RANGE = task.SF(task.VEL_INIT_RANGE_BASE)

    task.FIX_SIZE = task.S(task.FIX_SIZE_BASE)
    task.FIX_THICKNESS = max(1, task.S(task.FIX_THICKNESS_BASE))

    task.PB_W = task.S(task.PB_W_BASE)
    task.PB_H = task.S(task.PB_H_BASE)
    task.PB_PAD = task.S(task.PB_PAD_BASE)


def prepare_output_dir(output_dir: Path, overwrite: bool) -> None:
    if output_dir.exists():
        if not output_dir.is_dir():
            raise RuntimeError(f"output path exists and is not a directory: {output_dir}")
        if overwrite:
            shutil.rmtree(output_dir)
        elif any(output_dir.glob("*.png")):
            raise RuntimeError(
                f"{output_dir} already contains PNG files; pass --overwrite to replace them"
            )

    output_dir.mkdir(parents=True, exist_ok=True)


def slugify(label: str) -> str:
    slug = FILENAME_SAFE_RE.sub("_", label.lower()).strip("_")
    return slug or "screen"


class ScreenshotWriter:
    def __init__(self, output_dir: Path):
        self.output_dir = output_dir
        self.index = 0
        self.paths: list[Path] = []

    def save(self, surface: pygame.Surface, label: str) -> Path:
        self.index += 1
        path = self.output_dir / f"{self.index:03d}_{slugify(label)}.png"
        pygame.image.save(surface, str(path))
        self.paths.append(path)
        return path


def block_slug(block_cfg: dict) -> str:
    return f"b{block_cfg['block_idx']:02d}_{block_cfg['name']}"


def build_participant_blocks(participant_id: int) -> list[dict]:
    """Session blocks with the same intro flags as run_experiment()."""
    blocks = []
    first_aided_shown = False
    for position, block in enumerate(task.build_blocks_for_participant(participant_id)):
        cfg = task.copy_block_config(block)
        cfg["block_idx"] = cfg["SESSION_IDX"]
        cfg["participant_id"] = participant_id
        btype = task.block_type(cfg)
        cfg["SHOW_FULL_INTRO"] = position == 0 or btype == "CALIBRATION" or (
            btype == "AIDED" and not first_aided_shown
        )
        first_aided_shown = first_aided_shown or btype == "AIDED"
        blocks.append(cfg)
    return blocks


def save_screen(writer, surface, label, run_cfg=None):
    """Save a non-trial screen, adding the run border exactly as flip_display() does."""
    if run_cfg is not None and run_cfg.get("BORDER_COLOUR") is not None:
        task.draw_run_border(surface, run_cfg["BORDER_COLOUR"])
    return writer.save(surface, label)


def draw_example_trial(surface, fonts, keymap, block_cfg, trials_left):
    center = (task.WIDTH // 2, task.HEIGHT // 2 + task.S(20))
    dot_layer = pygame.Surface((task.WIDTH, task.HEIGHT), pygame.SRCALPHA)

    # Typical hard and easy levels (the population fallbacks), matching the run's difficulty.
    hard = task.has_runs(block_cfg) and task.run_difficulty(
        block_cfg["START_DIFFICULTY"], block_cfg["RUN_IDX"]) == "hard"
    vblack_prop = 0.5 + (task.FALLBACK_DELTA_HARD if hard else task.FALLBACK_DELTA_EASY)
    dots, n_vblack, n_vwhite = task.make_trial_dots(
        task.N_DOTS,
        vblack_prop,
        center,
        task.DISH_RADIUS,
    )
    stimulus = "BLACK" if n_vblack > n_vwhite else "WHITE"

    ui_payload = {
        "fonts": fonts,
        "key_names": {
            "black": keymap["key_black_name"],
            "white": keymap["key_white_name"],
        },
        "trials_left": trials_left,
        "n_trials": block_cfg["N_TRIALS"],
        "border_colour": block_cfg.get("BORDER_COLOUR"),
    }

    if block_cfg["AUTOMATION_ON"]:
        aid_mode = "automation"
    elif block_cfg.get("SHOW_AID_MASKED", False):
        aid_mode = "masked"
    else:
        aid_mode = "none"

    task.draw_trial_frame(
        surface,
        dot_layer,
        dots,
        center,
        {
            "mode": aid_mode,
            "label": stimulus if block_cfg["AUTOMATION_ON"] else None,
            "visible": True,
        },
        ui_payload,
        ms_left=task.trial_deadline_ms_for_block(block_cfg),
    )


def render_trials(writer, surface, fonts, keymap, cfg, prefix, trials_left, feedback_idx):
    """Fixation, stimulus and feedback of one trial; cfg carries the run's border, if any."""
    task.draw_fixation_screen_state(surface)
    save_screen(writer, surface, f"{prefix}_trial_fixation", cfg)

    draw_example_trial(surface, fonts, keymap, cfg, trials_left)
    writer.save(surface, f"{prefix}_trial_stimulus")

    feedback_msg, feedback_color = FEEDBACK_EXAMPLES[feedback_idx % len(FEEDBACK_EXAMPLES)]
    task.draw_feedback_screen_state(
        surface,
        fonts["feedback"],
        feedback_msg,
        bg_color=task.BG,
        text_color=feedback_color,
        prompt_text="Press any key to continue",
        prompt_font=fonts["body"],
        prompt_color=task.WHITE,
    )
    save_screen(writer, surface, f"{prefix}_trial_feedback_{feedback_msg.lower().replace(' ', '_')}", cfg)


def render_block(writer, surface, fonts, keymap, block_cfg, feedback_idx, all_runs=False):
    prefix = block_slug(block_cfg)

    if block_cfg["SHOW_FULL_INTRO"]:
        task.draw_main_instruction_screen_state(
            surface,
            fonts["title"],
            fonts["body"],
            fonts["body_bold"],
            key_black_name=keymap["key_black_name"],
            key_white_name=keymap["key_white_name"],
            button_enabled=True,
        )
        writer.save(surface, f"{prefix}_main_instructions")

    payload = task.get_block_instruction_payload(block_cfg["name"], block_cfg=block_cfg)
    for slide_idx in range(len(payload["slides"])):
        task.draw_block_instruction_slide_state(
            surface,
            fonts["title"],
            fonts["body"],
            block_name=block_cfg["name"],
            block_cfg=block_cfg,
            slide_idx=slide_idx,
            button_enabled=True,
        )
        writer.save(surface, f"{prefix}_block_instruction_{slide_idx + 1:02d}")

    if task.has_runs(block_cfg):
        for run_idx in range(1, (block_cfg["N_RUNS"] if all_runs else 2) + 1):
            run_cfg = task.run_config(block_cfg, run_idx)
            run_prefix = f"{prefix}_run{run_idx}_{task.RUN_BORDER_LABELS[run_cfg['BORDER_COLOUR_NAME']]}"
            task.draw_run_start_screen_state(surface, fonts["body"], run_cfg)
            save_screen(writer, surface, f"{run_prefix}_start", run_cfg)
            trials_left = block_cfg["N_TRIALS"] - (run_idx - 1) * block_cfg["RUN_N_TRIALS"]
            render_trials(writer, surface, fonts, keymap, run_cfg, run_prefix, trials_left,
                          feedback_idx + run_idx - 1)
    else:
        task.draw_begin_block_screen_state(surface, fonts["body"], block_cfg)
        writer.save(surface, f"{prefix}_begin_block")
        render_trials(writer, surface, fonts, keymap, block_cfg, prefix, block_cfg["N_TRIALS"], feedback_idx)

    # End of block: no border.
    task.draw_block_complete_screen_state(
        surface,
        fonts["body"],
        block_cfg["name"],
        block_cfg=block_cfg,
    )
    writer.save(surface, f"{prefix}_block_complete")

    for item_idx, item in enumerate(task.slider_items_for_block(block_cfg["name"], block_cfg), start=1):
        task.draw_slider_question_screen_state(
            surface,
            fonts["title"],
            fonts["body"],
            question=item["question"],
            initial_value=50,
            slider_moved=False,
            button_enabled=False,
            word_styles=task.slider_word_styles(item),
        )
        writer.save(surface, f"{prefix}_postblock_slider_{item_idx:02d}_{item['key']}")

    if task.is_aided_block(block_cfg) and task.POSTBLOCK_TRUST_ON:
        render_likert_items(writer, surface, fonts, f"{prefix}_questionnaire", task.QUESTION_ITEMS,
                            title=task.TRUST_INTRO_TITLE, body=task.TRUST_INTRO_BODY)


def render_likert_items(writer, surface, fonts, prefix, items, title, body):
    task.draw_questionnaire_intro_screen_state(surface, fonts["title"], fonts["body"], title=title, body=body)
    writer.save(surface, f"{prefix}_intro")
    for item_idx, item in enumerate(items, start=1):
        task.draw_likert_question_screen_state(
            surface,
            fonts["body"],
            item,
            slider_moved=False,
            button_enabled=False,
        )
        writer.save(surface, f"{prefix}_item_{item_idx:02d}")


def render_screens(output_dir: Path, width: int, height: int, participant_id: int,
                   all_runs: bool = False) -> list[Path]:
    random.seed(1234)
    initialize_task_metrics(width, height)
    fonts = task.load_ui_fonts()
    surface = pygame.Surface((width, height))
    writer = ScreenshotWriter(output_dir)

    keymap = task.key_mapping_for_participant(participant_id)
    blocks = build_participant_blocks(participant_id)

    task.draw_participant_number_screen_state(
        surface,
        fonts["body"],
        entry="",
        active=True,
        cursor_on=True,
    )
    writer.save(surface, "participant_number")

    render_likert_items(writer, surface, fonts, "propensity", task.PROPENSITY_ITEMS,
                        title=task.PROPENSITY_INTRO_TITLE, body=task.PROPENSITY_INTRO_BODY)

    for feedback_idx, block_cfg in enumerate(blocks):
        render_block(writer, surface, fonts, keymap, block_cfg, feedback_idx, all_runs=all_runs)

    task.draw_final_complete_screen_state(surface, fonts["body"], perf_score=80.0)
    writer.save(surface, "experiment_complete")

    return writer.paths


def main() -> int:
    args = parse_args()
    output_dir = Path(args.output_dir)

    if args.participant < 1:
        print("capture_virus_task_screenshots: error: --participant must be >= 1", file=sys.stderr)
        return 1

    try:
        pygame.font.init()
        width, height = resolve_capture_size(args.resolution)
        prepare_output_dir(output_dir, args.overwrite)
        written = render_screens(output_dir, width, height, args.participant, all_runs=args.all_runs)
    except (RuntimeError, ValueError, pygame.error, OSError) as exc:
        print(f"capture_virus_task_screenshots: error: {exc}", file=sys.stderr)
        if args.resolution.lower() == "current":
            print(
                "Tip: if this session cannot access the display, retry with an "
                f"explicit display size such as --resolution {DEFAULT_RESOLUTION}.",
                file=sys.stderr,
            )
        return 1
    finally:
        pygame.quit()

    print(f"Wrote {len(written)} virus task screenshots to {output_dir}")
    print(f"Participant: {args.participant}")
    print(f"Resolution: {width}x{height}")
    for path in written:
        print(path)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
