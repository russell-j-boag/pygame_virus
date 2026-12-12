#!/usr/bin/env python3
"""Export the virus eye-tracking design (from python/virus_task.py) for the R validators.

Writes analysis/counterbalance_table.csv and analysis/design_constants.json.
tests/test_validation_pipeline.py fails if these files are stale, so re-run
this script after changing the design constants in python/virus_task.py.
"""
import csv
import io
import json
import os
from pathlib import Path
import sys

os.environ.setdefault("SDL_VIDEODRIVER", "dummy")
os.environ.setdefault("PYGAME_HIDE_SUPPORT_PROMPT", "1")
ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import virus_task as task  # noqa: E402

TABLE_PATH = ROOT / "analysis" / "counterbalance_table.csv"
CONSTANTS_PATH = ROOT / "analysis" / "design_constants.json"
TABLE_FIELDS = ["counterbalance_row", "condition_order_idx", "key_flip", "block_order", "key_black", "key_white"]


def counterbalance_csv() -> str:
    buf = io.StringIO()
    w = csv.DictWriter(buf, fieldnames=TABLE_FIELDS, lineterminator="\n")
    w.writeheader()
    for row in task.COUNTERBALANCE_TABLE:
        km = task.key_mapping_for_participant(row["counterbalance_row"])   # participant p uses row p (p <= 12)
        w.writerow(dict(
            counterbalance_row=row["counterbalance_row"],
            condition_order_idx=row["condition_order_idx"],
            key_flip=int(bool(row["key_flip"])),
            block_order="|".join(task.CONDITION_ORDERS[row["condition_order_idx"] - 1]),
            key_black=km["key_black_name"], key_white=km["key_white_name"],
        ))
    return buf.getvalue()


def design_constants() -> dict:
    blocks = {str(b["name"]).upper(): task.copy_block_config(b) for b in task.BLOCKS}
    n_parts = {name: int(blocks[name]["N_PARTS"]) for name in task.SESSION_BLOCK_NAMES}
    part_n = {"full": {name: int(blocks[name]["N_TRIALS"]) for name in task.SESSION_BLOCK_NAMES},
              "pilot": {"CALIBRATION": task.PILOT_CALIBRATION_N_TRIALS,
                        **{n: task.PILOT_PART_N_TRIALS for n in task.MAIN_BLOCK_NAMES}}}
    return dict(
        source="python/virus_task.py",
        cycle_n=task.COUNTERBALANCE_CYCLE_N,
        calibration_block="CALIBRATION",
        manual_block="MANUAL",
        main_blocks=list(task.MAIN_BLOCK_NAMES),
        session_blocks=list(task.SESSION_BLOCK_NAMES),
        eye_tracked_blocks=list(task.EYE_TRACKED_BLOCKS),
        # Each condition runs as n_parts consecutive parts of part_n_trials (CALIBRATION: one part);
        # n_trials are the block (condition) totals.
        n_parts=n_parts,
        part_n_trials=part_n,
        n_trials={size: {name: n_parts[name] * part_n[size][name] for name in task.SESSION_BLOCK_NAMES}
                  for size in ("full", "pilot")},
        staircase={"full": {"burnin_trials": task.BURNIN_TRIALS, "summary_last_n": task.CALIB_SUMMARY_LAST_N},
                   "pilot": {"burnin_trials": task.PILOT_BURNIN_TRIALS,
                             "summary_last_n": task.PILOT_CALIB_SUMMARY_LAST_N},
                   "delta_init": task.DELTA_INIT, "delta_min": task.DELTA_MIN, "delta_max": task.DELTA_MAX,
                   "delta_step_down": task.DELTA_STEP_DOWN, "delta_step_down_min": task.DELTA_STEP_DOWN_MIN,
                   "target_acc": blocks["CALIBRATION"]["TARGET_ACC"]},
        slider_keys_by_block={name: sorted(i["key"] for i in (task.SLIDER_ITEMS_AUTOMATION
                                                              if task.AID_ACCURACY_BY_BLOCK.get(name)
                                                              else task.SLIDER_ITEMS_MANUAL))
                              for name in task.SESSION_BLOCK_NAMES},
        questionnaire={"blocks": [n for n, acc in task.AID_ACCURACY_BY_BLOCK.items() if acc is not None],
                       "n_items": len(task.QUESTION_ITEMS), "scale_min": task.QUESTION_SCALE_MIN,
                       "scale_max": task.QUESTION_SCALE_MAX},
        aid_accuracy_by_block={name: acc for name, acc in task.AID_ACCURACY_BY_BLOCK.items() if acc is not None},
        masked_banner_blocks=[name for name, b in blocks.items() if b.get("SHOW_AID_MASKED")],
        aid_transparency="none",
        aid_onset_ms=task.AID_ONSET_MS,
        deadline_s=task.TRIAL_DEADLINE_MS / 1000.0,
        n_dots=task.N_DOTS,
        responses=["BLACK", "WHITE"],
        aoi_names=list(task.AOI_NAMES),
        aoi_shapes=dict(task.AOI_SHAPES),
        aoi_pad_deg=task.AOI_PAD_DEG,
        aoi_min_separation_px=task.AOI_MIN_SEPARATION_PX,
        eyetracker_modes=list(task.ET_MODES),
        edf_transfer_ok={"eyelink": "ok", "simulated": "simulated_asc", "dummy": "dummy_no_file"},
    )


def constants_json() -> str:
    return json.dumps(design_constants(), indent=2, sort_keys=True) + "\n"


def main():
    TABLE_PATH.write_text(counterbalance_csv())
    CONSTANTS_PATH.write_text(constants_json())
    print(TABLE_PATH)
    print(CONSTANTS_PATH)


if __name__ == "__main__":
    main()
