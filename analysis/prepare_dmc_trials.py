#!/usr/bin/env python3
"""DMC2 trial snapshot for the complementarity task (Exp 2), following the
conventions of the DMC preparers in aid_reliance_2026_awrl_lba
(scripts/prepare_time_pressure.py, scripts/prepare_data.py).

  python analysis/prepare_dmc_trials.py --input data --output analysis_outputs/dmc [--include-pilot]

Reads <input>/data_complementarity_all.csv (collate_data.R) and writes
<output>/trials.csv, participants.csv, observation_audit.csv and manifest.json
(sha256 of the inputs, this script and every output file). Never modifies the
collated data. An existing <output> is accepted only if its manifest has the same
input identity and all file hashes still match.

Coding (as the DMC preparers):
* Modelled trials: MANUAL, SHARED, INDEPENDENT and COMPLEMENTARY (CALIBRATION excluded),
  `trials` contiguous 1..N per participant in session order (global_trial).
* subjects s%03d; S, R in BLACK/WHITE (R empty on timeout); Aid = aid label in aided blocks, NONE in MANUAL.
* rt in seconds, Inf on timeout (right-censored); raw_rt = the recorded rt_s text.
* observe = timeout OR rt >= 0.2 (exactly 0.2 kept); mask_reason nonpositive_rt / anticipatory_rt.
* strength = |n_vblack - n_vwhite| / 3600 (delta = |prop BLACK - .5| also given); time = (t-1)/(N-1); learn = NA.
* Study factors: condition, difficulty, run_idx (1-8 within a block), border_colour, start_difficulty,
  aid_reliability (the condition's aid accuracy at the trial's difficulty), task_block (session position
  1-4 of the condition) / block_trial.
"""
import argparse
import csv
import hashlib
import json
import math
import os
from collections import Counter, defaultdict
from pathlib import Path
import tempfile

STUDY = "complementarity_semester1_2027"
RT_MIN_S = 0.2
DEADLINE_S = 5.0
N_DOTS = 3600
MODELLED_BLOCKS = ["MANUAL", "SHARED", "INDEPENDENT", "COMPLEMENTARY"]
N_RUNS = 8                                    # alternating hard/easy runs per block
RUN_TRIALS = {"full": 50, "pilot": 10}
AID_ACCURACY = {"shared": (.65, .95), "independent": (.80, .80), "complementary": (.95, .65)}   # hard, easy
RESPONSES = ("BLACK", "WHITE")


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def read(path):
    with Path(path).open(newline="") as f:
        return list(csv.DictReader(f))


def write(path, rows, fields=None):
    with Path(path).open("w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=fields or list(rows[0]))
        w.writeheader()
        w.writerows(rows)


def na(x):
    return x in ("", "NA", None)


def run_trials(pilot):
    return RUN_TRIALS["pilot" if pilot else "full"]


def participant_rows(rr, subjects):
    """Code one participant's modelled trials, asserting every invariant of the task log."""
    pilot = {r["pilot"] for r in rr}
    assert len(pilot) == 1, f"{subjects}: mixed pilot/full rows"
    pilot = pilot.pop() == "1"
    n_run = run_trials(pilot)
    n_block = N_RUNS * n_run
    n_total = len(MODELLED_BLOCKS) * n_block
    rr = sorted(rr, key=lambda r: int(r["global_trial"]))
    assert len(rr) == n_total, f"{subjects}: {len(rr)} modelled trials, expected {n_total}"
    g = [int(r["global_trial"]) for r in rr]
    assert g == list(range(g[0], g[0] + n_total)), f"{subjects}: gap/duplicate in global_trial"
    blocks = []
    for r in rr:
        if not blocks or blocks[-1] != r["block"]:
            blocks.append(r["block"])
    order = {r["block_order"] for r in rr}
    assert len(order) == 1 and blocks == order.pop().split("|") and sorted(blocks) == sorted(MODELLED_BLOCKS), \
        f"{subjects}: block order {blocks}"
    # A resumed launch reloads the saved calibration (calibration_source "file"); the levels must not change.
    levels = {(r["delta_hard"], r["delta_easy"], r["easy_capped"]) for r in rr}
    assert len(levels) == 1, f"{subjects}: calibrated levels change within the session"

    rows = []
    for t, r in enumerate(rr, 1):
        block = r["block"]
        task_block = blocks.index(block) + 1
        bt = int(r["trial"])
        aided = r["block_type"] == "AIDED"
        condition = r["condition"]
        assert condition == block.lower() and aided == (condition in AID_ACCURACY)
        assert 1 <= bt <= n_block and int(r["run_idx"]) == (bt - 1) // n_run + 1
        S, R = r["stimulus"], r["response"]
        assert S in RESPONSES
        timeout = R == "TIMEOUT"
        deadline = float(r["trial_deadline_s"])
        assert deadline == DEADLINE_S
        rt = float(r["rt_s"]) if not na(r["rt_s"]) else math.nan
        if timeout:
            assert na(r["rt_s"]) and r["feedback"] == "TOO SLOW" and r["correct"] == "FALSE"
        else:
            assert R in RESPONSES and math.isfinite(rt) and 0 <= rt < deadline
            assert r["feedback"] == ("CORRECT" if R == S else "INCORRECT")
            assert r["correct"] == ("TRUE" if R == S else "FALSE")
            onset, ts = float(r["stimulus_onset_s"]), float(r["response_timestamp_s"])
            assert abs(rt - (ts - onset)) < 1e-9
        Aid = r["aid_label"] if aided else "NONE"
        if aided:
            assert Aid in RESPONSES and r["aid_correct"] == ("TRUE" if Aid == S else "FALSE")
        else:
            assert na(r["aid_label"]) and na(r["aid_correct"])
        difficulty = r["difficulty"]
        assert difficulty in ("hard", "easy") and r["border_colour"] in ("skyblue", "vermillion")
        n_black, n_white = int(r["n_vblack"]), int(r["n_vwhite"])
        assert n_black + n_white == N_DOTS
        prop = n_black / (n_black + n_white)
        assert (prop > .5) == (S == "BLACK")
        delta = abs(prop - .5)
        assert abs(delta - float(r["delta_used"])) < 1e-9
        observe = timeout or rt >= RT_MIN_S
        aid_rel = (float(r["aid_acc_hard_setting"]) if difficulty == "hard" else float(r["aid_acc_easy_setting"])) \
            if aided else "NA"
        rows.append(dict(
            subjects=subjects, participant_id=int(r["participant_id"]), run_timestamp=r["run_timestamp"],
            trials=t, global_trial=int(r["global_trial"]), task_block=task_block, block=block, block_trial=bt,
            block_type=r["block_type"], condition=condition, run_idx=int(r["run_idx"]),
            border_colour=r["border_colour"], start_difficulty=r["start_difficulty"], aid_reliability=aid_rel,
            difficulty=difficulty, difficulty_x=.5 if difficulty == "hard" else -.5,
            population="ALL", S=S, Aid=Aid, R="" if timeout else R,
            rt="Inf" if timeout else rt, raw_rt=r["rt_s"], deadline=deadline, timeout=int(timeout),
            observe=int(observe), mask_reason="" if observe else "nonpositive_rt" if rt <= 0 else "anticipatory_rt",
            strength=abs(n_black - n_white) / N_DOTS, delta=delta, time=(t - 1) / (n_total - 1), learn="NA",
            feedback_available=int(not timeout), objective_aid_correct=int(Aid == S) if aided else "NA",
            agreement=int(Aid == R) if aided and not timeout else "NA",
            personal_error=int(not timeout and R != S), aid_error=0,
            counterbalance_row=int(r["counterbalance_row"]), keymap_flip=r["keymap_flip"],
            delta_hard=float(r["delta_hard"]), delta_easy=float(r["delta_easy"]), easy_capped=int(r["easy_capped"]),
            calibration_source=r["calibration_source"], display_sync=r["display_sync"],
        ))
    # Design cells, as the task promises them.
    for block in MODELLED_BLOCKS:
        b = [x for x in rows if x["block"] == block]
        assert [x["block_trial"] for x in b] == list(range(1, n_block + 1)), f"{subjects} {block} trial order"
        runs = [b[i:i + n_run] for i in range(0, n_block, n_run)]
        levels = [{x["difficulty"] for x in run} for run in runs]
        assert all(len(v) == 1 for v in levels) and all(a != z for a, z in zip(levels, levels[1:])), \
            f"{subjects} {block}: runs do not alternate hard and easy"
        assert levels[0] == {b[0]["start_difficulty"]}, f"{subjects} {block}: start difficulty"
        for d, accuracy in zip(("hard", "easy"), AID_ACCURACY.get(block.lower(), (None, None))):
            cell = [x for x in b if x["difficulty"] == d]
            assert len(cell) == n_block // 2, f"{subjects} {block} {d}"
            if accuracy is not None:
                assert sum(x["objective_aid_correct"] for x in cell) == round(accuracy * len(cell)), \
                    f"{subjects} {block} {d}: aid accuracy"
    colours = {(x["difficulty"], x["border_colour"]) for x in rows}
    assert len(colours) == 2 and len({c for _, c in colours}) == 2, f"{subjects}: border colours {colours}"
    return rows, pilot


def prepare(input_dir, output, include_pilot=False):
    input_dir = Path(input_dir)
    source = input_dir / "data_complementarity_all.csv"
    displays = input_dir / "data_complementarity_display_checks.csv"
    files = {"trials": source, "display_checks": displays}
    for p in files.values():
        assert p.exists(), f"missing {p}"
    identity = {k: sha(v) for k, v in files.items()}
    identity["preprocessor"] = sha(__file__)
    identity["include_pilot"] = include_pilot
    sid = hashlib.sha256(json.dumps(identity, sort_keys=True).encode()).hexdigest()[:20]
    output = Path(output)
    if (output / "manifest.json").exists():
        old = json.loads((output / "manifest.json").read_text())
        assert old["identity"] == identity, f"{output} holds a different snapshot; choose a new --output"
        assert all(sha(output / f) == h for f, h in old["files"].items()), f"{output} files changed"
        return output, old

    groups = defaultdict(list)
    skipped_pilot = set()
    for r in read(source):
        if r["block_type"] == "CALIBRATION":
            continue
        assert r["block_type"] in ("MANUAL", "AIDED"), r["block_type"]
        if r["pilot"] == "1" and not include_pilot:
            skipped_pilot.add(r["participant_id"])
            continue
        groups[int(r["participant_id"])].append(r)
    if skipped_pilot:
        print(f"Skipping pilot participants {sorted(skipped_pilot)}; pass --include-pilot to keep them")
    assert groups, "no participants to prepare"

    rows, ledger, hashes = [], [], {}
    pilots = set()
    for pid, rr in sorted(groups.items()):
        subjects = f"s{pid:03d}"
        own, pilot = participant_rows(rr, subjects)
        pilots.add(pilot)
        rows.extend(own)
        hashes[subjects] = hashlib.sha256(json.dumps(own, sort_keys=True, default=str).encode()).hexdigest()
        launches = sorted({r["run_timestamp"] for r in rr})
        ledger.append(dict(subjects=subjects, participant_id=pid, run_timestamps=";".join(launches),
                           n_launches=len(launches), included=True, n_trials=len(own), pilot=int(pilot),
                           counterbalance_row=own[0]["counterbalance_row"], block_order=rr[0]["block_order"],
                           delta_hard=own[0]["delta_hard"], delta_easy=own[0]["delta_easy"],
                           easy_capped=own[0]["easy_capped"],
                           calibration_source=";".join(sorted({r["calibration_source"] for r in rr})),
                           reason=""))
    assert len(pilots) == 1, "pilot and full sessions mixed"
    n_expected = len(MODELLED_BLOCKS) * N_RUNS * run_trials(pilots.pop())
    assert len(rows) == n_expected * len(ledger)
    for s in {r["subjects"] for r in rows}:
        assert [r["trials"] for r in rows if r["subjects"] == s] == list(range(1, n_expected + 1))
    assert all(sha(files[k]) == identity[k] for k in files)

    manifest = dict(
        schema_version=1, snapshot_id=sid, study=STUDY, identity=identity,
        source_files={k: str(v.resolve()) for k, v in files.items()},
        participants=len(ledger), trials=len(rows), trials_per_participant=n_expected,
        timeouts=sum(r["timeout"] for r in rows), masked_observations=sum(not r["observe"] for r in rows),
        masked_nonpositive=sum(r["mask_reason"] == "nonpositive_rt" for r in rows),
        masked_positive_anticipatory=sum(r["mask_reason"] == "anticipatory_rt" for r in rows),
        display_sync=dict(Counter(r["display_sync"] for r in rows)),
        observation_policy=dict(rt_min_s=RT_MIN_S, threshold_inclusive=True, deadline=DEADLINE_S,
                                timeout="right_censored", anticipatory="mask_likelihood_retain_position",
                                advice_learning="absent", strength="abs(n_vblack - n_vwhite) / 3600"),
        modelled_blocks=MODELLED_BLOCKS, participant_hashes=hashes,
    )
    output.parent.mkdir(parents=True, exist_ok=True)
    if output.exists() and any(output.iterdir()):
        raise SystemExit(f"{output} exists and is not a snapshot of these inputs; choose a new --output")
    with tempfile.TemporaryDirectory(dir=output.parent, prefix=".dmc-") as tmp:
        stage = Path(tmp) / "snapshot"
        stage.mkdir()
        write(stage / "trials.csv", rows)
        write(stage / "participants.csv", ledger)
        write(stage / "observation_audit.csv", [r for r in rows if r["timeout"] or not r["observe"]], list(rows[0]))
        manifest["files"] = {f.name: sha(f) for f in sorted(stage.iterdir())}
        (stage / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
        if output.exists():
            output.rmdir()
        os.rename(stage, output)
    return output, manifest


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--input", type=Path, default=Path("data"), help="collate_data.R output folder (default data)")
    ap.add_argument("--output", type=Path, default=Path("analysis_outputs/dmc"))
    ap.add_argument("--include-pilot", action="store_true", help="Keep pilot sessions (pilot == 1).")
    a = ap.parse_args(argv)
    dest, m = prepare(a.input, a.output, include_pilot=a.include_pilot)
    print(f"{dest}: {m['participants']} participants, {m['trials']} trials, {m['timeouts']} timeouts, "
          f"{m['masked_observations']} masked (< {RT_MIN_S} s)")
    print("PASS")


if __name__ == "__main__":
    main()
