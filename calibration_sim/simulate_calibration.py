"""
Compare calibration procedures for the complementarity task by simulation.

Simulated observers are the fitted psychometric functions of real prior
participants (calibration_sim/fitted_participants.npz, from fit_prior.py).
Two-fold cross-validation: the empirical prior is rebuilt from one half of the
participants and the other half are simulated, so the prior never contains the
observer being calibrated.

Each run has WARMUP easy trials (excluded from the fit) and then up to
max(N_CHECKPOINTS) calibration trials. Observers learn: their threshold starts
up to LEARNING_MAX_BOOST x higher and decays to its fitted value with time
constant LEARNING_TAU trials. Accuracy at the selected levels is scored with
the fitted (post-learning) function, as the experimental runs follow calibration.

Procedures:
  qp_entropy_empirical   QUEST+ min expected entropy, empirical prior, n_best=3
  qp_targetvar_empirical QUEST+ min expected posterior variance of log delta65/95
  qp_entropy_diffuse     QUEST+ min expected entropy, diffuse prior
  staircases_65_95       two interleaved weighted up/down staircases (existing rule)

Easy-level cap rules for QUEST+ (P = posterior probability that ceiling < .96):
  p20   cap if P > .20 or predictive accuracy at the cap < .95   (plan default)
  p50   cap if P > .50 or ...
  pred  cap only if predictive accuracy at the cap < .95

Usage (repository root, r-pygame interpreter):
    python calibration_sim/simulate_calibration.py [--reps 2] [--workers 12]
"""

from __future__ import annotations

import argparse
import os
import sys
import time
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import questplus_np as q  # noqa: E402

FITS = Path(__file__).resolve().parent / "fitted_participants.npz"
WARMUP = 20
WARMUP_DELTAS = np.round(np.linspace(0.20, 0.08, WARMUP) * q.N_DOTS) / q.N_DOTS
N_CHECKPOINTS = (300, 380, 400, 500)
LEARNING_MAX_BOOST = 0.6
LEARNING_TAU = 60.0
HARD, EASY = 0.65, 0.95
CAP = q.DELTA_EASY_CAP
CAP_RULES = {"p20": 0.20, "p50": 0.50, "pred": 1.01}
DIFFUSE_WEIGHT = 0.20

# Existing staircase rule (virus_task.py time_pressure/main branches).
DELTA_INIT, DELTA_SD = 0.20, 0.01
DELTA_MIN, DELTA_MAX = 1 / q.N_DOTS, 0.25
STEP_START, STEP_MIN, BURNIN = 0.01, 0.001, 50
SUMMARY_LAST_N = 120


def true_pc(delta, obs, t=None):
    alpha = obs["alpha"]
    if t is not None:
        alpha = alpha * (1 + obs["boost"] * np.exp(-t / LEARNING_TAU))
    return q.weibull_pc(delta, alpha, obs["beta"], obs["lapse"])


def run_qp(obs, prior, selection, rng):
    qp = q.QuestPlus(prior=prior, selection=selection, n_best=3, rng=np.random.default_rng(rng.integers(1 << 31)))
    t = 0
    for d in WARMUP_DELTAS:          # warm-up: observer learns, fit ignores
        rng.random() < true_pc(d, obs, t)
        t += 1
    results = {}
    for n in range(1, max(N_CHECKPOINTS) + 1):
        d = qp.next_stim()
        qp.update(d, rng.random() < true_pc(d, obs, t))
        t += 1
        if n in N_CHECKPOINTS:
            for rule, thr in CAP_RULES.items():
                results[(n, rule)] = qp.target_deltas(HARD, EASY, cap=CAP, p_unreachable_threshold=thr)
    return results


def burnin_step(t):
    if t >= BURNIN:
        return STEP_MIN
    return STEP_START + (max(1, t) - 1) / (BURNIN - 1) * (STEP_MIN - STEP_START)


def run_staircases(obs, rng):
    states = {lab: {"mean": DELTA_INIT, "n": 0, "realised": []} for lab in ("hard", "easy")}
    targets = {"hard": HARD, "easy": EASY}
    t = 0
    for d in WARMUP_DELTAS:
        rng.random() < true_pc(d, obs, t)
        t += 1
    n_total = max(N_CHECKPOINTS)
    labels = np.array(["hard", "easy"] * (n_total // 2))
    rng.shuffle(labels)
    results = {}
    for n, lab in enumerate(labels, start=1):
        st = states[lab]
        d = float(np.clip(rng.normal(st["mean"], DELTA_SD), DELTA_MIN, DELTA_MAX))
        d = max(1, round(d * q.N_DOTS)) / q.N_DOTS
        st["realised"].append(d)
        st["n"] += 1
        correct = rng.random() < true_pc(d, obs, t)
        t += 1
        step = burnin_step(st["n"])
        p = targets[lab]
        st["mean"] = max(DELTA_MIN, st["mean"] - step) if correct else min(DELTA_MAX, st["mean"] + step * p / (1 - p))
        if n in N_CHECKPOINTS:
            out = {}
            for l2, s2 in states.items():
                post = s2["realised"][BURNIN:]
                use = post[-SUMMARY_LAST_N:] if post else s2["realised"]
                out[l2] = float(np.mean(use))
            results[(n, "stair")] = {"delta_hard": out["hard"], "delta_easy": min(out["easy"], DELTA_MAX),
                                     "easy_capped": 0}
    return results


def simulate_observer(job):
    obs, priors, seed = job
    rng = np.random.default_rng(seed)
    rows = []
    method_runs = {
        "qp_entropy_empirical": lambda: run_qp(obs, priors["empirical"], "min_entropy", rng),
        "qp_targetvar_empirical": lambda: run_qp(obs, priors["empirical"], "target_variance", rng),
        "qp_entropy_diffuse": lambda: run_qp(obs, priors["diffuse"], "min_entropy", rng),
        "staircases_65_95": lambda: run_staircases(obs, rng),
    }
    achievable_easy = min(EASY, float(true_pc(CAP, obs)))
    for method, fn in method_runs.items():
        for (n, rule), res in fn().items():
            acc_h = float(true_pc(res["delta_hard"], obs))
            acc_e = float(true_pc(res["delta_easy"], obs))
            rows.append({
                "method": method, "n": n, "rule": rule, "pid": obs["pid"],
                "err_hard": acc_h - HARD, "err_easy": acc_e - EASY,
                "err_easy_vs_achievable": acc_e - achievable_easy,
                "capped": int(res["easy_capped"]), "true_needs_cap": int(achievable_easy < EASY),
                "acc_gap": acc_e - acc_h,
            })
    return rows


def summarise(rows):
    keys = sorted({(r["method"], r["rule"], r["n"]) for r in rows})
    lines = []
    header = ("| procedure | cap rule | N | hard median abs err | hard within 3 pts | easy median abs err | "
              "easy within 3 pts | easy within 3 pts of achievable | capped | needs cap (truth) |")
    lines.append(header)
    lines.append("|" + "---|" * 10)
    for method, rule, n in keys:
        sub = [r for r in rows if (r["method"], r["rule"], r["n"]) == (method, rule, n)]
        eh = np.abs([r["err_hard"] for r in sub])
        ee = np.abs([r["err_easy"] for r in sub])
        ea = np.abs([r["err_easy_vs_achievable"] for r in sub])
        lines.append(
            f"| {method} | {rule} | {n} | {np.median(eh)*100:.1f} | {np.mean(eh < .03)*100:.0f}% | "
            f"{np.median(ee)*100:.1f} | {np.mean(ee < .03)*100:.0f}% | {np.mean(ea < .03)*100:.0f}% | "
            f"{np.mean([r['capped'] for r in sub])*100:.0f}% | {np.mean([r['true_needs_cap'] for r in sub])*100:.0f}% |"
        )
    return "\n".join(lines)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--reps", type=int, default=2, help="replicate runs per observer")
    parser.add_argument("--workers", type=int, default=max(1, (os.cpu_count() or 2) - 2))
    parser.add_argument("--seed", type=int, default=20261210)
    parser.add_argument("--out", default=str(Path(__file__).resolve().parent / "simulation_results.csv"))
    parser.add_argument("--max-observers", type=int, default=None)
    args = parser.parse_args()

    f = np.load(FITS)
    n_obs = len(f["alpha"])
    rng = np.random.default_rng(args.seed)
    order = rng.permutation(n_obs)
    folds = [order[: n_obs // 2], order[n_obs // 2:]]
    alphas, betas, lapses = q.default_param_grids()
    diffuse = q.diffuse_prior(alphas, betas, lapses)

    jobs = []
    for k in range(2):
        train, test = folds[1 - k], folds[k]
        empirical = f["posteriors"][train].mean(axis=0)
        empirical = (1 - DIFFUSE_WEIGHT) * empirical + DIFFUSE_WEIGHT * diffuse
        priors = {"empirical": empirical / empirical.sum(), "diffuse": diffuse}
        for i in test:
            for rep in range(args.reps):
                obs = {"pid": f"{f['source'][i]}:{f['participant_id'][i]}", "alpha": float(f["alpha"][i]),
                       "beta": float(f["beta"][i]), "lapse": float(f["lapse"][i]),
                       "boost": float(rng.uniform(0, LEARNING_MAX_BOOST))}
                jobs.append((obs, priors, int(rng.integers(1 << 31))))
    if args.max_observers:
        jobs = jobs[: args.max_observers]

    t0 = time.time()
    rows = []
    with ProcessPoolExecutor(max_workers=args.workers) as ex:
        for i, res in enumerate(ex.map(simulate_observer, jobs, chunksize=2), start=1):
            rows.extend(res)
            if i % 25 == 0:
                print(f"{i}/{len(jobs)} runs ({time.time() - t0:.0f}s)", flush=True)

    import csv
    with open(args.out, "w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)
    table = summarise(rows)
    print(table)
    (Path(args.out).with_suffix(".md")).write_text(
        f"Simulated runs: {len(jobs)} ({n_obs} observers x {args.reps} reps, 2-fold CV prior)\n\n{table}\n")
    print(f"Done in {time.time() - t0:.0f}s; rows -> {args.out}")


if __name__ == "__main__":
    main()
