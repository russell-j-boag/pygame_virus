"""
Fit each prior participant's psychometric function and build the empirical
QUEST+ prior shipped with the task (python/calibration_prior.json).

Data: unaided virus-task trials (CALIBRATION + MANUAL blocks) from
  - dynamic_reliability (5 s deadline; clean cohort), and
  - virus Semester 1 2026 (main branch; 10 s deadline).
delta = |n_vblack - 1800| / 3600 (the realised dot imbalance). Timeouts count
as errors, as in the task. The first WARMUP_EXCLUDE calibration trials are
dropped, matching the warm-up excluded from the live QUEST+ fit.

Each participant gets a grid posterior on the task grid (diffuse fitting prior).
The empirical prior is the average of participant posteriors, mixed
(1 - DIFFUSE_WEIGHT) : DIFFUSE_WEIGHT with the diffuse prior so that no
parameter combination has zero prior mass.

Usage (from the repository root, r-pygame interpreter):
    python calibration_sim/fit_prior.py
"""

from __future__ import annotations

import argparse
import csv
import sys
from collections import defaultdict
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import questplus_np as q  # noqa: E402

HOME = Path.home()
SOURCES = {
    "dynamic_reliability": {
        "path": HOME / "Documents/pygame_virus_dynamic_reliability/data/clean/data_virus_all.csv",
        "deadline_s": 5.0,
    },
    "semester1_2026": {
        "path": HOME / "Documents/pygame_virus/data/data_virus_all.csv",
        "deadline_s": 10.0,
    },
}
UNAIDED_BLOCKS = {"CALIBRATION", "MANUAL"}
WARMUP_EXCLUDE = 20
DIFFUSE_WEIGHT = 0.20
OUT_DIR = Path(__file__).resolve().parent


def read_trials(source, spec):
    trials = defaultdict(list)
    with open(spec["path"], newline="") as handle:
        for row in csv.DictReader(handle):
            if row["block"] not in UNAIDED_BLOCKS:
                continue
            if row["block"] == "CALIBRATION" and int(row["trial"]) <= WARMUP_EXCLUDE:
                continue
            n_black = int(float(row["n_vblack"]))
            delta = abs(n_black - q.N_DOTS // 2) / float(q.N_DOTS)
            correct = row["correct"].strip().upper() == "TRUE"   # TIMEOUT/NA -> error
            trials[(source, row["participant_id"])].append((delta, correct))
    return trials


def grid_loglik(trials, A, B, L):
    counts = defaultdict(lambda: [0, 0])
    for delta, correct in trials:
        counts[delta][0] += 1
        counts[delta][1] += int(correct)
    loglik = np.zeros(A.shape)
    for delta, (n, k) in counts.items():
        pc = np.clip(q.weibull_pc(delta, A, B, L), 1e-12, 1 - 1e-12)
        loglik += k * np.log(pc) + (n - k) * np.log1p(-pc)
    return loglik


def posterior_from_loglik(loglik, prior):
    logpost = loglik + np.log(prior)
    logpost -= logpost.max()
    post = np.exp(logpost)
    return post / post.sum()


def fit_all(sources=SOURCES):
    alphas, betas, lapses = q.default_param_grids()
    A, B, L = np.meshgrid(alphas, betas, lapses, indexing="ij")
    diffuse = q.diffuse_prior(alphas, betas, lapses)
    fits = []
    for source, spec in sources.items():
        if not spec["path"].exists():
            print(f"[skip] {source}: {spec['path']} not found")
            continue
        for (src, pid), trials in sorted(read_trials(source, spec).items()):
            post = posterior_from_loglik(grid_loglik(trials, A, B, L), diffuse)
            w_a, w_b, w_l = post.sum(axis=(1, 2)), post.sum(axis=(0, 2)), post.sum(axis=(0, 1))
            fits.append({
                "source": src,
                "participant_id": pid,
                "deadline_s": spec["deadline_s"],
                "n_trials": len(trials),
                "accuracy": float(np.mean([c for _, c in trials])),
                "alpha_post_mean": float(np.exp((w_a * np.log(alphas)).sum())),
                "beta_post_mean": float(np.exp((w_b * np.log(betas)).sum())),
                "lapse_post_mean": float((w_l * lapses).sum()),
                "p_ceiling_below_096": float(w_l[(1 - lapses) < q.CEILING_CRITERION].sum()),
                "posterior": post,
            })
    return (alphas, betas, lapses), diffuse, fits


def build_prior(fits, diffuse, diffuse_weight=DIFFUSE_WEIGHT):
    empirical = np.mean([f["posterior"] for f in fits], axis=0)
    prior = (1 - diffuse_weight) * empirical + diffuse_weight * diffuse
    return prior / prior.sum()


def summarise(fits, label):
    a = np.array([f["alpha_post_mean"] for f in fits])
    b = np.array([f["beta_post_mean"] for f in fits])
    lam = np.array([f["lapse_post_mean"] for f in fits])
    pc = np.array([f["p_ceiling_below_096"] for f in fits])
    lines = [
        f"{label}: N={len(fits)}",
        f"  alpha median {np.median(a):.4f} (IQR {np.percentile(a, 25):.4f}-{np.percentile(a, 75):.4f})",
        f"  beta  median {np.median(b):.2f} (IQR {np.percentile(b, 25):.2f}-{np.percentile(b, 75):.2f})",
        f"  lapse median {np.median(lam):.3f} (IQR {np.percentile(lam, 25):.3f}-{np.percentile(lam, 75):.3f})",
        f"  P(ceiling < .96) > .20 for {int((pc > .2).sum())}/{len(fits)} participants;"
        f" posterior-mean lapse > .04 for {int((lam > .04).sum())}/{len(fits)}",
    ]
    return "\n".join(lines)


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--prior-out", default=str(ROOT / "python" / "calibration_prior.json"))
    parser.add_argument("--fits-out", default=str(OUT_DIR / "fitted_participants.npz"))
    args = parser.parse_args()

    (alphas, betas, lapses), diffuse, fits = fit_all()
    if not fits:
        raise SystemExit("No source data found; cannot build the empirical prior.")

    prior = build_prior(fits, diffuse)
    summary = summarise(fits, "All sources")
    for source in sorted({f["source"] for f in fits}):
        summary += "\n" + summarise([f for f in fits if f["source"] == source], source)
    print(summary)

    meta = {
        "built_by": "calibration_sim/fit_prior.py",
        "sources": {s: {"file": str(v["path"]).replace(str(HOME), "~"), "deadline_s": v["deadline_s"],
                        "n_participants": sum(f["source"] == s for f in fits)}
                    for s, v in SOURCES.items()},
        "blocks": sorted(UNAIDED_BLOCKS),
        "calibration_warmup_trials_excluded": WARMUP_EXCLUDE,
        "diffuse_weight": DIFFUSE_WEIGHT,
        "summary": summary,
    }
    q.save_prior(args.prior_out, alphas, betas, lapses, prior, meta)
    print(f"Prior written to {args.prior_out}")

    np.savez_compressed(
        args.fits_out,
        source=np.array([f["source"] for f in fits]),
        participant_id=np.array([f["participant_id"] for f in fits]),
        deadline_s=np.array([f["deadline_s"] for f in fits]),
        n_trials=np.array([f["n_trials"] for f in fits]),
        accuracy=np.array([f["accuracy"] for f in fits]),
        alpha=np.array([f["alpha_post_mean"] for f in fits]),
        beta=np.array([f["beta_post_mean"] for f in fits]),
        lapse=np.array([f["lapse_post_mean"] for f in fits]),
        p_ceiling_below_096=np.array([f["p_ceiling_below_096"] for f in fits]),
        posteriors=np.array([f["posterior"] for f in fits]),
    )
    print(f"Participant fits written to {args.fits_out}")
    (OUT_DIR / "prior_summary.txt").write_text(summary + "\n")


if __name__ == "__main__":
    main()
