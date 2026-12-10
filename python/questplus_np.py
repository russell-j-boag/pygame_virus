"""
QUEST+ (Watson, 2017, J Vision 17(3):10) for the virus task, in plain numpy.

Model (two balanced categories, so chance = 0.5):

    P(correct | delta) = guess + (1 - guess - lapse) * (1 - exp(-(delta / alpha) ** beta))

where ``delta`` = |proportion BLACK - 0.5| (0 = impossible, 0.5 = all one colour).
Threshold ``alpha``, slope ``beta`` and lapse rate ``lapse`` are all free: the
95% point depends mostly on the lapse rate, so it must not be fixed.

The posterior lives on a discrete (alpha, beta, lapse) grid. Each trial is
placed at the stimulus that minimises the expected posterior entropy (QUEST+
default), choosing at random among the ``n_best`` lowest-scoring stimuli to
reduce sequential dependence. A target-focused utility (expected posterior
variance of log delta at the target accuracies) is available for comparison.

Calibration output is read off the posterior-predictive psychometric function:
the selected delta is the one whose posterior-expected accuracy equals the
target. This integrates parameter uncertainty and handles grid points whose
ceiling (1 - lapse) lies below the target without arbitrary substitution.

This module depends only on numpy so that the shared r-pygame environment does
not need scipy/xarray (the dependencies of the `questplus` package).
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np

GUESS = 0.5
N_DOTS = 3600

# Stimulus domain: deltas realisable with 3600 dots (multiples of 1/3600), log-spaced
# from 1/3600 (1 dot of imbalance) to 0.25 (a 75/25 split).
STIM_MIN_DOTS = 1
STIM_MAX_DOTS = 900
STIM_N_LOG_STEPS = 40

ALPHA_RANGE = (0.004, 0.20)
ALPHA_N = 30
BETA_RANGE = (0.6, 8.0)
BETA_N = 15
LAPSE_VALUES = tuple(round(x, 3) for x in np.linspace(0.0, 0.10, 11))

# Easy-level safety rule (see target_deltas).
DELTA_EASY_CAP = 0.15
CEILING_CRITERION = 0.96
P_UNREACHABLE_THRESHOLD = 0.50   # chosen by calibration_sim (p20 over-capped)

# Fine grid used to invert the posterior-predictive function.
_FINE_N = 800


def default_stim_domain():
    dots = np.unique(np.round(np.geomspace(STIM_MIN_DOTS, STIM_MAX_DOTS, STIM_N_LOG_STEPS)).astype(int))
    return dots / float(N_DOTS)


def default_param_grids():
    alphas = np.geomspace(*ALPHA_RANGE, ALPHA_N)
    betas = np.geomspace(*BETA_RANGE, BETA_N)
    lapses = np.asarray(LAPSE_VALUES, dtype=float)
    return alphas, betas, lapses


def weibull_pc(delta, alpha, beta, lapse, guess=GUESS):
    delta = np.asarray(delta, dtype=float)
    return guess + (1.0 - guess - lapse) * (1.0 - np.exp(-np.power(delta / alpha, beta)))


def weibull_inverse(pc, alpha, beta, lapse, guess=GUESS):
    """Delta giving accuracy ``pc``; +inf where pc >= ceiling (1 - lapse)."""
    alpha, beta, lapse = np.broadcast_arrays(np.asarray(alpha, float), np.asarray(beta, float),
                                             np.asarray(lapse, float))
    frac = (pc - guess) / (1.0 - guess - lapse)
    out = np.full(alpha.shape, np.inf)
    ok = frac < 1.0
    out[ok] = alpha[ok] * np.power(-np.log1p(-frac[ok]), 1.0 / beta[ok])
    return out


def diffuse_prior(alphas, betas, lapses):
    """Uniform over the log-spaced alpha/beta grids; lapse mildly favours small values."""
    lapse_w = np.exp(-np.asarray(lapses) / 0.04)
    prior = np.ones((len(alphas), len(betas), len(lapses))) * lapse_w[None, None, :]
    return prior / prior.sum()


def _entropy(p, axis):
    with np.errstate(divide="ignore", invalid="ignore"):
        logs = np.where(p > 0, np.log(p), 0.0)
    return -(p * logs).sum(axis=axis)


class QuestPlus:
    """Grid-based QUEST+ for one psychometric function."""

    def __init__(self, stim_domain=None, alphas=None, betas=None, lapses=None, prior=None,
                 guess=GUESS, selection="min_entropy", n_best=3, targets=(0.65, 0.95),
                 rng=None):
        default_alphas, default_betas, default_lapses = default_param_grids()
        self.stim = np.asarray(default_stim_domain() if stim_domain is None else stim_domain, dtype=float)
        self.alphas = np.asarray(default_alphas if alphas is None else alphas, dtype=float)
        self.betas = np.asarray(default_betas if betas is None else betas, dtype=float)
        self.lapses = np.asarray(default_lapses if lapses is None else lapses, dtype=float)
        if selection not in ("min_entropy", "target_variance"):
            raise ValueError(f"Unknown selection method {selection!r}")
        self.selection = selection
        self.n_best = max(1, int(n_best))
        self.targets = tuple(float(t) for t in targets)
        self.guess = float(guess)
        self.rng = rng if rng is not None else np.random.default_rng()

        A, B, L = np.meshgrid(self.alphas, self.betas, self.lapses, indexing="ij")
        self._A, self._B, self._L = A, B, L
        # pc[s, a, b, l] = P(correct | stim s, params)
        self.pc = weibull_pc(self.stim[:, None, None, None], A[None], B[None], L[None], guess=self.guess)

        if prior is None:
            prior = diffuse_prior(self.alphas, self.betas, self.lapses)
        prior = np.asarray(prior, dtype=float)
        if prior.shape != A.shape:
            raise ValueError(f"Prior shape {prior.shape} does not match grid {A.shape}")
        if not np.all(np.isfinite(prior)) or prior.min() < 0 or prior.sum() <= 0:
            raise ValueError("Prior must be finite, non-negative and not all zero")
        self.prior = prior / prior.sum()
        self.posterior = self.prior.copy()
        self.n_updates = 0

        # log target deltas per grid point, unreachable points set to log(stim max)
        self._log_targets = []
        for t in self.targets:
            x = weibull_inverse(t, A, B, L, guess=self.guess)
            x = np.where(np.isfinite(x), np.minimum(x, self.stim.max()), self.stim.max())
            self._log_targets.append(np.log(x))

    # ---------------- updating ----------------
    def stim_index(self, delta):
        idx = int(np.argmin(np.abs(self.stim - float(delta))))
        if not math.isclose(self.stim[idx], float(delta), rel_tol=1e-9, abs_tol=1e-12):
            raise ValueError(f"delta {delta} is not in the stimulus domain")
        return idx

    def update(self, delta, correct):
        like = self.pc[self.stim_index(delta)]
        if not correct:
            like = 1.0 - like
        post = self.posterior * like
        total = post.sum()
        if not np.isfinite(total) or total <= 0:
            raise FloatingPointError("Posterior collapsed to zero")
        self.posterior = post / total
        self.n_updates += 1

    # ---------------- stimulus selection ----------------
    def _outcome_posteriors(self):
        joint_c = self.posterior[None] * self.pc          # (S, A, B, L)
        p_c = joint_c.sum(axis=(1, 2, 3))                 # (S,)
        joint_i = self.posterior[None] - joint_c
        p_i = 1.0 - p_c
        post_c = joint_c / np.maximum(p_c, 1e-300)[:, None, None, None]
        post_i = joint_i / np.maximum(p_i, 1e-300)[:, None, None, None]
        return p_c, p_i, post_c, post_i

    def expected_entropy(self):
        p_c, p_i, post_c, post_i = self._outcome_posteriors()
        return p_c * _entropy(post_c, (1, 2, 3)) + p_i * _entropy(post_i, (1, 2, 3))

    def expected_target_variance(self):
        p_c, p_i, post_c, post_i = self._outcome_posteriors()
        score = np.zeros(len(self.stim))
        for logx in self._log_targets:
            for p_out, post in ((p_c, post_c), (p_i, post_i)):
                m1 = (post * logx[None]).sum(axis=(1, 2, 3))
                m2 = (post * (logx ** 2)[None]).sum(axis=(1, 2, 3))
                score += p_out * (m2 - m1 ** 2)
        return score

    def scores(self):
        if self.selection == "min_entropy":
            return self.expected_entropy()
        return self.expected_target_variance()

    def next_stim(self):
        scores = self.scores()
        order = np.argsort(scores, kind="stable")
        pick = order[: self.n_best]
        return float(self.stim[self.rng.choice(pick)])

    # ---------------- summaries ----------------
    def marginal(self, name):
        axis = {"alpha": (1, 2), "beta": (0, 2), "lapse": (0, 1)}[name]
        return self.posterior.sum(axis=axis)

    def param_summary(self):
        out = {}
        for name, values, logscale in (("alpha", self.alphas, True), ("beta", self.betas, True),
                                       ("lapse", self.lapses, False)):
            w = self.marginal(name)
            v = np.log(values) if logscale else values
            mean = float((w * v).sum())
            sd = float(math.sqrt(max(0.0, (w * v ** 2).sum() - mean ** 2)))
            if logscale:
                out[f"{name}_post_mean"] = float(math.exp(mean))   # posterior geometric mean
                out[f"{name}_post_sd_log"] = sd
            else:
                out[f"{name}_post_mean"] = mean
                out[f"{name}_post_sd"] = sd
        return out

    def predictive_pc(self, deltas):
        deltas = np.atleast_1d(np.asarray(deltas, dtype=float))
        pc = weibull_pc(deltas[:, None, None, None], self._A[None], self._B[None], self._L[None],
                        guess=self.guess)
        return (pc * self.posterior[None]).sum(axis=(1, 2, 3))

    def p_ceiling_below(self, criterion=CEILING_CRITERION):
        """Posterior probability that the participant's ceiling (1 - lapse) is below ``criterion``."""
        return float(self.marginal("lapse")[(1.0 - self.lapses) < criterion].sum())

    def target_deltas(self, hard_target=0.65, easy_target=0.95, cap=DELTA_EASY_CAP,
                      ceiling_criterion=CEILING_CRITERION, p_unreachable_threshold=P_UNREACHABLE_THRESHOLD,
                      delta_min=1.0 / N_DOTS):
        """
        Invert the posterior-predictive psychometric function at the two targets.

        Easy level: if the posterior probability that the ceiling (1 - lapse) is below
        ``ceiling_criterion`` exceeds ``p_unreachable_threshold``, or the predictive
        function does not reach ``easy_target`` by ``cap``, the easy delta is set to
        ``cap`` and ``easy_capped`` is 1.
        """
        fine = np.geomspace(delta_min, cap, _FINE_N)
        pred = self.predictive_pc(fine)
        # predictive pc is monotone non-decreasing in delta
        pred = np.maximum.accumulate(pred)

        def invert(target):
            if pred[-1] < target:
                return None
            idx = int(np.searchsorted(pred, target))
            return float(fine[min(idx, len(fine) - 1)])

        hard = invert(hard_target)
        if hard is None:          # pathological: even the cap is below the hard target
            hard = float(cap)
        easy_raw = invert(easy_target)
        p_unreach = self.p_ceiling_below(ceiling_criterion)
        capped = int(easy_raw is None or p_unreach > p_unreachable_threshold)
        easy = float(cap) if capped else easy_raw
        easy = max(easy, hard)

        def snap(d):
            dots = max(1, int(round(d * N_DOTS)))
            return dots / float(N_DOTS)

        hard_s, easy_s = snap(hard), snap(easy)
        pred_hard, pred_easy = (float(x) for x in self.predictive_pc([hard_s, easy_s]))
        return {
            "delta_hard": hard_s,
            "delta_easy": easy_s,
            "delta_easy_uncapped": None if easy_raw is None else snap(easy_raw),
            "easy_capped": capped,
            "p_ceiling_below_criterion": p_unreach,
            "predicted_acc_hard": pred_hard,
            "predicted_acc_easy": pred_easy,
            "hard_target": hard_target,
            "easy_target": easy_target,
            "delta_easy_cap": cap,
            "ceiling_criterion": ceiling_criterion,
            "p_unreachable_threshold": p_unreachable_threshold,
        }


# ---------------- prior file I/O ----------------
def save_prior(path, alphas, betas, lapses, prior, metadata=None):
    payload = {
        "model": "weibull_2afc_free_lapse",
        "guess": GUESS,
        "alphas": [float(x) for x in alphas],
        "betas": [float(x) for x in betas],
        "lapses": [float(x) for x in lapses],
        "prior_shape": list(np.shape(prior)),
        "prior": [float(x) for x in np.asarray(prior, float).ravel()],
        "metadata": metadata or {},
    }
    Path(path).write_text(json.dumps(payload, indent=1))


def load_prior(path):
    payload = json.loads(Path(path).read_text())
    alphas = np.asarray(payload["alphas"], float)
    betas = np.asarray(payload["betas"], float)
    lapses = np.asarray(payload["lapses"], float)
    prior = np.asarray(payload["prior"], float).reshape(payload["prior_shape"])
    return alphas, betas, lapses, prior, payload.get("metadata", {})
