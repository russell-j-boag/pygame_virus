"""Unit tests for the numpy QUEST+ calibration procedure."""

import itertools
import math
from pathlib import Path
import sys
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "python"))
import numpy as np
import questplus_np as q


def simulate(qp, alpha, beta, lapse, n, rng):
    for _ in range(n):
        delta = qp.next_stim()
        qp.update(delta, rng.random() < q.weibull_pc(delta, alpha, beta, lapse))
    return qp


class PsychometricFunctionTests(unittest.TestCase):
    def test_weibull_limits_and_inverse(self):
        self.assertAlmostEqual(float(q.weibull_pc(0.0, .03, 2., .02)), .5)
        self.assertAlmostEqual(float(q.weibull_pc(10.0, .03, 2., .02)), .98, places=12)
        for target in (.6, .65, .8, .95):
            x = q.weibull_inverse(target, .03, 2.5, .02)
            self.assertAlmostEqual(float(q.weibull_pc(x, .03, 2.5, .02)), target, places=10)
        self.assertTrue(np.isinf(q.weibull_inverse(.95, .03, 2.5, .06)))

    def test_stimulus_domain_is_realisable_with_3600_dots(self):
        stim = q.default_stim_domain()
        self.assertTrue(np.allclose(stim * 3600, np.round(stim * 3600)))
        self.assertAlmostEqual(stim.min(), 1 / 3600)
        self.assertAlmostEqual(stim.max(), .25)
        self.assertTrue(np.all(np.diff(stim) > 0))


class PosteriorTests(unittest.TestCase):
    def test_update_matches_brute_force_bayes(self):
        alphas, betas, lapses = np.array([.01, .03, .08]), np.array([1., 3.]), np.array([0., .05])
        stim = np.array([.005, .02, .06, .2])
        prior = np.random.default_rng(3).random((3, 2, 2))
        qp = q.QuestPlus(stim, alphas, betas, lapses, prior=prior, n_best=1, rng=np.random.default_rng(0))
        trials = [(.02, True), (.005, False), (.2, True), (.06, False), (.02, True)]
        for delta, correct in trials:
            qp.update(delta, correct)
        expected = np.zeros((3, 2, 2))
        for (i, a), (j, b), (k, lam) in itertools.product(enumerate(alphas), enumerate(betas), enumerate(lapses)):
            like = 1.0
            for delta, correct in trials:
                p = .5 + (.5 - lam) * (1 - math.exp(-(delta / a) ** b))
                like *= p if correct else 1 - p
            expected[i, j, k] = prior[i, j, k] * like
        expected /= expected.sum()
        np.testing.assert_allclose(qp.posterior, expected, rtol=1e-12)

    def test_expected_entropy_matches_explicit_enumeration(self):
        qp = q.QuestPlus(np.array([.01, .05]), np.array([.02, .04]), np.array([2.]), np.array([0., .1]),
                         rng=np.random.default_rng(0))
        scores = qp.expected_entropy()
        for s_idx, delta in enumerate(qp.stim):
            total = 0.0
            for correct in (True, False):
                like = qp.pc[s_idx] if correct else 1 - qp.pc[s_idx]
                joint = qp.posterior * like
                p_out = joint.sum()
                post = joint / p_out
                total += p_out * -(post[post > 0] * np.log(post[post > 0])).sum()
            self.assertAlmostEqual(scores[s_idx], total, places=12)

    def test_unknown_stimulus_and_bad_prior_are_rejected(self):
        qp = q.QuestPlus(rng=np.random.default_rng(0))
        with self.assertRaises(ValueError):
            qp.update(.0123456, True)
        with self.assertRaises(ValueError):
            q.QuestPlus(prior=np.ones((2, 2, 2)))
        with self.assertRaises(ValueError):
            q.QuestPlus(selection="bogus")

    def test_selection_is_random_among_n_best(self):
        qp = q.QuestPlus(n_best=3, rng=np.random.default_rng(5))
        best = set(qp.stim[np.argsort(qp.expected_entropy(), kind="stable")[:3]])
        picks = {qp.next_stim() for _ in range(60)}
        self.assertTrue(picks <= best)
        self.assertGreater(len(picks), 1)


class RecoveryTests(unittest.TestCase):
    def test_targets_recovered_for_typical_observers(self):
        # Statistical check: a single 400-trial run is limited by binomial noise
        # (~2-3 accuracy points at each target), so test the median and the worst case.
        observers = [(.02, 2.0, .0), (.035, 3.0, .01), (.05, 1.6, .02), (.025, 4.0, .02)]
        for selection in ("min_entropy", "target_variance"):
            err_hard, err_easy, n_capped = [], [], 0
            for o_idx, (alpha, beta, lapse) in enumerate(observers):
                for seed in range(3):
                    rng = np.random.default_rng(1000 + 10 * o_idx + seed)
                    qp = simulate(q.QuestPlus(selection=selection, rng=np.random.default_rng(seed)),
                                  alpha, beta, lapse, 400, rng)
                    res = qp.target_deltas()
                    n_capped += res["easy_capped"]   # lapse uncertainty can trigger the safety cap
                    self.assertLess(res["delta_hard"], res["delta_easy"])
                    err_hard.append(abs(float(q.weibull_pc(res["delta_hard"], alpha, beta, lapse)) - .65))
                    err_easy.append(abs(float(q.weibull_pc(res["delta_easy"], alpha, beta, lapse)) - .95))
            with self.subTest(selection=selection):
                self.assertLess(np.median(err_hard), .045)
                self.assertLess(np.median(err_easy), .03)
                self.assertLess(max(err_hard), .10)
                self.assertLess(max(err_easy), .07)
                self.assertLessEqual(n_capped, 3)

    def test_cap_triggers_when_ceiling_is_below_target(self):
        rng = np.random.default_rng(4)
        for lapse in (.06, .08, .10):
            with self.subTest(lapse=lapse):
                qp = simulate(q.QuestPlus(rng=np.random.default_rng(2)), .03, 2.5, lapse, 400, rng)
                res = qp.target_deltas()
                self.assertEqual(res["easy_capped"], 1)
                self.assertEqual(res["delta_easy"], round(q.DELTA_EASY_CAP * 3600) / 3600)
                self.assertGreater(res["p_ceiling_below_criterion"], q.P_UNREACHABLE_THRESHOLD)

    def test_borderline_ceiling_keeps_easy_accuracy_near_achievable(self):
        # lapse .05 -> ceiling exactly .95: capping is a coin flip by design, but
        # either way the easy level must sit close to the achievable accuracy.
        achievable = min(.95, float(q.weibull_pc(q.DELTA_EASY_CAP, .03, 2.5, .05)))
        for seed in range(6):
            with self.subTest(seed=seed):
                rng = np.random.default_rng(100 + seed)
                qp = simulate(q.QuestPlus(rng=np.random.default_rng(seed)), .03, 2.5, .05, 400, rng)
                res = qp.target_deltas()
                acc = float(q.weibull_pc(res["delta_easy"], .03, 2.5, .05))
                self.assertLess(abs(acc - achievable), .03)
                self.assertLessEqual(res["delta_easy"], q.DELTA_EASY_CAP + 1e-9)

    def test_target_deltas_are_snapped_to_dot_counts(self):
        qp = q.QuestPlus(rng=np.random.default_rng(0))
        res = qp.target_deltas()
        for key in ("delta_hard", "delta_easy"):
            self.assertAlmostEqual(res[key] * 3600, round(res[key] * 3600), places=9)


class PriorIOTests(unittest.TestCase):
    def test_prior_round_trip_and_shipped_prior_matches_task_grid(self):
        import tempfile
        alphas, betas, lapses = q.default_param_grids()
        prior = q.diffuse_prior(alphas, betas, lapses)
        with tempfile.TemporaryDirectory() as td:
            path = Path(td) / "p.json"
            q.save_prior(path, alphas, betas, lapses, prior, {"note": "x"})
            a2, b2, l2, p2, meta = q.load_prior(path)
        np.testing.assert_allclose(p2, prior)
        self.assertEqual(meta["note"], "x")
        shipped = ROOT / "python" / "calibration_prior.json"
        if shipped.exists():
            a3, b3, l3, p3, _ = q.load_prior(shipped)
            np.testing.assert_allclose(a3, alphas)
            np.testing.assert_allclose(b3, betas)
            np.testing.assert_allclose(l3, lapses)
            self.assertAlmostEqual(p3.sum(), 1.0, places=9)
            self.assertTrue(np.all(p3 > 0), "Prior must keep a diffuse component everywhere")


class QuestplusPackageEquivalenceTests(unittest.TestCase):
    """Dev-only: compare against Höchenberger's `questplus` package when installed."""

    def test_same_posterior_and_stimulus_choice_as_questplus_package(self):
        try:
            import questplus as qpkg
        except Exception:
            self.skipTest("questplus package not installed (dev-only check)")
        stim = q.default_stim_domain()[::3]
        alphas = np.geomspace(.01, .1, 6)
        betas = np.array([1.5, 3.0])
        lapses = np.array([0.0, 0.05])
        ref = qpkg.QuestPlus(
            stim_domain={"intensity": stim},
            param_domain={"threshold": alphas, "slope": betas, "lower_asymptote": .5, "lapse_rate": lapses},
            outcome_domain={"response": ["Correct", "Incorrect"]},
            func="weibull", stim_scale="linear",
            stim_selection_method="min_entropy", param_estimation_method="mean",
        )
        mine = q.QuestPlus(stim, alphas, betas, lapses, prior=np.ones((6, 2, 2)), n_best=1,
                           rng=np.random.default_rng(0))
        ref_pc = ref.likelihoods.sel(response="Correct").squeeze("lower_asymptote", drop=True)
        np.testing.assert_allclose(
            ref_pc.transpose("intensity", "threshold", "slope", "lapse_rate").values, mine.pc, atol=1e-12)
        rng = np.random.default_rng(9)
        for _ in range(25):
            d_ref = float(ref.next_stim["intensity"])
            d_mine = mine.next_stim()
            self.assertAlmostEqual(d_ref, d_mine, places=12)
            correct = bool(rng.random() < q.weibull_pc(d_mine, .03, 2., .02))
            ref.update(stim={"intensity": d_ref}, outcome={"response": "Correct" if correct else "Incorrect"})
            mine.update(d_mine, correct)
        ref_post = ref.posterior.squeeze("lower_asymptote", drop=True)
        np.testing.assert_allclose(
            ref_post.transpose("threshold", "slope", "lapse_rate").values, mine.posterior, atol=1e-10)


if __name__ == "__main__":
    unittest.main()
