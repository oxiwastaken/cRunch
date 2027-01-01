import math
import random
import unittest

from stats import (PAIR_SCORES, Sprt, elo_difference, elo_from_score,
                   likelihood_drop, match_score, score_from_elo)
from tests.simulate import pass_rate, simulate_pairs


def slow_drop(pairs, score, steps=20000):
    """likelihood_drop by trying every set of chances with the right mean."""
    def fit(chances):
        return sum(n * math.log(p) for n, p in zip(pairs, chances))

    best = -math.inf
    for i in range(1, steps):
        both = i / steps
        split = 2 * (score - both)
        none = 1 - split - both
        if split > 0 and none > 0:
            best = max(best, fit((none, split, both)))
    return fit([n / sum(pairs) for n in pairs]) - best


class EloTest(unittest.TestCase):
    def test_known_values(self):
        self.assertAlmostEqual(score_from_elo(0), 0.5)
        self.assertAlmostEqual(score_from_elo(400), 10 / 11)
        self.assertAlmostEqual(score_from_elo(10), 0.514387, places=6)
        for elo in (-700, -10, 0, 3.5, 250):
            self.assertAlmostEqual(elo_from_score(score_from_elo(elo)), elo)
        self.assertEqual(elo_from_score(0), -math.inf)
        self.assertEqual(elo_from_score(1), math.inf)

    def test_score(self):
        self.assertEqual(match_score((1, 2, 1)), 0.5)
        self.assertEqual(match_score((0, 1, 1)), 0.75)

    def test_drop_against_a_search(self):
        for pairs in ((57, 70, 25), (5, 28, 29), (30, 400, 41), (3, 1, 2)):
            for score in (0.3, 0.5, score_from_elo(10), 0.8):
                with self.subTest(pairs=pairs, score=score):
                    self.assertAlmostEqual(likelihood_drop(pairs, score),
                                           slow_drop(pairs, score), places=2)

    def test_drop_is_0_only_at_the_best_fit(self):
        pairs = (20, 50, 30)
        self.assertAlmostEqual(likelihood_drop(pairs, match_score(pairs)), 0)
        for score in (0.01, 0.4, 0.5, 0.6, 0.99):
            self.assertGreater(likelihood_drop(pairs, score), 0)

    def test_interval_is_close_to_the_usual_one(self):
        # With many pairs this is the mean plus and minus 1.96 standard errors.
        pairs = (900, 2000, 1100)
        total, mean = sum(pairs), match_score(pairs)
        spread = math.sqrt(sum(n * (s - mean) ** 2 for n, s
                               in zip(pairs, PAIR_SCORES)) / total / total)
        elo = elo_difference(pairs)
        self.assertAlmostEqual(elo.low, elo_from_score(mean - 1.96 * spread), delta=0.1)
        self.assertAlmostEqual(elo.high, elo_from_score(mean + 1.96 * spread), delta=0.1)

    def test_one_sided_results(self):
        elo = elo_difference((0, 0, 20))
        self.assertEqual((elo.estimate, elo.high), (math.inf, math.inf))
        self.assertTrue(100 < elo.low < math.inf)
        mirrored = elo_difference((20, 0, 0))
        self.assertEqual((mirrored.estimate, mirrored.low), (-math.inf, -math.inf))
        self.assertAlmostEqual(mirrored.high, -elo.low, places=3)

    def test_no_results(self):
        self.assertEqual(elo_difference((0, 0, 0)), (0, -math.inf, math.inf))

    def test_known_differences_are_recovered(self):
        rng = random.Random(1)
        for real in (-120, 0, 30, 200):
            with self.subTest(elo=real):
                found = [elo_difference(simulate_pairs(rng, real, 0.4, 500))
                         for _ in range(400)]
                inside = sum(elo.low <= real <= elo.high for elo in found) / 400
                # 95%, and 3 standard errors on either side.
                self.assertTrue(0.917 <= inside <= 0.983, inside)
                average = sum(elo.estimate for elo in found) / 400
                self.assertAlmostEqual(average, real, delta=4)


class SprtTest(unittest.TestCase):
    def test_bounds(self):
        self.assertAlmostEqual(Sprt().upper, math.log(19))
        self.assertAlmostEqual(Sprt().lower, -math.log(19))

    def test_clear_results(self):
        sprt = Sprt()
        self.assertIsNone(sprt.verdict((0, 0, 1)))
        self.assertIsNone(sprt.verdict((10, 30, 10)))
        self.assertEqual(sprt.verdict((100, 400, 300)), "pass")
        self.assertEqual(sprt.verdict((300, 400, 100)), "fail")
        self.assertEqual(sprt.verdict((0, 0, 200)), "pass")
        self.assertEqual(sprt.verdict((200, 0, 0)), "fail")
        # An engine that plays just the same is not 10 Elo stronger.
        self.assertEqual(sprt.verdict((0, 1000, 0)), "fail")

    def test_llr_changes_sides_half_way(self):
        # Results half way between the two hypotheses say nothing.
        middle = (score_from_elo(0) + score_from_elo(10)) / 2
        both = middle - 0.25
        pairs = [1e5 * p for p in (0.5 - both, 0.5, both)]
        self.assertAlmostEqual(Sprt().llr(pairs), 0, delta=0.05)

    def test_error_rates(self):
        """A quick look. slow_stats.py measures them more closely."""
        tests = 400
        passed = pass_rate((1, 0, 0.7, tests))
        self.assertTrue(0.02 <= passed <= 0.085, passed)
        failed = 1 - pass_rate((2, 10, 0.7, tests))
        self.assertTrue(0.02 <= failed <= 0.085, failed)


if __name__ == "__main__":
    unittest.main()
