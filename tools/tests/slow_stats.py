"""How often the sequential test is wrong, over thousands of made-up matches.
Too slow for every run: use `make test-slow`."""

import unittest
from concurrent.futures import ProcessPoolExecutor

from tests.simulate import pass_rate

WORKERS = 4
TESTS = 2000


class ErrorRatesTest(unittest.TestCase):
    def rate(self, elo, split):
        jobs = [(seed, elo, split, TESTS // WORKERS) for seed in range(WORKERS)]
        with ProcessPoolExecutor(WORKERS) as pool:
            return sum(pool.map(pass_rate, jobs)) / WORKERS

    def test_error_rates(self):
        # Openings that decide most games, and ones that decide few.
        for split in (0.8, 0.5):
            with self.subTest(split=split):
                wrong_pass = self.rate(0, split)
                wrong_fail = 1 - self.rate(10, split)
                print(f"\n{split:.0%} of pairs split: equal engines pass "
                      f"{wrong_pass:.1%}, 10 Elo stronger ones fail {wrong_fail:.1%}")
                for wrong in (wrong_pass, wrong_fail):
                    self.assertTrue(0.033 <= wrong <= 0.067, wrong)


if __name__ == "__main__":
    unittest.main()
