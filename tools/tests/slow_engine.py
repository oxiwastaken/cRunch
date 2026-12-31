"""Slow engine tests. Too slow for every run: use `make test-slow`."""

import unittest

from tests.test_engine import Engine


class DeepPerftTest(unittest.TestCase):
    def test_count_above_32_bits(self):
        with Engine() as engine:
            self.assertEqual(engine.ask("perft 7"), "3751915714")


if __name__ == "__main__":
    unittest.main()
