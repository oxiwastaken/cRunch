"""The larger solved boards. Too slow for every run: use `make test-slow`."""

import unittest

from breakthrough import BLACK, WHITE, start
from tests.solver import solve

# The winner when both sides play perfectly from the start.
SOLVED = {
    (3, 6): WHITE,
    (4, 5): BLACK,
    (5, 4): BLACK,
}


class LargerBoardsTest(unittest.TestCase):
    def test_larger_board_winners(self):
        for (cols, rows), expected in SOLVED.items():
            with self.subTest(cols=cols, rows=rows):
                self.assertEqual(solve(start(cols, rows)), expected)


if __name__ == "__main__":
    unittest.main()
