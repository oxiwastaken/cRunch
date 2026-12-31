"""Proves every line of the engine's positions.txt by trying every reply."""

import unittest
from pathlib import Path

from breakthrough import BLACK, WHITE, Position, move_name, moves, play, winner
from tests.solver import solve

POSITIONS = Path(__file__).resolve().parents[2] / "engine/tests/positions.txt"


def wins_within(pos, n):
    """Whether the side to move can force a win in at most n moves."""
    if n < 1 or winner(pos) is not None:
        return False
    return any(loses_within(play(pos, move), n - 1) for move in moves(pos))


def loses_within(pos, n):
    """Whether the side to move has lost, or loses in at most n moves
    whatever it plays."""
    if winner(pos) is not None:
        return winner(pos) != pos.turn
    if n < 2:
        return False
    return all(wins_within(play(pos, move), n - 1) for move in moves(pos))


def read_positions():
    def squares(text):
        return frozenset((ord(s[0]) - ord("a"), int(s[1]) - 1) for s in text.split())

    for line in POSITIONS.read_text().splitlines():
        if line and not line.startswith("#"):
            task, size, side, white, black, best = line.split("|")
            kind, n = task.split()
            cols, rows = map(int, size.split("x"))
            turn = {"White": WHITE, "Black": BLACK}[side.strip()]
            pos = Position(cols, rows, squares(white), squares(black), turn)
            yield line, kind, int(n), pos, best.strip()


class PositionsTest(unittest.TestCase):
    def test_every_position(self):
        seen = set()
        for line, kind, n, pos, best in read_positions():
            with self.subTest(line):
                seen.add((kind, n))
                self.check_board(pos)
                after = {move_name(m): play(pos, m) for m in moves(pos)}
                self.assertIn(best, after)
                self.assertGreater(len(after), 1)
                getattr(self, "check_" + kind)(n, pos, best, after)
        self.assertLessEqual(
            {("win", 1), ("win", 3), ("win", 5), ("defend", 2), ("defend", 4),
             ("lose", 4)}, seen)

    def check_board(self, pos):
        self.assertIsNone(winner(pos))
        self.assertFalse(pos.white & pos.black)
        for col, row in pos.white | pos.black:
            self.assertTrue(0 <= col < pos.cols and 0 <= row < pos.rows)

    def check_win(self, n, pos, best, after):
        self.assertFalse(wins_within(pos, n - 1))
        fast = [name for name, p in after.items() if loses_within(p, n - 1)]
        self.assertEqual(fast, [best])

    def check_lose(self, n, pos, best, after):
        self.assertTrue(loses_within(pos, n))
        slow = [name for name, p in after.items() if not wins_within(p, n - 2)]
        self.assertEqual(slow, [best])

    def check_defend(self, n, pos, best, after):
        safe = [name for name, p in after.items() if not wins_within(p, n - 1)]
        self.assertEqual(safe, [best])
        self.assertEqual(solve(after[best]), pos.turn)


if __name__ == "__main__":
    unittest.main()
