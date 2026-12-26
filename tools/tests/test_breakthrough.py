import unittest
from functools import cache

from breakthrough import (
    BLACK,
    WHITE,
    Position,
    move_name,
    moves,
    play,
    start,
    winner,
)
from tests.solver import solve

PERFT = {
    (8, 8): [22, 484, 11_132, 256_036, 6_182_818],
    (5, 5): [13, 156, 1_924, 23_084, 289_828],
    (4, 5): [10, 90, 848, 7_794, 75_378],
    (3, 5): [7, 42, 276, 1_776, 11_860, 75_966, 471_314],
    (3, 4): [4, 20, 112, 500, 2_422, 9_526, 40_172],
}

# The winner when both sides play perfectly from the start. The larger
# boards are in slow_breakthrough.py.
SOLVED = {
    (2, 4): BLACK,
    (2, 5): BLACK,
    (2, 6): WHITE,
    (2, 7): BLACK,
    (2, 8): WHITE,
    (3, 4): BLACK,
    (3, 5): BLACK,
    (4, 4): BLACK,
}


def perft(pos, depth):
    @cache
    def count(pos, depth):
        if depth == 1:
            return len(moves(pos))
        return sum(count(play(pos, move), depth - 1) for move in moves(pos))

    return count(pos, depth)


def square(name):
    return "abcdefgh".index(name[0]), int(name[1]) - 1


def position(white, black, turn, cols=8, rows=8):
    def squares(names):
        return frozenset(square(name) for name in names.split())

    return Position(cols, rows, squares(white), squares(black), turn)


class BreakthroughTest(unittest.TestCase):
    def assertMoves(self, pos, expected):
        self.assertEqual(sorted(map(move_name, moves(pos))), expected.split())

    def test_perft(self):
        for (cols, rows), counts in PERFT.items():
            for depth, expected in enumerate(counts, start=1):
                with self.subTest(cols=cols, rows=rows, depth=depth):
                    self.assertEqual(perft(start(cols, rows), depth), expected)

    def test_small_board_winners(self):
        for (cols, rows), expected in SOLVED.items():
            with self.subTest(cols=cols, rows=rows):
                self.assertEqual(solve(start(cols, rows)), expected)

    def test_one_pawn_moves(self):
        self.assertMoves(position("d4", "a8", WHITE), "d4c5 d4d5 d4e5")
        self.assertMoves(position("a1", "d5", BLACK), "d5c4 d5d4 d5e4")

    def test_captures_only_diagonally(self):
        self.assertMoves(position("d4", "c5 d5 e5", WHITE), "d4c5 d4e5")
        self.assertMoves(position("c4 d4 e4", "d5", BLACK), "d5c4 d5e4")

    def test_blocked_pawns(self):
        self.assertMoves(
            position("d4 c5 d5 e5", "a8", WHITE),
            "c5b6 c5c6 c5d6 d5c6 d5d6 d5e6 e5d6 e5e6 e5f6",
        )
        self.assertMoves(
            position("a1", "d5 c4 d4 e4", BLACK),
            "c4b3 c4c3 c4d3 d4c3 d4d3 d4e3 e4d3 e4e3 e4f3",
        )

    def test_edge_columns_do_not_wrap(self):
        self.assertMoves(position("a4 h4", "d8", WHITE), "a4a5 a4b5 h4g5 h4h5")
        self.assertMoves(position("d1", "a5 h5", BLACK), "a5a4 a5b4 h5g4 h5h4")
        self.assertMoves(
            position("a2 c2", "b5", WHITE, cols=3, rows=5), "a2a3 a2b3 c2b3 c2c3"
        )

    def test_capture_removes_the_pawn(self):
        after = play(position("d4", "a8 e5", WHITE), (square("d4"), square("e5")))
        self.assertEqual(after, position("e5", "a8", BLACK))

    def test_win_by_reaching_the_home_row(self):
        after = play(position("d7", "a8", WHITE), (square("d7"), square("d8")))
        self.assertEqual(winner(after), WHITE)
        self.assertMoves(after, "")
        after = play(position("a1", "d2", BLACK), (square("d2"), square("d1")))
        self.assertEqual(winner(after), BLACK)
        self.assertMoves(after, "")

    def test_win_by_capturing_every_pawn(self):
        after = play(position("d4", "e5", WHITE), (square("d4"), square("e5")))
        self.assertEqual(winner(after), WHITE)
        self.assertMoves(after, "")
        after = play(position("e4", "d5", BLACK), (square("d5"), square("e4")))
        self.assertEqual(winner(after), BLACK)
        self.assertMoves(after, "")

    def test_unfinished_game_has_no_winner(self):
        self.assertIsNone(winner(start()))
        self.assertIsNone(winner(position("d7", "e2", WHITE)))


if __name__ == "__main__":
    unittest.main()
