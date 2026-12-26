"""The rules of Breakthrough, written to be obvious rather than fast.

The engine is checked against this module, so it deliberately works on sets
of squares and shares no ideas with the engine's bitboards.

A square is a (column, row) pair counted from zero, so a1 is (0, 0). White
moves up the board and Black moves down.
"""

from typing import NamedTuple

WHITE = "w"
BLACK = "b"


class Position(NamedTuple):
    cols: int
    rows: int
    white: frozenset
    black: frozenset
    turn: str


def start(cols=8, rows=8):
    def fill(filled_rows):
        return frozenset((c, r) for c in range(cols) for r in filled_rows)

    return Position(cols, rows, fill([0, 1]), fill([rows - 2, rows - 1]), WHITE)


def winner(pos):
    """The side that has won, or None while the game is still going."""
    if not pos.black or any(row == pos.rows - 1 for _, row in pos.white):
        return WHITE
    if not pos.white or any(row == 0 for _, row in pos.black):
        return BLACK
    return None


def moves(pos):
    """Every legal move as a (from, to) pair. Empty once the game is over."""
    if winner(pos) is not None:
        return []
    if pos.turn == WHITE:
        own, enemy, forward = pos.white, pos.black, 1
    else:
        own, enemy, forward = pos.black, pos.white, -1

    found = []
    for col, row in own:
        for sideways in (-1, 0, 1):
            target = (col + sideways, row + forward)
            if not 0 <= target[0] < pos.cols:
                continue
            if target in own:
                continue
            if sideways == 0 and target in enemy:
                continue
            found.append(((col, row), target))
    return found


def play(pos, move):
    """The position after a legal move."""
    origin, target = move
    if pos.turn == WHITE:
        white = pos.white - {origin} | {target}
        return pos._replace(white=white, black=pos.black - {target}, turn=BLACK)
    black = pos.black - {origin} | {target}
    return pos._replace(black=black, white=pos.white - {target}, turn=WHITE)


def square_name(square):
    col, row = square
    return "abcdefgh"[col] + str(row + 1)


def move_name(move):
    return square_name(move[0]) + square_name(move[1])
