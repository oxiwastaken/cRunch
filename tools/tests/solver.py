"""Finds the winner of a small board by exhaustive search.

Memory is the limit here, so finished positions are stored as single
integers, a position and its mirror image share an entry, and the most
advanced moves are tried first to settle positions early.
"""

from breakthrough import BLACK, WHITE, moves, play, winner


def key(pos):
    def pack(column):
        bits = 0
        for col, row in pos.white:
            bits |= 1 << (row * pos.cols + column(col))
        for col, row in pos.black:
            bits |= 1 << ((pos.rows + row) * pos.cols + column(col))
        return bits

    smaller = min(pack(lambda col: col), pack(lambda col: pos.cols - 1 - col))
    return smaller << 1 | (pos.turn == WHITE)


def most_advanced_first(pos):
    enemy = pos.black if pos.turn == WHITE else pos.white

    def promise(move):
        row = move[1][1]
        advanced = row if pos.turn == WHITE else pos.rows - 1 - row
        return advanced == pos.rows - 1, move[1] in enemy, advanced

    return sorted(moves(pos), key=promise, reverse=True)


def solve(pos):
    known = {}

    def mover_wins(pos):
        won = winner(pos)
        if won is not None:
            return won == pos.turn
        k = key(pos)
        if k not in known:
            known[k] = any(
                not mover_wins(play(pos, move)) for move in most_advanced_first(pos)
            )
        return known[k]

    other = BLACK if pos.turn == WHITE else WHITE
    return pos.turn if mover_wins(pos) else other
