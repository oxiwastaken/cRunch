"""Two players that do not think ahead, as the weakest opponents to measure an
engine against. They speak the same text protocol as the engine.

    python tools/simple_player.py random
    python tools/simple_player.py greedy

random plays any legal move. greedy wins at once if it can, otherwise captures
if it can, and otherwise plays any legal move.

Equally good moves are chosen at random, but from the seed and the moves played
so far, so the same game always gets the same reply. That makes matches
repeatable, whichever order their games are played in.
"""

import argparse
import random
import sys

from breakthrough import move_name, moves, play, start, winner


def wins(pos, move):
    return winner(play(pos, move)) is not None


def captures(pos, move):
    return move[1] in pos.white | pos.black


def candidates(style, pos):
    """The moves that this style of player thinks are equally good."""
    legal = sorted(moves(pos))
    if style == "greedy":
        for good in (wins, captures):
            found = [move for move in legal if good(pos, move)]
            if found:
                return found
    return legal


def choose(style, pos, played, seed):
    return random.Random(f"{seed} {' '.join(played)}").choice(candidates(style, pos))


def perft(pos, depth):
    if depth == 1:
        return len(moves(pos))
    return sum(perft(play(pos, move), depth - 1) for move in moves(pos))


class Session:
    """Answers one command at a time."""

    def __init__(self, style, seed):
        self.style, self.seed = style, seed
        self.pos, self.played = start(), []

    def set_position(self, names):
        pos = start()
        for name in names:
            legal = {move_name(move): move for move in moves(pos)}
            if name not in legal:
                raise ValueError(f"illegal move: {name[:20]!r}")
            pos = play(pos, legal[name])
        self.pos, self.played = pos, names

    def reply(self, words):
        """The reply to a command, or None if it has none."""
        match words:
            case []:
                pass
            case ["position", "start"] | ["newgame"]:
                self.set_position([])
            case ["position", "start", "moves", *names]:
                self.set_position(names)
            case ["go", "movetime" | "depth", number] if usable(number):
                if winner(self.pos) is not None:
                    raise ValueError("the game is over")
                move = choose(self.style, self.pos, self.played, self.seed)
                return "bestmove " + move_name(move)
            case ["perft", number] if usable(number):
                return str(perft(self.pos, int(number)))
            case _:
                raise ValueError("unknown command")
        return None


def usable(number):
    return number.isascii() and number.isdigit() and int(number) > 0


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("style", choices=("random", "greedy"))
    parser.add_argument("--seed", type=int, default=1)
    options = parser.parse_args()

    session = Session(options.style, options.seed)
    for line in sys.stdin:
        words = line.split()
        if words == ["quit"]:
            break
        try:
            reply = session.reply(words)
        except ValueError as error:
            reply = f"error {error}"
        if reply is not None:
            print(reply, flush=True)


if __name__ == "__main__":
    main()
