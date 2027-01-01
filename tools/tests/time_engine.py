"""Whole games on the clock, several at once. Takes many minutes: use
`make test-time`, with nothing else running."""

import random
import signal
import sys
import time
from concurrent.futures import ThreadPoolExecutor

from breakthrough import move_name, moves, play, start, winner
from tests.test_engine import Engine

MOVETIME = 100
LONGEST = 150
AT_ONCE = 4


def timed_game(seed):
    """The seconds the engine took for each move, playing both sides after
    four random moves."""
    rng = random.Random(seed)
    pos, played, times = start(), [], []
    with Engine(seconds=60) as engine:
        while winner(pos) is None:
            legal = {move_name(m): m for m in moves(pos)}
            if len(played) < 4:
                move = rng.choice(list(legal))
            else:
                engine.send(" ".join(["position start moves", *played]))
                begin = time.perf_counter()
                reply = engine.ask(f"go movetime {MOVETIME}")
                times.append(time.perf_counter() - begin)
                move = reply.removeprefix("bestmove ")
                if move not in legal:
                    raise AssertionError(f"{reply!r} after {played}")
            pos = play(pos, legal[move])
            played.append(move)
    return times


def main(games):
    # The usual limit of a minute is too short. 500 games take 13 minutes.
    signal.alarm(60 + 3 * games)
    with ThreadPoolExecutor(AT_ONCE) as pool:
        times = sorted(t * 1000 for game in pool.map(timed_game, range(games))
                       for t in game)
    late = sum(t > LONGEST for t in times)
    print(f"{games} games, {len(times)} moves at {MOVETIME} ms: "
          f"median {times[len(times) // 2]:.1f} ms, "
          f"longest {times[-1]:.1f} ms, {late} over {LONGEST} ms")
    return 1 if late else 0


if __name__ == "__main__":
    sys.exit(main(int(sys.argv[1]) if len(sys.argv) > 1 else 500))
