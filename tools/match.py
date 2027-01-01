"""Plays a match between two engines, to measure which one is stronger.

    python tools/match.py build/crunch path/to/older/crunch

Every opening is four random moves and is played twice, with the sides
swapped. The rules in breakthrough.py check every move. An engine that
crashes, plays an illegal move or takes too long loses that game, and these
losses are also listed on their own.

The match stops as soon as a sequential test can tell whether the new engine
is stronger. Each engine is a command line, so options can be included if it is
quoted, or @ and the name of one of the opponents in baselines.py, such as
@greedy. Run nothing heavy at the same time, and compare engines built the
same way.

Everything is saved in a new folder under matches/: settings.json, games.jsonl
with one game per line, openings.txt, which --openings can play again, and
summary.txt.
"""

import argparse
import hashlib
import json
import os
import random
import shlex
import shutil
import statistics
import sys
import threading
from collections import Counter, deque
from concurrent.futures import ThreadPoolExecutor
from contextlib import closing
from dataclasses import asdict, dataclass, field
from datetime import datetime
from pathlib import Path

import baselines
from breakthrough import BLACK, WHITE, move_name, moves, play, start, winner
from engine_process import EngineFailure, EngineProcess
from stats import Sprt, elo_difference

NEW, OLD = "new", "old"
OPENING_MOVES = 4


@dataclass(frozen=True)
class Player:
    command: str
    go: str          # what follows "go", such as "movetime 100"
    seconds: float   # a reply that takes longer loses the game


@dataclass
class Game:
    opening: int     # the number of its opening, counted from 0
    white: str       # NEW or OLD
    winner: str      # NEW or OLD
    reason: str      # "finished", or how the loser failed
    detail: str      # more about a failure
    moves: list      # the opening included
    times: dict = field(default_factory=dict)  # milliseconds for each move


# Openings

def random_openings(seed):
    """Different openings without end. The same seed gives the same ones."""
    rng = random.Random(seed)
    seen = set()
    while True:
        pos, names = start(), []
        for _ in range(OPENING_MOVES):
            move = rng.choice(sorted(moves(pos)))
            pos = play(pos, move)
            names.append(move_name(move))
        # Two orders of the same moves lead to the same game.
        if pos not in seen:
            seen.add(pos)
            yield names


def position_after(names):
    """Raises ValueError if the moves are not legal."""
    pos = start()
    for number, name in enumerate(names, 1):
        legal = {move_name(move): move for move in moves(pos)}
        if name not in legal:
            raise ValueError(f"move {number}, {name}, is not legal")
        pos = play(pos, legal[name])
    return pos


def read_openings(path):
    """One opening per line, as moves with spaces between them."""
    openings, lines = [], {}
    for number, line in enumerate(Path(path).read_text().splitlines(), 1):
        names = line.split()
        if not names:
            continue
        try:
            pos = position_after(names)
        except ValueError as error:
            raise ValueError(f"{path}, line {number}: {error}") from None
        if winner(pos) is not None:
            raise ValueError(f"{path}, line {number}: the game is already over")
        if pos in lines:
            raise ValueError(f"{path}, line {number}: the same position as line "
                             f"{lines[pos]}, so it would count twice")
        lines[pos] = number
        openings.append(names)
    if not openings:
        raise ValueError(f"{path} has no openings")
    return openings


# Games

def play_game(players, number, opening, white, stop):
    """One game, or None if stop was set before it ended. players has the
    Player for NEW and for OLD."""
    names = {WHITE: white, BLACK: OLD if white == NEW else NEW}
    played = list(opening)
    times = {NEW: [], OLD: []}
    pos = position_after(opening)

    def result(won, reason="finished", detail=""):
        return Game(number, white, won, reason, detail, played, times)

    with (EngineProcess(players[NEW].command) as new,
          EngineProcess(players[OLD].command) as old):
        engines = {NEW: new, OLD: old}
        # If both are broken, the one whose turn it is loses.
        turns = [names[pos.turn], names[WHITE if pos.turn == BLACK else BLACK]]
        for name, other in (turns, turns[::-1]):
            try:
                engines[name].wait_until_ready()
            except EngineFailure as failure:
                return result(other, failure.kind, failure.detail)

        while winner(pos) is None:
            if stop.is_set():
                return None
            name = names[pos.turn]
            try:
                engines[name].send("position start moves " + " ".join(played))
                reply, seconds = engines[name].ask("go " + players[name].go,
                                                   players[name].seconds)
                times[name].append(round(seconds * 1000, 1))
                legal = {"bestmove " + move_name(m): m for m in moves(pos)}
                if reply not in legal:
                    raise EngineFailure("illegal", f"replied {reply!r}")
            except EngineFailure as failure:
                return result(OLD if name == NEW else NEW,
                              failure.kind, failure.detail)
            pos = play(pos, legal[reply])
            played.append(move_name(legal[reply]))
        return result(names[winner(pos)])


def play_pairs(players, openings, at_once):
    """Yields the two games of each opening, in the order of the openings.

    The order matters. Short games end first, so counting pairs as they end
    would let the length of a game decide which results a test that stops
    early gets to see. Closing the generator ends the games still going.
    """
    stop = threading.Event()

    def play_pair(number, opening):
        return [play_game(players, number, opening, white, stop)
                for white in (NEW, OLD)]

    numbered = enumerate(openings)
    waiting = deque()
    with ThreadPoolExecutor(at_once) as pool:
        def add():
            for number, opening in numbered:
                waiting.append(pool.submit(play_pair, number, opening))
                return

        try:
            # Enough to keep every thread busy while the first pair is slow.
            for _ in range(2 * at_once):
                add()
            while waiting:
                pair = waiting.popleft().result()
                add()
                yield pair
        finally:
            stop.set()
            for future in waiting:
                future.cancel()


# Results

class Tally:
    """The results so far."""

    def __init__(self, sprt=None):
        self.sprt = sprt
        self.pairs = [0, 0, 0]
        self.wins = Counter()       # (winner, winner's side)
        self.failures = []          # (who failed, game)
        self.times = {NEW: [], OLD: []}

    def add(self, pair):
        self.pairs[sum(game.winner == NEW for game in pair)] += 1
        for game in pair:
            side = "White" if game.winner == game.white else "Black"
            self.wins[game.winner, side] += 1
            if game.reason != "finished":
                self.failures.append((OLD if game.winner == NEW else NEW, game))
            for name, times in game.times.items():
                self.times[name] += times

    def won(self, name):
        return self.wins[name, "White"] + self.wins[name, "Black"]

    def verdict(self):
        if self.sprt is None or not sum(self.pairs):
            return None
        return self.sprt.verdict(self.pairs)

    def line(self):
        elo = elo_difference(self.pairs)
        text = (f"{2 * sum(self.pairs)} games: new {self.won(NEW)}, "
                f"old {self.won(OLD)}, Elo {elo.estimate:+.0f} "
                f"[{elo.low:+.0f}, {elo.high:+.0f}]")
        if self.sprt:
            text += (f", LLR {self.sprt.llr(self.pairs):+.2f} "
                     f"({self.sprt.lower:.2f} to {self.sprt.upper:.2f})")
        if self.failures:
            text += f", {len(self.failures)} failures"
        return text

    def summary(self):
        if not sum(self.pairs):
            return "No pairs were finished."
        elo = elo_difference(self.pairs)
        lines = [
            f"Games:    new won {self.won(NEW)}, old won {self.won(OLD)}",
            f"As White: new won {self.wins[NEW, 'White']}, "
            f"old won {self.wins[OLD, 'White']}",
            f"Pairs:    new won both {self.pairs[2]}, one each {self.pairs[1]}, "
            f"old won both {self.pairs[0]}",
            f"Elo:      {elo.estimate:+.1f}, 95% interval "
            f"{elo.low:+.1f} to {elo.high:+.1f}",
        ]
        if self.sprt:
            lines.append(
                f"Test:     {self.verdict() or 'undecided'}, "
                f"LLR {self.sprt.llr(self.pairs):+.2f}, bounds {self.sprt.lower:.2f} "
                f"and {self.sprt.upper:.2f}, for {self.sprt.elo0:g} "
                f"against {self.sprt.elo1:g} Elo")
            if self.verdict():
                lines.append("          The Elo estimate is a little too far from 0, "
                             "because the test stopped early.")
        for name in (NEW, OLD):
            kinds = Counter(game.reason for who, game in self.failures if who == name)
            failed = ", ".join(f"{kind} {n}" for kind, n in sorted(kinds.items()))
            times = self.times[name]
            speed = (f"median {statistics.median(times):.1f} ms, "
                     f"longest {max(times):.1f} ms" if times else "no moves")
            lines.append(f"{name.capitalize()}:      {len(times)} moves, {speed}; "
                         f"failures: {failed or 'none'}")
        for who, game in self.failures[:10]:
            lines.append(f"          opening {game.opening}, {who} as "
                         f"{'White' if game.white == who else 'Black'}: "
                         f"{game.reason}, {game.detail}")
        if len(self.failures) > 10:
            lines.append(f"          and {len(self.failures) - 10} more in games.jsonl")
        return "\n".join(lines)


# Command line

def reply_limit(go, margin, move_limit):
    """How many seconds a reply to this go command may take."""
    kind, _, number = go.partition(" ")
    if kind not in ("movetime", "depth") or not (number.isascii() and number.isdigit()
                                                 and int(number) > 0):
        raise ValueError(f"not a limit: {go!r}. Use 'movetime 100' or 'depth 6'")
    return (int(number) + margin) / 1000 if kind == "movetime" else move_limit


def check_engine(command):
    """Raises ValueError if the engine does not work at all, so that a
    mistyped path is not counted as a lost match."""
    try:
        with EngineProcess(command) as engine:
            engine.wait_until_ready()
    except (OSError, EngineFailure) as error:
        raise ValueError(f"cannot run {command!r}: {error}") from None


def describe(name, player):
    """The settings of a player, as it was named on the command line. The hash
    of each file in its command tells builds at one path apart."""
    program, *rest = shlex.split(player.command)
    files = [shutil.which(program)] + [word for word in rest if Path(word).is_file()]
    return {"name": name} | asdict(player) | {
        "sha256": {file: hashlib.sha256(Path(file).read_bytes()).hexdigest()
                   for file in files}}


def positive(text):
    if int(text) < 1:
        raise argparse.ArgumentTypeError("must be at least 1")
    return int(text)


def parse_arguments(arguments):
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("new", help="command that runs the new engine, or @baseline")
    parser.add_argument("old", help="the engine to compare it with, in the same way")
    parser.add_argument("--go", default="movetime 100",
                        help="limit for each move: 'movetime MS' or 'depth N' "
                             "(default: %(default)s)")
    parser.add_argument("--new-go", help="a different limit for the new engine")
    parser.add_argument("--old-go", help="a different limit for the old engine")
    parser.add_argument("--pairs", type=positive, default=10000,
                        help="stop after this many pairs of games (default: %(default)s)")
    parser.add_argument("--no-sprt", action="store_true",
                        help="play all the pairs instead of stopping early")
    parser.add_argument("--elo0", type=float, default=0.0)
    parser.add_argument("--elo1", type=float, default=10.0,
                        help="test for elo1 against elo0 (default: 10 against 0)")
    parser.add_argument("--at-once", type=positive,
                        default=max(1, min(4, (os.cpu_count() or 2) // 2)),
                        help="games at the same time (default: half of the "
                             "processors, at most 4)")
    parser.add_argument("--margin", type=int, default=50,
                        help="milliseconds a reply may be late (default: %(default)s)")
    parser.add_argument("--move-limit", type=float, default=60,
                        help="seconds for a reply to 'depth N' (default: %(default)s)")
    parser.add_argument("--seed", type=int, default=1, help="for random openings")
    parser.add_argument("--openings", help="file to read openings from instead")
    parser.add_argument("--out", type=Path, help="new folder to save the match in")
    options = parser.parse_args(arguments)
    if options.elo0 >= options.elo1:
        parser.error("elo0 must be below elo1")
    return parser, options


def main(arguments=None):
    parser, options = parse_arguments(arguments)
    try:
        players = {}
        for name, command, go in ((NEW, options.new, options.new_go or options.go),
                                  (OLD, options.old, options.old_go or options.go)):
            if command.startswith("@"):
                command = baselines.command(command[1:])
            check_engine(command)
            players[name] = Player(
                command, go, reply_limit(go, options.margin, options.move_limit))
        openings = (read_openings(options.openings) if options.openings
                    else random_openings(options.seed))
    except (OSError, ValueError) as error:
        parser.error(str(error))

    sprt = None if options.no_sprt else Sprt(options.elo0, options.elo1)
    out = options.out or (Path(__file__).resolve().parents[1] / "matches"
                          / datetime.now().strftime("%Y-%m-%d-%H%M%S"))
    try:
        out.mkdir(parents=True)
    except FileExistsError:
        parser.error(f"{out} already exists")
    (out / "settings.json").write_text(json.dumps({
        "started": datetime.now().isoformat(timespec="seconds"),
        "players": {NEW: describe(options.new, players[NEW]),
                    OLD: describe(options.old, players[OLD])},
        "sprt": sprt and sprt._asdict(), "pairs": options.pairs,
        "at_once": options.at_once, "seed": options.seed,
        "openings": options.openings}, indent=2) + "\n")

    tally = Tally(sprt)
    interrupted = False
    with (open(out / "games.jsonl", "w") as games,
          open(out / "openings.txt", "w") as used,
          closing(play_pairs(players, openings, options.at_once)) as pairs):
        try:
            for pair in pairs:
                tally.add(pair)
                for game in pair:
                    games.write(json.dumps(asdict(game)) + "\n")
                games.flush()
                opening = pair[0].moves[:OPENING_MOVES]
                if options.openings:
                    opening = openings[pair[0].opening]
                used.write(" ".join(opening) + "\n")
                used.flush()
                done = sum(tally.pairs)
                if done % 10 == 0:
                    print(tally.line(), flush=True)
                if tally.verdict() or done == options.pairs:
                    break
        except KeyboardInterrupt:
            interrupted = True

    summary = tally.summary()
    if interrupted:
        summary = "Stopped by hand.\n" + summary
    (out / "summary.txt").write_text(summary + "\n")
    print(f"\n{summary}\nSaved in {out}")
    return 130 if interrupted else 0


if __name__ == "__main__":
    sys.exit(main())
