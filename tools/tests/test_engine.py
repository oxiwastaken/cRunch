import random
import subprocess
import threading
import time
import unittest
from pathlib import Path

from breakthrough import BLACK, WHITE, move_name, moves, play, start, winner

ENGINE = Path(__file__).resolve().parents[2] / "build" / "crunch"
GAMES = 1000
LONGEST_GAME = 208


class Engine:
    """A running engine. It is killed if it is still going after `seconds`,
    so a hang shows up as a missing reply."""

    def __init__(self, *args, seconds=40):
        self.process = subprocess.Popen(
            [ENGINE, *args], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True,
        )
        self.watchdog = threading.Timer(seconds, self.process.kill)
        self.watchdog.start()

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.watchdog.cancel()
        self.process.kill()
        self.process.communicate()

    def send(self, line):
        self.process.stdin.write(line + "\n")
        self.process.stdin.flush()

    def ask(self, line):
        self.send(line)
        reply = self.process.stdout.readline()
        if not reply.endswith("\n"):
            raise AssertionError(f"no reply to {line!r}: crashed or hung")
        return reply.rstrip("\n")

    def read_until(self, *endings):
        text = ""
        while not text.endswith(endings):
            char = self.process.stdout.read(1)
            if not char:
                raise AssertionError(f"output ended after {text!r}")
            text += char
        return text


def run(*args, text=""):
    return subprocess.run(
        [ENGINE, *args], input=text, capture_output=True, text=True, timeout=10
    )


class ProtocolTest(unittest.TestCase):
    def test_starts_and_exits_cleanly(self):
        result = run()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "")

    def test_quit_stops_reading(self):
        result = run(text="perft 1\nquit\nperft 1\n")
        self.assertEqual((result.returncode, result.stdout), (0, "22\n"))

    def test_last_line_needs_no_newline(self):
        self.assertEqual(run(text="perft 1").stdout, "22\n")

    def test_unknown_arguments_fail(self):
        for args in (["dance"], ["play", "red"], ["play", "white", "0"],
                     ["play", "white", "10"], ["play", "white", "2", "x"]):
            with self.subTest(args):
                result = run(*args)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(result.stdout, "")
                self.assertIn("usage", result.stderr)

    def test_games(self):
        """The engine is asked for a move in every position, for both sides,
        with the Python rules as referee. Half of the moves played are random
        instead, so that the games differ."""
        rng = random.Random(3)
        wins = {WHITE: 0, BLACK: 0}
        with Engine() as engine:
            for game in range(GAMES):
                pos, played = start(), []
                timed = rng.randrange(20) if game < 100 else None
                while winner(pos) is None:
                    self.assertLess(len(played), LONGEST_GAME)
                    go = "go movetime 100" if len(played) == timed else "go depth 1"
                    engine.send(" ".join(["position start moves", *played]))
                    reply = engine.ask(go)
                    legal = {f"bestmove {move_name(m)}": m for m in moves(pos)}
                    self.assertIn(reply, legal, f"game {game}: {played}")
                    if rng.random() < 0.5:
                        reply = rng.choice(list(legal))
                    pos = play(pos, legal[reply])
                    played.append(reply.split()[1])
                wins[winner(pos)] += 1
                engine.send(" ".join(["position start moves", *played]))
                self.assertEqual(engine.ask("go depth 1"),
                                 "error the game is over")
            engine.send("quit")
            self.assertEqual(engine.process.wait(), 0)
        self.assertEqual(sum(wins.values()), GAMES)
        self.assertGreater(min(wins.values()), 0, wins)

    def test_time_limits(self):
        # Far more than a busy computer needs, so that only a real bug fails.
        slack = 0.5
        with Engine() as engine:
            for opening in ([], ["d2d3", "e7e6", "d3d4", "e6e5"]):
                engine.send(" ".join(["position start moves", *opening]))
                for ms in (1, 20, 100, 300):
                    with self.subTest(opening=opening, ms=ms):
                        # A busy computer can only make a move slower, so the
                        # best of 3 shows how long the engine itself takes.
                        times = []
                        for _ in range(3):
                            begin = time.perf_counter()
                            reply = engine.ask(f"go movetime {ms}")
                            times.append(time.perf_counter() - begin)
                            self.assertRegex(reply, "^bestmove ")
                        self.assertLess(max(times), ms / 1000 + slack)
                        self.assertLess(min(times), ms / 1000 + 0.05)
                        # Nobody can win this early, so it uses all its time.
                        self.assertGreater(min(times), ms / 1000 * 0.9)

    def test_garbage_never_stops_the_engine(self):
        rng = random.Random(1)
        words = ["position", "start", "moves", "go", "depth", "movetime",
                 "newgame", "a2a3", "a7a6", "a2a9", "0", "-1", "~1",
                 "9" * 30, "é", "\x01", "x" * 5000]
        lines = [" ".join(rng.choices(words, k=rng.randint(0, 6)))
                 for _ in range(3000)]
        # The engine must still work after all of that.
        lines += ["newgame", "perft 1", "quit"]
        result = run(text="\n".join(lines) + "\n")
        self.assertEqual(result.returncode, 0, result.stderr)
        replies = result.stdout.splitlines()
        self.assertEqual(replies.pop(), "22")
        self.assertGreater(len(replies), 2000)
        for reply in replies:
            self.assertRegex(reply, r"^(error .+|bestmove [a-h][1-8][a-h][1-8])$")
            self.assertNotIn("internal", reply)
            self.assertLess(len(reply), 100)


class TerminalTest(unittest.TestCase):
    def test_mistakes_are_asked_again(self):
        result = run("play", text="hello\na2 a3\na2a4\nmoves\nquit\n")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.count("White to move: "), 5)
        self.assertIn("That move is not legal.", result.stdout)

    def test_end_of_input_stops_the_game(self):
        self.assertEqual(run("play", "black").returncode, 0)

    def test_whole_games(self):
        rng = random.Random(2)
        for person, name in ((WHITE, "White"), (BLACK, "Black")) * 10:
            with Engine("play", name.lower(), "2") as engine:
                pos = start()
                while True:
                    text = engine.read_until(f"{name} to move: ", " wins.\n")
                    if "I play " in text:
                        reply = text.split("I play ")[1][:4]
                        pos = play(pos, {move_name(m): m for m in moves(pos)}[reply])
                    if text.endswith("wins.\n"):
                        break
                    self.assertEqual(pos.turn, person)
                    move = rng.choice(moves(pos))
                    pos = play(pos, move)
                    engine.send(move_name(move))
                won = {WHITE: "White", BLACK: "Black"}[winner(pos)]
                self.assertTrue(text.endswith(f"{won} wins.\n"))
                self.assertEqual(engine.process.wait(), 0)


if __name__ == "__main__":
    unittest.main()
