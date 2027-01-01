import contextlib
import io
import itertools
import json
import shlex
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path
from unittest import mock

import match
from breakthrough import WHITE, winner
from engine_process import EngineFailure, EngineProcess
from match import (NEW, OLD, Game, Player, Tally, play_game, play_pairs,
                   position_after, random_openings, read_openings, reply_limit)
from stats import Sprt

TOOLS = Path(__file__).resolve().parents[1]
CRUNCH = shlex.quote(str(TOOLS.parent / "build" / "crunch"))


def fake(fault="none"):
    """A command for fake_engine.py, which needs the rules from tools/."""
    run = (f"import sys, runpy; sys.path.insert(0, {str(TOOLS)!r}); "
           f"sys.argv = ['fake', {fault!r}]; "
           f"runpy.run_path({str(TOOLS / 'tests' / 'fake_engine.py')!r})")
    return shlex.join([sys.executable, "-c", run])


def player(command, go="depth 1", seconds=5.0):
    return Player(command, go, seconds)


def take(count, seed=1):
    return list(itertools.islice(random_openings(seed), count))


class OpeningsTest(unittest.TestCase):
    def write(self, text):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        path = Path(folder.name) / "openings.txt"
        path.write_text(text)
        return path

    def test_random_openings(self):
        openings = take(500)
        self.assertEqual(openings, take(500))
        self.assertNotEqual(openings, take(500, seed=2))
        self.assertEqual({len(names) for names in openings}, {4})
        self.assertEqual(len({position_after(names) for names in openings}), 500)

    def test_saved_openings_can_be_read(self):
        openings = take(20)
        text = "\n\n".join(" ".join(names) for names in openings)
        self.assertEqual(read_openings(self.write(text)), openings)

    def test_bad_files(self):
        win = "a2a3 h7h6 a3a4 h6h5 a4a5 h5h4 a5b6 h4h3 b6a7 h3g2 a7b8"
        for text, problem in (("", "no openings"),
                              ("a2a3\na2a5", "line 2: move 1, a2a5"),
                              ("a2a3 a7a6\n\nhello", "line 3"),
                              (win, "already over"),
                              ("a2a3 a7a6 b2b3\nb2b3 a7a6 a2a3", "line 1")):
            with self.subTest(text), self.assertRaisesRegex(ValueError, problem):
                read_openings(self.write(text))


class GameTest(unittest.TestCase):
    def play(self, new, old, white=NEW, seconds=5.0):
        return play_game({NEW: player(new, seconds=seconds),
                          OLD: player(old, seconds=seconds)},
                         7, take(1)[0], white, threading.Event())

    def test_a_whole_game(self):
        for white in (NEW, OLD):
            with self.subTest(white=white):
                game = self.play(fake(), fake(), white)
                self.assertEqual((game.reason, game.opening), ("finished", 7))
                self.assertEqual(game.moves[:4], take(1)[0])
                won = winner(position_after(game.moves))
                self.assertEqual(game.winner == white, won == WHITE)
                self.assertEqual(len(game.times[NEW]) + len(game.times[OLD]),
                                 len(game.moves) - 4)

    def test_failures_lose_the_game(self):
        for fault, reason, detail in (
                ("crash", "crash", "something broke"),
                ("hang", "timeout", "no reply"),
                ("late", "timeout", "no reply"),
                ("illegal", "illegal", "a1a8"),
                ("nonsense", "illegal", "what"),
                ("endless", "illegal", "endless"),
                ("startup", "crash", "cannot start")):
            for failing, other, white in ((NEW, OLD, NEW), (OLD, NEW, NEW)):
                with self.subTest(fault, failing=failing):
                    commands = {failing: fake(fault), other: fake()}
                    game = self.play(commands[NEW], commands[OLD], white,
                                     seconds=0.3)
                    self.assertEqual((game.winner, game.reason), (other, reason),
                                     game.detail)
                    self.assertIn(detail, game.detail)
                    # The moves before the failure are still saved.
                    self.assertGreaterEqual(len(game.moves), 4)
                    position_after(game.moves)

    def test_starting_up_is_not_thinking_time(self):
        for new, old in (("slow start", "none"), ("none", "slow start")):
            with self.subTest(new=new, old=old):
                game = self.play(fake(new), fake(old), seconds=0.3)
                self.assertEqual(game.reason, "finished", game.detail)

    def test_a_reply_that_is_only_just_late(self):
        # The reply is there to read, but the clock has passed the limit.
        with EngineProcess(CRUNCH) as engine:
            with (mock.patch("engine_process.time.perf_counter",
                             side_effect=[0, 0, 5.001]),
                  self.assertRaisesRegex(EngineFailure, "after 5001 ms")):
                engine.ask("perft 1", 5)

    def test_limits(self):
        self.assertAlmostEqual(reply_limit("movetime 100", 50, 60), 0.15)
        self.assertEqual(reply_limit("depth 6", 50, 60), 60)
        for go in ("movetime", "depth 0", "movetime -5", "depth x", "nodes 5", ""):
            with self.subTest(go), self.assertRaises(ValueError):
                reply_limit(go, 50, 60)


class PairsTest(unittest.TestCase):
    def test_an_engine_against_itself_is_exactly_even(self):
        # At a fixed depth it plays the same both times, so the same side wins.
        players = dict.fromkeys((NEW, OLD), player(CRUNCH, "depth 2"))
        tally = Tally()
        for pair in play_pairs(players, take(40), 4):
            self.assertEqual(pair[0].moves, pair[1].moves)
            tally.add(pair)
        self.assertEqual(tally.pairs, [0, 40, 0])
        self.assertEqual(tally.failures, [])

    def test_order_does_not_depend_on_how_long_games_take(self):
        def slow_first(players, number, opening, white, stop):
            stop.wait(0.3 if number % 4 == 0 else 0)
            return Game(number, white, NEW, "finished", "", opening)

        with mock.patch.object(match, "play_game", slow_first):
            pairs = list(play_pairs({}, take(12), 4))
        self.assertEqual([pair[0].opening for pair in pairs], list(range(12)))
        self.assertEqual({(a.white, b.white) for a, b in pairs}, {(NEW, OLD)})

    def test_closing_does_not_wait_for_long_games(self):
        def long_after_first(players, number, opening, white, stop):
            stop.wait(20 if number else 0)
            return Game(number, white, NEW, "finished", "", opening)

        with mock.patch.object(match, "play_game", long_after_first):
            pairs = play_pairs({}, random_openings(1), 2)
            next(pairs)
            begin = time.perf_counter()
            pairs.close()
        self.assertLess(time.perf_counter() - begin, 5)

    def test_closing_ends_the_engines(self):
        before = threading.active_count()
        players = dict.fromkeys((NEW, OLD), player(CRUNCH, "movetime 5"))
        pairs = play_pairs(players, random_openings(1), 2)
        next(pairs)
        pairs.close()
        self.assertEqual(threading.active_count(), before)


class TallyTest(unittest.TestCase):
    def test_counts(self):
        tally = Tally(Sprt())
        self.assertIn("No pairs", tally.summary())
        tally.add([Game(0, NEW, NEW, "finished", "", [], {NEW: [5.0], OLD: [9.0]}),
                   Game(0, OLD, NEW, "crash", "exit code 1", [])])
        tally.add([Game(1, NEW, OLD, "finished", "", []),
                   Game(1, OLD, OLD, "timeout", "too slow", [])])
        tally.add([Game(2, NEW, NEW, "finished", "", []),
                   Game(2, OLD, OLD, "finished", "", [])])
        self.assertEqual(tally.pairs, [1, 1, 1])
        self.assertEqual((tally.won(NEW), tally.won(OLD)), (3, 3))
        self.assertEqual(tally.wins[NEW, "White"], 2)
        self.assertEqual(tally.wins[OLD, "White"], 2)
        self.assertEqual([who for who, _ in tally.failures], [OLD, NEW])
        text = tally.summary()
        for part in ("failures: crash 1", "failures: timeout 1", "exit code 1",
                     "longest 9.0 ms", "undecided"):
            self.assertIn(part, text)


class CommandTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.out = Path(folder.name) / "match"

    def run_match(self, *arguments):
        with contextlib.redirect_stdout(io.StringIO()) as output:
            code = match.main([*arguments, "--out", str(self.out)])
        self.assertEqual(code, 0)
        return output.getvalue()

    def games(self):
        return [json.loads(line) for line
                in (self.out / "games.jsonl").read_text().splitlines()]

    def test_a_stronger_engine_passes(self):
        output = self.run_match(CRUNCH, CRUNCH, "--new-go", "depth 4",
                                "--old-go", "depth 1", "--pairs", "400")
        self.assertIn("pass", output)
        games = self.games()
        # It stopped early, at the end of a pair.
        self.assertLess(len(games), 800)
        self.assertEqual(len(games) % 2, 0)
        for game in games:
            self.assertEqual(game["reason"], "finished")
            won = winner(position_after(game["moves"]))
            self.assertEqual(game["winner"] == game["white"], won == WHITE)
        openings = read_openings(self.out / "openings.txt")
        self.assertEqual(openings, take(len(games) // 2))
        self.assertIn("pass", (self.out / "summary.txt").read_text())
        settings = json.loads((self.out / "settings.json").read_text())
        self.assertEqual(settings["players"]["new"]["go"], "depth 4")
        hashes = settings["players"]["old"]["sha256"]
        self.assertEqual([len(h) for h in hashes.values()], [64])

    def test_baselines(self):
        output = self.run_match("@greedy", "@random", "--no-sprt", "--pairs", "20")
        self.assertIn("failures: none", output)
        self.assertGreater(sum(g["winner"] == NEW for g in self.games()), 30)
        player = json.loads((self.out / "settings.json").read_text())["players"][NEW]
        self.assertEqual(player["name"], "@greedy")
        self.assertTrue(any("simple_player" in file for file in player["sha256"]))

    def test_saved_openings_can_be_played_again(self):
        openings = self.out.parent / "openings.txt"
        openings.write_text("a2a3 b7b6\nc2c3 d7d6 e2e3\n")
        self.run_match(CRUNCH, CRUNCH, "--go", "depth 1", "--no-sprt",
                       "--openings", str(openings))
        self.assertEqual((self.out / "openings.txt").read_text(),
                         openings.read_text())
        self.assertEqual(len(self.games()), 4)

    def test_mistakes_are_not_lost_games(self):
        for arguments, problem in (
                (["no-such-engine", CRUNCH], "cannot run"),
                ([CRUNCH, "@best"], "no baseline 'best'"),
                ([fake("startup"), CRUNCH], "cannot start"),
                ([CRUNCH, CRUNCH, "--go", "fast"], "not a limit"),
                ([CRUNCH, CRUNCH, "--pairs", "0"], "at least 1"),
                ([CRUNCH, CRUNCH, "--elo1", "0"], "below"),
                ([CRUNCH, CRUNCH, "--openings", "nowhere"], "nowhere")):
            with self.subTest(arguments):
                errors = io.StringIO()
                with (contextlib.redirect_stderr(errors),
                      self.assertRaises(SystemExit) as caught):
                    match.main([*arguments, "--out", str(self.out)])
                self.assertEqual(caught.exception.code, 2)
                self.assertIn(problem, errors.getvalue())
                self.assertFalse(self.out.exists())

    def test_an_earlier_match_is_never_overwritten(self):
        self.out.mkdir()
        with (contextlib.redirect_stderr(io.StringIO()) as errors,
              self.assertRaises(SystemExit)):
            match.main([CRUNCH, CRUNCH, "--out", str(self.out)])
        self.assertIn("already exists", errors.getvalue())


if __name__ == "__main__":
    unittest.main()
