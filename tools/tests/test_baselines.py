import re
import subprocess
import unittest
from unittest import mock

import baselines
from baselines import BASELINES, Engine
from breakthrough import BLACK, WHITE, Position, move_name, moves, play, start, winner
from simple_player import Session, candidates, choose


def position(white, black, turn=WHITE):
    def squares(names):
        return frozenset(("abcdefgh".index(n[0]), int(n[1]) - 1) for n in names.split())
    return Position(8, 8, squares(white), squares(black), turn)


def names(found):
    return " ".join(sorted(move_name(move) for move in found))


class SimplePlayerTest(unittest.TestCase):
    def test_greedy_choices(self):
        for about, pos, expected in (
                ("wins before it captures", position("c7 d4", "b8 e5 h8"),
                 "c7b8 c7c8 c7d8"),
                ("takes the last pawn", position("d4", "e5"), "d4e5"),
                ("captures", position("d4 a2", "c5 e5 h8"), "d4c5 d4e5"),
                ("Black captures", position("c4 e4 h1", "d5", BLACK), "d5c4 d5e4"),
                ("cannot capture straight ahead", position("d4", "d5 h8"),
                 "d4c5 d4e5")):
            with self.subTest(about):
                self.assertEqual(names(candidates("greedy", pos)), expected)
                self.assertEqual(candidates("random", pos), sorted(moves(pos)))

    def test_every_good_move_can_be_chosen(self):
        for style in ("random", "greedy"):
            chosen = {choose(style, start(), [], seed) for seed in range(500)}
            self.assertEqual(chosen, set(moves(start())))

    def test_games_are_legal_and_repeatable(self):
        def game(style, seed):
            session, pos, played = Session(style, seed), start(), []
            while winner(pos) is None:
                session.reply(["position", "start", "moves", *played])
                reply = session.reply(["go", "movetime", "100"])
                legal = {"bestmove " + move_name(m): m for m in moves(pos)}
                self.assertIn(reply, legal)
                pos = play(pos, legal[reply])
                played.append(move_name(legal[reply]))
            session.reply(["position", "start", "moves", *played])
            with self.assertRaisesRegex(ValueError, "over"):
                session.reply(["go", "depth", "1"])
            return played

        for style in ("random", "greedy"):
            games = [game(style, seed) for seed in range(20)]
            self.assertEqual(games, [game(style, seed) for seed in range(20)])
            self.assertEqual(len({tuple(played) for played in games}), 20)

    def test_protocol(self):
        lines = ["", "perft 2", "position start moves a2a3", "perft 1",
                 "position start moves a2a5", "hello", "go depth 0", "go",
                 "newgame", "go depth 3", "quit", "perft 1"]
        result = subprocess.run(baselines.command("random"), shell=True, text=True,
                                input="\n".join(lines), capture_output=True)
        self.assertEqual((result.returncode, result.stderr), (0, ""))
        replies = result.stdout.splitlines()
        self.assertEqual(replies[:3], ["484", "22", "error illegal move: 'a2a5'"])
        self.assertEqual(replies[3:6], ["error unknown command"] * 3)
        self.assertRegex(replies[6], "^bestmove ")
        self.assertEqual(len(replies), 7)


class BaselinesTest(unittest.TestCase):
    def test_engines_are_whole_commits(self):
        # A short hash, a branch or a tag could come to mean something else.
        engines = [b for b in BASELINES.values() if isinstance(b, Engine)]
        for engine in engines:
            self.assertTrue(re.fullmatch("[0-9a-f]{40}", engine.commit))
        self.assertEqual(len({engine.commit for engine in engines}), len(engines))

    def test_unknown_names(self):
        with self.assertRaisesRegex(ValueError, "no baseline 'best'.*random, greedy"):
            baselines.command("best")

    def test_a_missing_commit_is_explained(self):
        missing = {"gone": Engine("0" * 40, "")}
        with (mock.patch.object(baselines, "BASELINES", missing),
              self.assertRaisesRegex(ValueError, "cannot get commit 0000")):
            baselines.build("gone")


if __name__ == "__main__":
    unittest.main()
