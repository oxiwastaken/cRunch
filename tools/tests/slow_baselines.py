"""Builds every engine of the baselines afresh. Too slow for every run: use
`make test-slow`."""

import tempfile
import unittest
from pathlib import Path
from unittest import mock

import baselines
from baselines import BASELINES, Engine
from breakthrough import move_name, moves, start
from engine_process import EngineProcess


class BuildTest(unittest.TestCase):
    def test_engines_can_be_built(self):
        with (tempfile.TemporaryDirectory() as folder,
              mock.patch.object(baselines, "BUILT", Path(folder) / "built")):
            for name in [n for n, b in BASELINES.items() if isinstance(b, Engine)]:
                with (self.subTest(name),
                      EngineProcess(baselines.command(name)) as engine):
                    self.assertEqual(engine.ask("perft 4", 10)[0], "256036")
                    engine.send("position start")
                    reply, _ = engine.ask("go movetime 100", 10)
                    self.assertIn(reply, {"bestmove " + move_name(m)
                                          for m in moves(start())})
            # Nothing is left over from building.
            self.assertEqual(len(list((Path(folder) / "built").iterdir())), 3)


if __name__ == "__main__":
    unittest.main()
