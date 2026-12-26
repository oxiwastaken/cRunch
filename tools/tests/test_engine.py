import subprocess
import unittest
from pathlib import Path

ENGINE = Path(__file__).resolve().parents[2] / "build" / "crunch"


class EngineTest(unittest.TestCase):
    def test_starts_and_exits_cleanly(self):
        result = subprocess.run(
            [ENGINE], input="", capture_output=True, text=True, timeout=10
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "cRunch\n")


if __name__ == "__main__":
    unittest.main()
