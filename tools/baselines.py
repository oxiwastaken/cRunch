"""Opponents that never change, to compare engines with.

    python tools/baselines.py           list them
    python tools/baselines.py --build   build all that are not built yet
    python tools/match.py build/crunch @greedy

An older engine is kept as the commit it was in, and is built from that when it
is needed. Never change the commit of a baseline, or results from before and
after cannot be compared: add a new one instead.
"""

import argparse
import io
import os
import shlex
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path
from typing import NamedTuple

ROOT = Path(__file__).resolve().parents[1]
BUILT = ROOT / "build" / "baselines"


class Player(NamedTuple):
    """A style of simple_player.py."""
    style: str
    about: str


class Engine(NamedTuple):
    commit: str
    about: str


# From weakest to strongest.
BASELINES = {
    "random": Player("random", "any legal move"),
    "greedy": Player("greedy", "wins or captures if it can, otherwise any move"),
    "plain": Engine("bb49920135fe5dd4b2e41a55b98970314dd542c5",
                    "plain search, always 4 moves ahead when given a time"),
    "table": Engine("b2b478f6c07d835c4f0813af7824bf40bd673cfe",
                    "alpha-beta with time control and a table of positions"),
    "ordering": Engine("58dd38d3842a00edffbb4bb7c60c8b98c298b0a5",
                       "the same, trying good moves first"),
}


def program(name):
    """Where the engine of a baseline is built. The commit is in the name, so
    an engine built from another one is never used by mistake."""
    return BUILT / f"{name}-{BASELINES[name].commit[:12]}"


def build(name):
    """Builds an engine if it is not there yet, and returns its path. Raises
    ValueError if that fails."""
    path = program(name)
    if path.exists():
        return path
    commit = BASELINES[name].commit
    source = subprocess.run(
        ["git", "archive", commit, "engine/src"], cwd=ROOT, capture_output=True)
    if source.returncode:
        raise ValueError(f"cannot get commit {commit} of {name}, which needs the "
                         f"whole history: {source.stderr.decode().strip()}")
    BUILT.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=BUILT) as folder:
        with tarfile.open(fileobj=io.BytesIO(source.stdout)) as archive:
            archive.extractall(folder, filter="data")
        # The same options as in the Makefile, for a fair comparison.
        result = subprocess.run(
            [os.environ.get("MLTON", "mlton"), "-codegen", "c", "-output",
             "engine-built", "engine/src/main.mlb"],
            cwd=folder, capture_output=True, text=True)
        if result.returncode:
            raise ValueError(f"cannot build {name}:\n{result.stderr or result.stdout}")
        # Moved into place when finished, so a half-built one is never used.
        os.replace(Path(folder) / "engine-built", path)
    return path


def command(name):
    """The command line that runs a baseline, which is built if needed."""
    if name not in BASELINES:
        raise ValueError(f"no baseline {name!r}. There are: {', '.join(BASELINES)}")
    baseline = BASELINES[name]
    if isinstance(baseline, Player):
        return shlex.join([sys.executable, str(ROOT / "tools" / "simple_player.py"),
                           baseline.style])
    return shlex.quote(str(build(name)))


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--build", action="store_true", help="build all the engines")
    options = parser.parse_args()
    for name, baseline in BASELINES.items():
        state = ""
        if isinstance(baseline, Engine):
            try:
                if options.build:
                    build(name)
            except (OSError, ValueError) as error:
                sys.exit(str(error))
            state = f" [{baseline.commit[:7]}, " + (
                "built]" if program(name).exists() else "not built]")
        print(f"@{name:<10}{baseline.about}{state}")


if __name__ == "__main__":
    main()
