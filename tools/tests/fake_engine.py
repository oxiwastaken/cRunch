"""An engine that plays the first legal move, except that it can be told to
fail at its third move. Run as a program by the match tests."""

import sys
import time

from breakthrough import move_name, moves, play, start

fault = sys.argv[1] if len(sys.argv) > 1 else "none"
pos, asked = start(), 0

if fault == "startup":
    sys.exit("cannot start")
elif fault == "slow start":
    time.sleep(0.6)

for line in sys.stdin:
    words = line.split()
    if words[0] == "perft":
        print(len(moves(start())), flush=True)
    elif words[0] == "position":
        pos = start()
        for name in words[3:]:
            pos = play(pos, {move_name(m): m for m in moves(pos)}[name])
    elif words[0] == "go":
        asked += 1
        best = "bestmove " + move_name(min(moves(pos)))
        if asked == 3:
            if fault == "crash":
                sys.exit("something broke")
            elif fault == "hang":
                time.sleep(60)
            elif fault == "late":
                time.sleep(0.6)
            elif fault == "illegal":
                best = "bestmove a1a8"
            elif fault == "nonsense":
                best = "\xff\x00 what?"
            elif fault == "endless":
                while True:
                    sys.stdout.write("x" * 1000)
        print(best, flush=True)
