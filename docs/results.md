# Match results

Each opening is four random moves and is played twice, with the sides swapped.
The sequential test compares a gain of 0 Elo with one of 10 Elo, with 5% error
rates. Matches are played with `tools/match.py` unless stated otherwise.

## Move ordering

The search tries winning moves first, then captures, then the best move of an
earlier depth. The opponent is the version before that, commit `b2b478f`.
Both had 100 ms for each move, with 4 games at once.

| Version | Won | Lost | Elo (95% interval) | Test |
|---|---|---|---|---|
| First version | 120 | 184 | -74 (-115 to -34) | not passed |
| Equal moves chosen as before | 180 | 82 | +137 (+98 to +177) | passed |

The first version looked about 1.3 moves further ahead but lost. When several
moves had the same score, it played the first one it had tried, which was
usually the best move of an earlier depth. The second version plays the one
that comes first in the list of moves, whatever order they are tried in.

- The first version was tested with a simpler script, which ended after 9
  minutes without a verdict.
- The Elo gain of the second version is a little too high, because the test
  stops as soon as the result is clear.
- Neither side crashed, played an illegal move or was late. The longest move of
  the second version took 103.4 ms.
- The older version against itself won 61 and lost 59 games, and 55 of the 60
  pairs were split.

## Baselines

The opponents in `tools/baselines.py`, each against the one before it. 50 pairs
of games with 100 ms for each move, without stopping early.

| Engine | Against | Won | Lost | Elo (95% interval) |
|---|---|---|---|---|
| `@greedy` | `@random` | 100 | 0 | above +562 |
| `@plain` | `@greedy` | 100 | 0 | above +562 |
| `@table` | `@plain` | 79 | 21 | +230 (+165 to +308) |
| `@ordering` | `@table` | 180 | 82 | +137 (+98 to +177) |

- `@plain` always looks 4 moves ahead, so it used only about 7 of its 100 ms.
- The last line is the match under "Move ordering", which did stop early.
- No engine crashed, played an illegal move or was late.
