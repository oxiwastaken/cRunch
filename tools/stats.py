"""How much stronger one engine is than another, from the results of a match.

Everything here works on pairs of games, not on single games. Both games of a
pair start from the same opening with the sides swapped, so their results are
not independent: an opening that favours White usually gives one win each.
Treating them as separate games would give the wrong error rates.

A pair count is a triple: how many pairs the new engine won 0, 1 and 2 games
of. There are no draws. A score is the part of the games won, from 0 to 1.
"""

import math
from typing import NamedTuple

# The score of a pair in which the new engine won 0, 1 or 2 games.
PAIR_SCORES = (0.0, 0.5, 1.0)

# Stands in for a count of 0, so that a result that has not been seen yet
# still counts as possible.
UNSEEN = 1e-3

# Half of the 95% point of the chi-squared distribution with one degree of
# freedom: how far the log-likelihood may drop inside a 95% interval.
DROP_95 = 3.841459 / 2


def score_from_elo(elo):
    return 1 / (1 + 10 ** (-elo / 400))


def elo_from_score(score):
    if score <= 0:
        return -math.inf
    if score >= 1:
        return math.inf
    return 400 * math.log10(score / (1 - score))


def match_score(pairs):
    return (pairs[1] / 2 + pairs[2]) / sum(pairs)


def likelihood_drop(pairs, score):
    """How much less likely the results are, as a difference of logarithms, if
    the real score is `score` than if it is the one that fits them best.

    The chances of the three pair results are not known, only their mean under
    the hypothesis, so this uses the chances that fit the results best among
    those with that mean. They are seen[i] / (1 + t * gap[i]), where gap[i] is
    PAIR_SCORES[i] - score, and t is such that the mean comes out right. That
    makes t the root of a quadratic.
    """
    counts = [max(n, UNSEEN) for n in pairs]
    total = sum(counts)
    seen = [n / total for n in counts]
    low, middle, high = gaps = [s - score for s in PAIR_SCORES]

    # a*t^2 + b*t + c = 0
    a = low * middle * high
    b = (seen[0] * low * (middle + high) + seen[1] * middle * (low + high)
         + seen[2] * high * (low + middle))
    c = sum(p * gap for p, gap in zip(seen, gaps))
    # Adding numbers of the same sign keeps this accurate when a is near 0.
    q = -(b + math.copysign(math.sqrt(max(b * b - 4 * a * c, 0)), b)) / 2
    roots = [c / q] + ([q / a] if a else [])
    # Only one root gives three chances that are all above 0.
    t = next(t for t in roots if all(1 + t * gap > 0 for gap in gaps))
    return sum(n * math.log1p(t * gap) for n, gap in zip(counts, gaps))


class Elo(NamedTuple):
    estimate: float
    low: float
    high: float


def elo_difference(pairs):
    """The Elo difference and its 95% interval. An end is infinite if the
    results put no limit on that side, such as when every game was won.

    After a test that stopped early, the estimate is too far from 0 on
    average, because such a test tends to stop on a lucky streak.
    """
    if not sum(pairs):
        return Elo(0.0, -math.inf, math.inf)
    score = match_score(pairs)

    def end(edge):
        """The furthest score towards edge that is still inside."""
        if likelihood_drop(pairs, edge) < DROP_95:
            return edge
        inside, outside = score, edge
        for _ in range(50):
            middle = (inside + outside) / 2
            if likelihood_drop(pairs, middle) < DROP_95:
                inside = middle
            else:
                outside = middle
        return inside

    tiny = 1e-9
    low, high = end(tiny), end(1 - tiny)
    return Elo(elo_from_score(score),
               -math.inf if low == tiny else elo_from_score(low),
               math.inf if high == 1 - tiny else elo_from_score(high))


class Sprt(NamedTuple):
    """A sequential test of whether the new engine is elo1 stronger, against
    only elo0. It can be looked at after every pair, and stops as soon as the
    results are clear enough.

    false_pass is the chance of passing an engine that is only elo0 stronger,
    and false_fail of failing one that is elo1 stronger. In between, either
    answer can come out.
    """
    elo0: float = 0.0
    elo1: float = 10.0
    false_pass: float = 0.05
    false_fail: float = 0.05

    @property
    def lower(self):
        return math.log(self.false_fail / (1 - self.false_pass))

    @property
    def upper(self):
        return math.log((1 - self.false_fail) / self.false_pass)

    def llr(self, pairs):
        """Above 0 if the results fit elo1 better than elo0."""
        return (likelihood_drop(pairs, score_from_elo(self.elo0))
                - likelihood_drop(pairs, score_from_elo(self.elo1)))

    def verdict(self, pairs):
        """"pass", "fail", or None if more pairs are needed."""
        llr = self.llr(pairs)
        if llr >= self.upper:
            return "pass"
        if llr <= self.lower:
            return "fail"
        return None
