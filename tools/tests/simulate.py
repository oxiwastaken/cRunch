"""Makes up match results between engines whose real difference is known."""

import random

from stats import Sprt, score_from_elo


def pair_chances(elo, split):
    """The chances of winning 0, 1 and 2 games of a pair. split is the chance
    of one win each, which depends on how much the openings decide."""
    both = score_from_elo(elo) - split / 2
    return 1 - split - both, split, both


def simulate_pairs(rng, elo, split, count):
    drawn = rng.choices((0, 1, 2), pair_chances(elo, split), k=count)
    return [drawn.count(won) for won in (0, 1, 2)]


def simulate_test(rng, elo, split, sprt=Sprt()):
    """Runs a whole sequential test. Returns the verdict and the pairs used."""
    pairs = [0, 0, 0]
    chances = pair_chances(elo, split)
    while True:
        for won in rng.choices((0, 1, 2), chances, k=100):
            pairs[won] += 1
            verdict = sprt.verdict(pairs)
            if verdict:
                return verdict, sum(pairs)


def pass_rate(job):
    """Takes one tuple, so that several processes can share the work."""
    seed, elo, split, tests = job
    rng = random.Random(seed)
    return sum(simulate_test(rng, elo, split)[0] == "pass"
               for _ in range(tests)) / tests
