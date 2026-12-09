import numpy as np

from .config import SEED
from .data import read_gold_scores, read_ranks, target_genes
from .ilp import measure_weights, solve
from .measures import CAGC
from .stats import average_precision

REPEATS, FOLDS, RANDOM_SUBSETS = 5, 5, 200


class CrossValidation:
    def __init__(self, net):
        gold, measures, scores, _ = read_gold_scores(net)
        pairs, ranks = read_ranks(net)
        self.measures = [m for m in measures if m != CAGC]
        self.ranks = ranks[self.measures].fillna(np.inf).to_numpy()
        scores = np.where(np.isnan(scores), -np.inf, scores)[:, [m != CAGC for m in measures]]
        order = [np.argsort(-s, kind="mergesort") for s in scores.T]
        y = gold.label.to_numpy()

        genes, rng = np.array(target_genes(gold)), np.random.default_rng(SEED)
        folds = []
        for _ in range(REPEATS):
            shuffled = genes.copy()
            rng.shuffle(shuffled)
            folds += np.array_split(shuffled, FOLDS)

        gold_genes, pair_genes = gold.target.to_numpy(str), pairs.target.to_numpy(str)
        self.test = [np.isin(pair_genes, fold) for fold in folds]
        self.weights = []
        for fold, test in zip(folds, self.test):
            train = ~np.isin(gold_genes, fold)
            auprc = [average_precision(y[o][train[o]]) for o in order]
            self.weights.append(measure_weights((1 / self.ranks[~test]).mean(0), auprc))
        auprc = [average_precision(y[o]) for o in order]
        self.full_weights = measure_weights((1 / self.ranks).mean(0), auprc)


def run_folds(detected, test_folds, weights, lam, rng):
    m = detected.shape[1]
    subsets, gain, coverage = [], [], []
    for test, w in zip(test_folds, weights):
        chosen = solve(detected[~test], lam, w)
        held_out = detected[test]
        detectable = held_out.any(1).sum()
        covered = held_out[:, chosen].any(1).sum()
        draws = np.zeros((m, RANDOM_SUBSETS), dtype=np.float32)
        for b in range(RANDOM_SUBSETS):
            draws[rng.choice(m, len(chosen), replace=False), b] = 1
        random = ((held_out.astype(np.float32) @ draws) > 0).sum(0).mean()
        subsets.append(frozenset(chosen))
        gain.append((covered - random) / detectable)
        coverage.append(covered / detectable)
    return subsets, np.array(gain), np.array(coverage)
