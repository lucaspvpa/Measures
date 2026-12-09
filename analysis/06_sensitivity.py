from itertools import combinations

import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from common.config import LAMBDA, NETWORKS, network_parser
from common.cv import CrossValidation, run_folds
from common.data import read_ranks
from common.ilp import solve
from common.measures import LABELS

CORE = 0.8


def cross_validate(n, cv):
    rng = np.random.default_rng(1000 + n)
    return run_folds(cv.ranks <= n, cv.test, cv.weights, LAMBDA, rng)[:2]


def describe(n, net, cv, ranks, subsets, gain):
    hits = ranks <= n
    count, recall = hits.sum(axis=1), hits.mean()
    reference = (ranks <= net.top_n).mean()
    detected = cv.ranks <= n
    chosen = solve(detected, LAMBDA, cv.full_weights)
    covered, detectable = detected[:, chosen].any(1).sum(), detected.any(1).sum()
    frequency = pd.Series({m: np.mean([j in s for s in subsets]) for j, m in enumerate(cv.measures)})
    core = frequency[frequency >= CORE].sort_values(ascending=False)
    row = {
        "n": n,
        "percent_candidates": round(100 * n / net.n_tfs, 1),
        "detected": int((count > 0).sum()),
        "missed": int((count == 0).sum()),
        "all_measures": int((count == ranks.shape[1]).sum()),
        "single_measure": int((count == 1).sum()),
        "recall_rho": round(recall.rank().corr(reference.rank()), 3),
        "top5_recall": ", ".join(LABELS[m] for m in recall.sort_values(ascending=False).index[:5]),
        "ilp_k": len(chosen),
        "ilp_coverage": f"{covered}/{detectable} ({100 * covered / detectable:.1f}%)",
        "ilp_measures": ", ".join(sorted(LABELS[cv.measures[j]] for j in chosen)),
        "cv_gain": f"{gain.mean():.3f} ± {gain.std(ddof=1) / np.sqrt(len(gain)):.3f}",
        "cv_k": round(np.mean([len(s) for s in subsets]), 1),
        "cv_jaccard": round(np.mean([len(a & b) / len(a | b) for a, b in combinations(subsets, 2)]), 2),
        "core_size": len(core),
        "core": ", ".join(f"{LABELS[m]} ({v:.0%})" for m, v in core.items()),
    }
    return row, frequency.rename(f"n={n}")


def main():
    parser = network_parser()
    parser.add_argument("--n", type=int, nargs="+")
    args = parser.parse_args()
    net = NETWORKS[args.network]
    cutoffs = args.n or net.sensitivity
    cv, ranks = CrossValidation(net), read_ranks(net)[1]
    folds = Parallel(n_jobs=args.jobs)(delayed(cross_validate)(n, cv) for n in cutoffs)
    rows, frequency = zip(*(describe(n, net, cv, ranks, *fold) for n, fold in zip(cutoffs, folds)))
    table = pd.DataFrame(rows)
    table.to_csv(net.results / "sensitivity.csv", index=False)
    frequency = pd.concat(frequency, axis=1).rename(index=LABELS)
    frequency.to_csv(net.results / "selection_frequency.csv", index_label="measure")
    print(table.T.to_string())


if __name__ == "__main__":
    main()
