import numpy as np
import pandas as pd
from scipy.stats import spearmanr

from common.config import NETWORKS, RESULTS, SEED
from common.data import read_performance, read_ranks
from common.ilp import selected_measures
from common.measures import CAGC, LABELS
from common.stats import jaccard

BOOTSTRAP, PERMUTATIONS = 2000, 10000


def substitute(detected, genes, chosen, removed, added, rng):
    before = detected[chosen].any(axis=1).to_numpy()
    after = detected[[m for m in chosen if m != removed] + [added]].any(axis=1).to_numpy()
    table = pd.DataFrame({"change": after.astype(int) - before, "detectable": detected.any(axis=1).to_numpy()})
    by_gene = table.groupby(genes).sum()
    change, detectable = by_gene.change.to_numpy(float), by_gene.detectable.to_numpy(float)
    sample = rng.integers(0, len(change), (BOOTSTRAP, len(change)))
    low, high = np.percentile(100 * change[sample].sum(1) / detectable[sample].sum(1), [2.5, 97.5])
    moved = change[change != 0]
    flips = rng.choice([-1, 1], (PERMUTATIONS, len(moved))) @ moved
    return {
        "removed": LABELS[removed],
        "added": LABELS[added],
        "covered_before": before.sum(),
        "covered_after": after.sum(),
        "gained": (after & ~before).sum(),
        "lost": (before & ~after).sum(),
        "difference_points": 100 * change.sum() / detectable.sum(),
        "low": low,
        "high": high,
        "p": ((np.abs(flips) >= abs(moved.sum())).sum() + 1) / (PERMUTATIONS + 1),
    }


def metric_correlations():
    rows = []
    for net in NETWORKS.values():
        table = read_performance(net)
        for metric in ("coverage", "AUROC", "AUPRC", "per_gene_AUPRC"):
            rho, p = spearmanr(table.MRR, table[metric])
            kept = table.drop(CAGC)
            rho38, p38 = spearmanr(kept.MRR, kept[metric])
            row = {"network": net.title, "pair": f"MRR x {metric}", "rho": rho, "p": p}
            rows.append(row | {"rho_without_CAGC": rho38, "p_without_CAGC": p38})
    return pd.DataFrame(rows)


def main():
    ecoli, insilico = NETWORKS["ecoli"], NETWORKS["insilico"]
    pairs, ranks = read_ranks(insilico)
    detected = {"insilico": ranks.drop(columns=CAGC) <= insilico.top_n}
    measures = list(detected["insilico"].columns)
    detected["ecoli"] = read_ranks(ecoli)[1][measures] <= ecoli.top_n
    similarity = {k: pd.DataFrame(jaccard(d), measures, measures) for k, d in detected.items()}
    chosen = selected_measures(insilico)
    reference = [m for m in measures if m in set(selected_measures(ecoli))]
    only_insilico = [m for m in chosen if m not in reference]
    only_ecoli = [m for m in reference if m not in chosen]

    rng, genes, data = np.random.default_rng(SEED), pairs.target.to_numpy(), detected["insilico"]

    def swap(removed, added):
        row = substitute(data, genes, chosen, removed, added, rng)
        return row | {f"jaccard_{k}": s.loc[removed, added] for k, s in similarity.items()}

    swaps = pd.DataFrame([swap(a, b) for a in only_insilico for b in only_ecoli])
    swaps = swaps.sort_values("jaccard_insilico", ascending=False)
    best = []
    for removed in chosen:
        rest = [m for m in chosen if m != removed]
        others = [m for m in measures if m not in chosen]
        best.append(swap(removed, max(others, key=lambda m: data[rest + [m]].any(axis=1).sum())))

    folder = RESULTS / "comparison"
    swaps.to_csv(folder / "substitutions.csv", index=False)
    pd.DataFrame(best).to_csv(folder / "best_substitutes.csv", index=False)
    metric_correlations().to_csv(folder / "metric_correlation.csv", index=False)
    print(swaps.round(4).to_string(index=False))
    print(pd.DataFrame(best).round(4).to_string(index=False))
    print(metric_correlations().round(4).to_string(index=False))


if __name__ == "__main__":
    main()
