import numpy as np
import pandas as pd
from joblib import Parallel, delayed
from scipy.stats import rankdata

from common.config import NETWORKS, SEED, network_parser
from common.data import (
    gold_standard,
    mask_self_pairs,
    read_gold_scores,
    read_matrix,
    read_performance,
    score_files,
    strength,
    target_genes,
)
from common.ilp import selected_measures
from common.measures import CAGC
from common.stats import roc_pr

METRICS = ["AUROC", "AUPRC", "MRR", "coverage"]
BOOTSTRAP = 1000


def load(name, path, net, targets):
    matrix = read_matrix(path).reindex(index=net.tfs, columns=targets)
    matrix = strength(matrix.fillna(0) if name == CAGC else matrix, name)
    self_pairs = mask_self_pairs(pd.DataFrame(0.0, matrix.index, matrix.columns)).isna().to_numpy()
    values = np.where(np.isnan(matrix), -np.inf, matrix)
    by_gene = np.where(self_pairs, np.nan, values)
    by_gene = pd.DataFrame(by_gene).rank(axis=0, method="average", ascending=False).to_numpy()
    overall = rankdata(-np.where(self_pairs, -np.inf, values).ravel()).reshape(values.shape)
    return overall, by_gene


def evaluate(scores, ranks, y, gene, counts, top_n):
    scores = np.where(np.isnan(scores), -np.inf, scores)
    order = np.argsort(-scores, kind="mergesort")
    ordered = scores[order]
    last = np.r_[ordered[1:] != ordered[:-1], True]
    y_sorted, gene_sorted = y[order], gene[order]
    ranks, positive_gene = ranks[y == 1], gene[y == 1]
    samples = np.empty((len(counts), 4))
    for b, count in enumerate(counts):
        weight = count[positive_gene]
        samples[b, :2] = roc_pr(y_sorted, count[gene_sorted], last)
        samples[b, 2:] = (weight / ranks).sum() / weight.sum(), (weight * (ranks <= top_n)).sum() / weight.sum()
    auroc, auprc = roc_pr(y_sorted, np.ones_like(y_sorted), last)
    return [auroc, auprc, (1 / ranks).mean(), (ranks <= top_n).sum()], samples


def main():
    parser = network_parser()
    parser.set_defaults(jobs=4)
    args = parser.parse_args()
    net = NETWORKS[args.network]
    gold, files = gold_standard(net), score_files(net)["measure"]
    targets = target_genes(gold)
    loaded = Parallel(n_jobs=args.jobs)(delayed(load)(m, path, net, targets) for m, path in files.items())
    loaded = dict(zip(files, loaded))

    y = gold.label.to_numpy(float)
    gene = gold.target.map({g: i for i, g in enumerate(targets)}).to_numpy()
    tf = gold.TF.map({t: i for i, t in enumerate(net.tfs)}).to_numpy()
    rng = np.random.default_rng(SEED)
    n = len(targets)
    counts = [np.bincount(rng.integers(0, n, n), minlength=n).astype(float) for _ in range(BOOTSTRAP)]

    _, names, scores, ranks = read_gold_scores(net)
    performance = read_performance(net)
    best = {metric: performance[metric].idxmax() for metric in METRICS}
    single = {}
    for m in set(best.values()):
        j = names.index(m)
        single[m] = evaluate(scores[:, j], ranks[:, j].astype(float), y, gene, counts, net.top_n)

    selected = selected_measures(net)
    groups = {"all measures": list(files), "without CAGC": [m for m in files if m != CAGC], "ILP subset": selected}
    rows = []
    for kind, label in enumerate(("global", "per gene")):
        for group, members in groups.items():
            consensus = -np.mean([loaded[m][kind] for m in members], axis=0)
            table = mask_self_pairs(pd.DataFrame(consensus, net.tfs, targets))
            positions = table.rank(axis=0, method="min", ascending=False).to_numpy()
            values, samples = evaluate(table.to_numpy()[tf, gene], positions[tf, gene], y, gene, counts, net.top_n)
            row = {"consensus": label, "measures": group}
            for k, metric in enumerate(METRICS):
                difference = samples[:, k] - single[best[metric]][1][:, k]
                low, high = np.percentile(difference, [2.5, 97.5])
                row |= {metric: values[k], f"{metric}_best_measure": best[metric]}
                row |= {f"{metric}_difference_low": low, f"{metric}_difference_high": high}
            rows.append(row)
    table = pd.DataFrame(rows)
    table.to_csv(net.results / "consensus.csv", index=False)
    print(table[["consensus", "measures", *METRICS]].round(4).to_string(index=False))


if __name__ == "__main__":
    main()
