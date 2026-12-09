import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from common.config import ALPHA, NETWORKS, SEED, network_parser
from common.data import gold_standard, lookup, mask_self_pairs, read_matrix, score_files, strength, target_genes
from common.measures import LABELS, TESTS
from common.plots import GRID, NAVY, plt, save, use_style
from common.stats import auroc, benjamini_hochberg, clr_pvalue, clr_score

RED = "#c8553d"


def rates(significant, y, prefix):
    tp, fp = int((significant & (y == 1)).sum()), int((significant & (y == 0)).sum())
    return {
        f"{prefix}_TP": tp,
        f"{prefix}_FP": fp,
        f"{prefix}_recall": tp / (y == 1).sum(),
        f"{prefix}_FPR": fp / (y == 0).sum(),
        f"{prefix}_precision": tp / max(tp + fp, 1),
    }


def sample_negatives(gold, stratified):
    rng = np.random.default_rng(SEED)
    negatives = gold[gold.label == 0]
    if not stratified:
        return negatives.iloc[np.sort(rng.choice(len(negatives), int(gold.label.sum()), replace=False))]
    drawn = []
    counts = gold[gold.label == 1].target.value_counts()
    counts = counts.sort_index(key=lambda g: g.str[1:].astype(int)).sort_values(ascending=False, kind="stable")
    for target, k in counts.items():
        candidates = negatives[negatives.target == target]
        drawn.append(candidates.iloc[rng.choice(len(candidates), min(k, len(candidates)), replace=False)])
    return pd.concat(drawn).sort_values(["target", "TF"])


def analyse(name, path, pvalue_path, net, sample, targets):
    y = sample.label.to_numpy()
    matrix = mask_self_pairs(strength(read_matrix(path).reindex(index=net.tfs, columns=targets), name))
    clr = pd.DataFrame(clr_score(matrix.to_numpy()), matrix.index, matrix.columns)
    scores = lookup(clr, sample)
    q = benjamini_hochberg(clr_pvalue(scores))
    row = {"measure": name, "name": LABELS[name], "type": "test" if name in TESTS else "measure"}
    row |= {"AUROC_raw": auroc(lookup(matrix, sample), y), "AUROC_clr": auroc(scores, y)}
    row |= rates(q <= ALPHA, y, "clr") | rates(q <= 0.01, y, "clr01")
    if pvalue_path:
        p = lookup(read_matrix(pvalue_path), sample)
        known = ~np.isnan(p)
        adjusted = np.ones_like(p)
        adjusted[known] = benjamini_hochberg(p[known])
        row |= rates(known & (adjusted <= ALPHA), y, "permutation")
    return row, q


def plot_histogram(histogram, net, total):
    fig, ax = plt.subplots(figsize=(7.2, 2.8))
    for column, shift, color, label in (
        ("positives", -0.2, NAVY, "Gold-standard regulations"),
        ("negatives", 0.2, RED, "Sampled negatives"),
    ):
        count = histogram[column]
        ax.bar(histogram.k + shift, count, width=0.4, color=color, label=f"{label} (n = {count.sum()})")
    ax.set_xlabel(f"Number of measures/tests significant by CLR (BH FDR 5%), out of {total}")
    ax.set_ylabel("Pairs")
    ax.set_xlim(-0.8, total + 0.8)
    ax.legend(fontsize=8)
    save(fig, f"clr_per_regulation_{net.name}")


def plot_comparison(table, net):
    table = table.sort_values("clr_recall").reset_index(drop=True)
    y = np.arange(len(table))
    size = (7.2, 0.17 * len(table) + 1.2)
    fig, axes = plt.subplots(1, 2, figsize=size, sharey=True, gridspec_kw={"wspace": 0.08})
    titles = {"recall": "Recall (gold standard)", "FPR": "False-positive rate (negatives)"}
    for ax, (metric, title) in zip(axes, titles.items()):
        for i in y:
            ax.axhline(i, color="#f0f0f0", lw=0.4, zorder=0)
        ax.scatter(table[f"clr_{metric}"], y, s=14, color=NAVY, label="CLR + BH", zorder=3)
        ax.scatter(table[f"permutation_{metric}"], y, s=14, marker="x", color=RED, label="Permutation p + BH", zorder=3)
        ax.set_xlim(-0.02, 1.02)
        ax.set_ylim(-1, len(table))
        ax.set_xlabel(f"{title}, FDR 5%")
        ax.grid(axis="x", color=GRID, lw=0.6)
    axes[0].set_yticks(y, table.name + np.where(table.type == "test", " *", ""), fontsize=6)
    axes[1].legend(fontsize=7, loc="lower right")
    fig.text(0.01, 0, "* independence tests", fontsize=6)
    save(fig, f"clr_vs_permutation_{net.name}")


def main():
    parser = network_parser()
    parser.add_argument("--sample-negatives", action="store_true", help="redraw negatives.tsv")
    parser.set_defaults(jobs=5)
    args = parser.parse_args()
    net = NETWORKS[args.network]
    gold, files = gold_standard(net), score_files(net)
    if args.sample_negatives:
        sample_negatives(gold, net.name == "ecoli").to_csv(net.data / "negatives.tsv", sep="\t", index=False)
    negatives = pd.read_csv(net.data / "negatives.tsv", sep="\t")
    sample = pd.concat([gold[gold.label == 1], negatives], ignore_index=True)
    methods = files["measure"] | files["test"]
    rows, q = zip(
        *Parallel(n_jobs=args.jobs)(
            delayed(analyse)(m, path, files["pvalue"].get(m), net, sample, target_genes(gold))
            for m, path in methods.items()
        )
    )
    table = pd.DataFrame(rows).sort_values(["type", "clr_TP"], ascending=[True, False])
    table.to_csv(net.results / "clr_summary.csv", index=False)
    significant = pd.DataFrame(np.column_stack(q) <= ALPHA, columns=list(methods)).astype(int)
    pd.concat([sample, significant], axis=1).to_csv(net.results / "clr_significant.csv", index=False)

    total, y = len(methods), sample.label.to_numpy()
    count = significant.sum(axis=1).to_numpy()
    histogram = pd.DataFrame(
        {
            "k": range(total + 1),
            "positives": np.bincount(count[y == 1], minlength=total + 1),
            "negatives": np.bincount(count[y == 0], minlength=total + 1),
        }
    )
    histogram.to_csv(net.results / "clr_histogram.csv", index=False)
    consensus = histogram[histogram.k >= total / 2].sum()
    print(table[["name", "clr_TP", "clr_FP", "clr_recall", "clr_FPR"]].round(3).to_string(index=False))
    print(f"significant for none: {histogram.positives[0]}")
    print(f"consensus: {consensus.positives} regulations, {consensus.negatives} negatives")
    use_style()
    plot_histogram(histogram, net, total)
    plot_comparison(table, net)


if __name__ == "__main__":
    main()
