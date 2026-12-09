import numpy as np
import pandas as pd
from joblib import Parallel, delayed
from sklearn.metrics import average_precision_score

from common.config import LAMBDA, NETWORKS, SEED, network_parser
from common.data import gold_standard, read_gold_scores, read_performance, read_ranks, target_genes
from common.ilp import selected_measures
from common.measures import CAGC, FAMILY, LABELS
from common.plots import GRID, MM, MUTED, WIDE, Line2D, panel_letter, plt, save, use_style
from common.stats import roc_pr, wilson

BOOTSTRAP = 1000
SELECTED, OTHER, EXCLUDED = "#257de0", "#8a8a8a", "#f47230"


def evaluate(name, scores, ranks, y, gene, top_n):
    scores = np.where(np.isnan(scores), -1e9, scores)
    order = np.argsort(-scores, kind="mergesort")
    ordered = scores[order]
    last = np.r_[ordered[1:] != ordered[:-1], True]
    y_sorted, gene_sorted = y[order], gene[order]
    auroc, auprc = roc_pr(y_sorted, np.ones_like(y_sorted), last)

    positive = y == 1
    ranks, positive_gene = ranks[positive], gene[positive]
    n_genes = gene.max() + 1
    rng = np.random.default_rng(SEED)
    samples = np.empty((BOOTSTRAP, 3))
    for b in range(BOOTSTRAP):
        count = np.bincount(rng.integers(0, n_genes, n_genes), minlength=n_genes).astype(float)
        weight = count[positive_gene]
        samples[b, :2] = roc_pr(y_sorted, count[gene_sorted], last)
        samples[b, 2] = (weight / ranks).sum() / weight.sum()
    low, high = np.percentile(samples, [2.5, 97.5], axis=0)

    members = [np.flatnonzero(gene == g) for g in range(n_genes)]
    return {
        "measure": name,
        "name": LABELS[name],
        "family": FAMILY[name],
        "MRR": (1 / ranks).mean(),
        "MRR_low": low[2],
        "MRR_high": high[2],
        "coverage": int((ranks <= top_n).sum()),
        "AUROC": auroc,
        "AUROC_low": low[0],
        "AUROC_high": high[0],
        "AUPRC": auprc,
        "AUPRC_low": low[1],
        "AUPRC_high": high[1],
        "per_gene_AUPRC": np.mean([average_precision_score(y[i], scores[i]) for i in members]),
    }


def draw_panel(ax, table, metric, reference, text, colors):
    y = np.arange(len(table))
    low, high = table[f"{metric}_low"], table[f"{metric}_high"]
    for i in y:
        ax.axhline(i, color=GRID, lw=0.5, zorder=0)
    ax.hlines(y, low, high, color=colors, lw=1.1, zorder=2)
    ax.scatter(table[metric], y, s=16, c=colors, zorder=3, edgecolors="white", linewidths=0.6)
    ax.axvline(reference, color=MUTED, lw=0.7, ls=(0, (3, 2)), zorder=1)
    ax.text(reference, len(table) - 0.3, f" {text}", color=MUTED, fontsize=6, va="bottom")
    span = high.max() - low.min()
    ax.set_xlim(min(low.min(), reference) - 0.05 * span, high.max() + 0.08 * span)
    ax.set_ylim(-0.8, len(table) + 0.8)
    ax.tick_params(axis="y", length=0)
    ax.spines["left"].set_visible(False)


def plot(net):
    use_style()
    selected = set(selected_measures(net))
    table = read_performance(net).sort_values("MRR")
    total, prevalence = len(read_ranks(net)[0]), gold_standard(net).label.mean()
    table["fraction"] = table.coverage / total
    table["fraction_low"], table["fraction_high"] = wilson(table.fraction, total)
    colors = [SELECTED if m in selected else EXCLUDED if m == CAGC else OTHER for m in table.index]
    mrr, top = np.mean(1 / np.arange(1, net.n_tfs + 1)), net.top_n / net.n_tfs
    panels = [
        ("MRR", mrr, f"random ≈ {mrr:.3f}", "MRR (95% CI)"),
        ("fraction", top, f"random ≈ {top:.3f}", f"Top-{net.top_n} coverage (95% CI)"),
        ("AUROC", 0.5, "random = 0.5", "AUROC (95% CI)"),
        ("AUPRC", prevalence, f"random = {prevalence:.3f}", "AUPRC (95% CI)"),
    ]
    fig, axes = plt.subplots(1, 4, figsize=(WIDE, 168 * MM), sharey=True, gridspec_kw={"wspace": 0.10})
    for ax, (metric, reference, text, label), letter in zip(axes, panels, "abcd"):
        draw_panel(ax, table, metric, reference, text, colors)
        ax.set_xlabel(label)
        panel_letter(ax, letter, x=-0.04, y=1.01)
    axes[0].set_yticks(range(len(table)), table.name)
    for tick, measure in zip(axes[0].get_yticklabels(), table.index):
        if measure in selected:
            tick.set_fontweight("bold")
    entries = {
        f"Selected by ILP (top-{net.top_n}, λ = {LAMBDA})": SELECTED,
        "Other measures": OTHER,
        "Excluded from ILP (CAGC)": EXCLUDED,
    }
    handles = [Line2D([], [], marker="o", color=c, lw=1.1, ms=4, label=text) for text, c in entries.items()]
    fig.legend(handles=handles, loc="upper center", ncol=3, bbox_to_anchor=(0.58, 0.995), fontsize=7)
    fig.subplots_adjust(top=0.92)
    save(fig, f"performance_{net.name}")


def main():
    args = network_parser().parse_args()
    net = NETWORKS[args.network]
    gold, measures, scores, ranks = read_gold_scores(net)
    y = gold.label.to_numpy(float)
    gene = gold.target.map({g: i for i, g in enumerate(target_genes(gold))}).to_numpy()
    rows = Parallel(n_jobs=args.jobs)(
        delayed(evaluate)(m, scores[:, j], ranks[:, j].astype(float), y, gene, net.top_n)
        for j, m in enumerate(measures)
    )
    table = pd.DataFrame(rows).sort_values("AUPRC", ascending=False)
    table.to_csv(net.results / "performance.csv", index=False)
    print(table[["name", "MRR", "coverage", "AUROC", "AUPRC"]].round(4).to_string(index=False))
    plot(net)


if __name__ == "__main__":
    main()
