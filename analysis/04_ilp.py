import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from common.config import LAMBDA, NETWORKS, SEED, network_parser
from common.data import read_performance
from common.ilp import eligible, solve
from common.measures import LABELS
from common.plots import (
    BOX,
    CONNECTOR,
    GRAY,
    GRID,
    MM,
    MUTED,
    NAVY,
    ROSE,
    WIDE,
    Line2D,
    panel_letter,
    plt,
    save,
    use_style,
)

SWEEP = np.round(np.linspace(0, 0.05, 101), 4)
RANDOM_SUBSETS = 500


def sweep_lambda(detected, weights, jobs):
    a = detected.to_numpy()
    chosen = Parallel(n_jobs=jobs)(delayed(solve)(a, lam, weights) for lam in SWEEP)
    return pd.DataFrame(
        {
            "lam": SWEEP,
            "k": [len(s) for s in chosen],
            "covered": [int(a[:, s].any(1).sum()) for s in chosen],
            "weight": [weights[s].sum() for s in chosen],
            "measures": ["; ".join(detected.columns[s]) for s in chosen],
        }
    )


def best_by_size(detected, weights, k_max, jobs):
    a, sizes = detected.to_numpy(), range(1, k_max + 1)
    chosen = Parallel(n_jobs=jobs)(delayed(solve)(a, 0, weights, k) for k in sizes)
    rng = np.random.default_rng(SEED)
    random = np.array(
        [[a[:, rng.choice(a.shape[1], k, replace=False)].any(1).sum() for _ in range(RANDOM_SUBSETS)] for k in sizes]
    )
    return pd.DataFrame(
        {
            "k": sizes,
            "covered": [int(a[:, s].any(1).sum()) for s in chosen],
            "random_mean": random.mean(1),
            "random_p05": np.percentile(random, 5, axis=1),
            "random_p95": np.percentile(random, 95, axis=1),
        }
    )


def describe(detected, weights, names, performance):
    subset = detected[names]
    alone = subset.sum(axis=1) == 1
    table = pd.DataFrame(
        {
            "name": [LABELS[m] for m in names],
            "weight": weights[detected.columns.get_indexer(names)],
            "MRR": performance.MRR[names],
            "AUPRC": performance.AUPRC[names],
            "coverage": subset.sum(),
            "exclusive": subset[alone].sum(),
        },
        index=names,
    )
    return table.sort_values("exclusive", ascending=False)


def plot_sizes(ax, sweep, frontier, row, detectable):
    ax.fill_between(frontier.k, frontier.random_p05, frontier.random_p95, color=GRAY, alpha=0.25, lw=0)
    ax.plot(frontier.k, frontier.random_mean, color=GRAY, lw=1.1, ls=(0, (3, 2)))
    ax.plot(frontier.k, frontier.covered, color=NAVY, lw=1.5, marker="o", ms=3.5, mec="white", mew=0.6, zorder=3)
    reached = sweep.drop_duplicates("k")
    ax.scatter(reached.k, reached.covered, s=46, facecolors="none", edgecolors=NAVY, lw=0.8, zorder=4)
    ax.scatter([row.k], [row.covered], s=46, color=ROSE, edgecolors="white", lw=1.2, zorder=5)
    caption = f"detectable by any measure: {detectable:,}"
    ax.text(frontier.k.max(), detectable + 24, caption, ha="right", va="bottom", fontsize=6.5, color=MUTED)
    ax.annotate(
        f"λ = {LAMBDA}: {row.k} measures\n{row.covered:,} regulations ({row.covered / detectable:.1%})",
        (row.k, row.covered),
        xytext=(14, -38),
        textcoords="offset points",
        fontsize=7,
        bbox=BOX,
        arrowprops=CONNECTOR,
    )
    handles = [
        Line2D([], [], color=NAVY, marker="o", ms=3.5, mec="white", lw=1.5, label="Best subset of size $k$"),
        Line2D([], [], color=NAVY, marker="o", ls="", mfc="none", ms=6.5, label="Reached by the ILP sweep"),
        Line2D([], [], color=GRAY, lw=1.1, ls=(0, (3, 2)), label="Random subsets (mean, 5–95%)"),
    ]
    ax.legend(handles=handles, loc="lower right", fontsize=6.5)
    ax.set_xticks([1, *range(5, frontier.k.max() + 1, 5)])
    ax.set_xlabel("Number of selected measures $k$")


def plot_lambdas(ax, sweep, row, detectable, floor):
    ax.fill_between(sweep.lam, floor, sweep.covered, step="post", color="#9dbbd9", alpha=0.35, lw=0)
    ax.step(sweep.lam, sweep.covered, where="post", color=NAVY, lw=1.5)
    for _, block in sweep.groupby((sweep.k != sweep.k.shift()).cumsum()):
        start = block.lam.iloc[0]
        end = sweep.lam[min(block.index[-1] + 1, len(sweep) - 1)]
        if end - start >= 0.003:
            x, y = (start + end) / 2, block.covered.iloc[0] + 10
            ax.text(x, y, block.k.iloc[0], ha="center", va="bottom", fontsize=6.5, color=NAVY)
    ax.axvline(LAMBDA, color=ROSE, lw=0.8, ls=(0, (3, 2)))
    ax.scatter([LAMBDA], [row.covered], s=40, color=ROSE, edgecolors="white", lw=1.2, zorder=5)
    caption = "numbers above the steps:\nmeasures selected ($k$)"
    ax.text(0.97, 0.04, caption, transform=ax.transAxes, ha="right", va="bottom", fontsize=6.5, color=MUTED)
    ax.set_xlim(0, sweep.lam.max())
    ax.set_xlabel("Regularization strength λ (fraction of coverage per unit weight)")
    scale = (lambda v: 100 * v / detectable, lambda p: p * detectable / 100)
    ax.secondary_yaxis("right", functions=scale).set_ylabel("% of detectable regulations")


def plot(sweep, frontier, row, detectable, net):
    use_style()
    floor = min(frontier.random_p05.min(), frontier.covered.min()) - 30
    fig, axes = plt.subplots(1, 2, figsize=(WIDE, 72 * MM), gridspec_kw={"wspace": 0.32})
    plot_sizes(axes[0], sweep, frontier, row, detectable)
    plot_lambdas(axes[1], sweep, row, detectable, floor)
    for ax, letter in zip(axes, "ab"):
        ax.axhline(detectable, color=MUTED, lw=0.6, ls=(0, (1, 2)))
        ax.set_ylim(floor, detectable + 70)
        ax.set_ylabel("Covered regulations")
        ax.grid(axis="y", color=GRID, lw=0.6)
        panel_letter(ax, letter, x=-0.2)
    save(fig, f"ilp_coverage_{net.name}")


def main():
    args = network_parser().parse_args()
    net = NETWORKS[args.network]
    detected, weights = eligible(net)
    detectable = int(detected.any(axis=1).sum())

    sweep = sweep_lambda(detected, weights, args.jobs)
    frontier = best_by_size(detected, weights, int(sweep.k.max()), args.jobs)
    row = sweep[np.isclose(sweep.lam, LAMBDA)].iloc[0]
    selected = describe(detected, weights, row.measures.split("; "), read_performance(net))
    sweep.to_csv(net.results / "ilp_sweep.csv", index=False)
    frontier.to_csv(net.results / "ilp_frontier.csv", index=False)
    selected.to_csv(net.results / "ilp_selected.csv", index_label="measure")
    print(selected.round(3).to_string(index=False))
    print(f"{row.k} measures cover {row.covered}/{detectable} ({row.covered / detectable:.1%})")
    plot(sweep, frontier, row, detectable, net)


if __name__ == "__main__":
    main()
