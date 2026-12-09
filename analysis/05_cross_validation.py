import os

for variable in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ.setdefault(variable, "1")

from itertools import combinations

import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from common.config import LAMBDA, LAMBDAS, NETWORKS, network_parser
from common.cv import CrossValidation, run_folds
from common.plots import plt, save

COLORS = {0.005: "#00b894", 0.01: "#257de0", 0.02: "#6a4ce2", 0.05: "#e17055"}
MUTED, RED = "#777777", "#c0392b"


def evaluate(n, ranks, test, weights):
    detected, rng = ranks <= n, np.random.default_rng(1000 + n)
    rows = []
    for lam in LAMBDAS:
        subsets, gain, coverage = run_folds(detected, test, weights, lam, rng)
        rows.append(
            {
                "lam": lam,
                "n": n,
                "k": np.mean([len(s) for s in subsets]),
                "test_coverage": coverage.mean(),
                "gain": gain.mean(),
                "se": gain.std(ddof=1) / np.sqrt(len(gain)),
                "jaccard": np.mean([len(a & b) / len(a | b) for a, b in combinations(subsets, 2)]),
            }
        )
    return rows


def plateau(curve):
    best = int(curve.gain.idxmax())
    return best, curve.index[curve.gain >= curve.gain[best] - curve.se[best]]


def summarize(table, net):
    rows = []
    for lam, group in table.groupby("lam"):
        curve = group.set_index("n")
        best, flat = plateau(curve)
        row = {"lam": lam, "best_n": best, "best_gain": curve.gain[best]}
        row |= {"plateau_start": flat.min(), "plateau_end": flat.max()}
        rows.append(row | curve.loc[net.top_n].drop("lam").add_suffix(f"_n{net.top_n}").to_dict())
    return pd.DataFrame(rows)


def mark_cutoffs(ax, curve, net, cutoffs, top):
    best_gain, previous = curve.gain.max(), -np.inf
    lowered = False
    for n, text in sorted(cutoffs.items()):
        used, gain = n == net.top_n, curve.gain[n]
        color = RED if used else MUTED
        ax.axvline(n, color=color, lw=1.1 if used else 0.6, ls="-" if used else (0, (3, 2)), zorder=1)
        ax.plot(n, gain, "o", color=RED if used else "white", mec=color, ms=5 if used else 3.5, mew=0.8, zorder=6)
        lowered = n - previous < 0.1 * net.cv_max_n and not lowered
        previous = n
        ax.text(
            n + 0.007 * net.cv_max_n,
            top * (0.84 if lowered else 0.99),
            f"n = {n}\n{text}\n{100 * gain / best_gain:.0f}% of max",
            fontsize=6.6 if used else 6,
            color=color,
            fontweight="bold" if used else "normal",
            va="top",
        )


def plot(table, net, cutoffs):
    plt.rcParams.update(
        {
            "font.family": "DejaVu Sans",
            "font.size": 7.5,
            "axes.linewidth": 0.6,
            "axes.spines.top": False,
            "axes.spines.right": False,
            "pdf.fonttype": 42,
        }
    )
    curve = table[np.isclose(table.lam, LAMBDA)].set_index("n")
    best, flat = plateau(curve)
    top, color = table.gain.max() * 1.38, COLORS[LAMBDA]
    fig, ax = plt.subplots(figsize=(6.6, 3.4))
    for i, run in enumerate(np.split(flat, np.flatnonzero(np.diff(flat) > 1) + 1)):
        label = None if i else "plateau (≥ max − 1 SE)"
        ax.axvspan(run[0] - 0.5, run[-1] + 0.5, color=color, alpha=0.08, lw=0, label=label)
    low, high = curve.gain - 1.96 * curve.se, curve.gain + 1.96 * curve.se
    ax.fill_between(curve.index, low, high, color=color, alpha=0.18, lw=0, label=f"95% CI (λ = {LAMBDA:g})")
    for lam, group in table.groupby("lam"):
        width, order = (1.8, 3) if lam == LAMBDA else (0.9, 2)
        ax.plot(group.n, group.gain, color=COLORS[lam], lw=width, label=f"λ = {lam:g}", zorder=order)
    ax.plot(best, curve.gain[best], "o", color=color, ms=6, mec="white", mew=0.8, zorder=5)
    ax.annotate(
        f"max (n = {best})",
        (best, curve.gain[best]),
        xytext=(-12, 22),
        textcoords="offset points",
        ha="right",
        fontsize=6.5,
        color=color,
        fontweight="bold",
        arrowprops={"arrowstyle": "-", "color": color, "lw": 0.7},
    )
    mark_cutoffs(ax, curve, net, cutoffs, top)
    ax.set_xlim(0, net.cv_max_n)
    ax.set_ylim(0, top)
    ax.set_xlabel("top-n cut-off")
    ax.set_ylabel("Held-out coverage gain\nover random subsets")
    ax.legend(frameon=False, fontsize=6.3, loc="lower right", ncol=2)
    fig.subplots_adjust(left=0.12, right=0.98, top=0.97, bottom=0.14)
    save(fig, f"cross_validation_{net.name}")


def main():
    parser = network_parser()
    parser.add_argument("--plot-only", action="store_true")
    args = parser.parse_args()
    net = NETWORKS[args.network]
    path = net.results / "cross_validation.csv"
    if not args.plot_only:
        cv = CrossValidation(net)
        blocks = Parallel(n_jobs=args.jobs, verbose=5)(
            delayed(evaluate)(n, cv.ranks, cv.test, cv.weights) for n in range(3, net.cv_max_n + 1)
        )
        table = pd.DataFrame([row for block in blocks for row in block])
        table.sort_values(["lam", "n"]).to_csv(path, index=False)
    table = pd.read_csv(path)
    summary = summarize(table, net)
    summary.to_csv(net.results / "cross_validation_summary.csv", index=False)
    print(summary.T.to_string())
    kneedle = pd.read_csv(net.results / "kneedle.csv").drop_duplicates("n")
    plot(table, net, dict(zip(kneedle.n, kneedle.criterion)))


if __name__ == "__main__":
    main()
