import numpy as np
import pandas as pd
from matplotlib.ticker import FuncFormatter

from common.config import NETWORKS, network_parser
from common.data import read_ranks
from common.plots import BOX, CONNECTOR, GRID, MEDIUM, MM, MUTED, NAVY, ROSE, plt, save, use_style
from common.stats import kneedle, penalized_kneedle


def plot_curve(n, found, net, total):
    use_style()
    last, used = n[-1], net.top_n
    fig, ax = plt.subplots(figsize=(MEDIUM, 62 * MM))
    ax.fill_between(n, 0, found, color="#9dbbd9", alpha=0.35, lw=0)
    ax.fill_between(n[:used], 0, found[:used], color=NAVY, alpha=0.18, lw=0)
    ax.plot(n, found, color=NAVY, lw=1.6, solid_capstyle="round")
    ax.axhline(total, color=MUTED, lw=0.6, ls=(0, (1, 2)))
    caption = f"all {total:,} gold-standard regulations"
    ax.text(last * 0.55, total * 1.015, caption, fontsize=7, color=MUTED, ha="center", va="bottom")
    detail = f"top-$n$ = {used}\n{found[used - 1]:,} regulations ({found[used - 1] / total:.0%})"
    marks = [
        (used, detail, (34, -18), ROSE, ROSE),
        (last, f"top-$n$ = {last}\nfull coverage", (-48, -40), MUTED, NAVY),
    ]
    for k, text, offset, line, dot in marks:
        y = found[k - 1]
        ax.plot([k, k], [0, y], color=line, lw=0.8, ls=(0, (3, 2)))
        ax.scatter([k], [y], s=34, color=dot, edgecolors="white", lw=1.2, zorder=5)
        ax.annotate(
            text,
            (k, y),
            xytext=offset,
            textcoords="offset points",
            fontsize=7,
            va="center",
            bbox=BOX,
            arrowprops=CONNECTOR | {"shrinkB": 4},
        )
    ax.set_xlim(0, last + 6)
    ax.set_ylim(0, total * 1.089)
    ax.set_xlabel("Top-$n$ predictions considered per target gene")
    ax.set_ylabel("Identified regulations")
    ax.yaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{int(v):,}"))
    ax.grid(axis="y", color=GRID, lw=0.6)
    save(fig, f"top_n_curve_{net.name}")


def main():
    net = NETWORKS[network_parser().parse_args().network]
    best = read_ranks(net)[1].min(axis=1).to_numpy()
    n = np.arange(1, int(best.max()) + 1)
    found = np.array([(best <= k).sum() for k in n])
    curve = pd.DataFrame({"n": n, "regulations": found, "fraction": found / len(best)})
    curve.to_csv(net.results / "top_n_curve.csv", index=False)

    knees = {f"p = {p:.2f}": penalized_kneedle(n, found, p) for p in (0.95, 0.90, 0.85)}
    knees |= {"standard\nKneedle": kneedle(n, found), "selected": net.top_n}
    table = pd.DataFrame({"criterion": knees.keys(), "n": knees.values()})
    table["regulations"] = found[table.n - 1]
    table["percent"] = (100 * table.regulations / len(best)).round(1)
    table.to_csv(net.results / "kneedle.csv", index=False)
    print(table.to_string(index=False))
    plot_curve(n, found, net, len(best))


if __name__ == "__main__":
    main()
