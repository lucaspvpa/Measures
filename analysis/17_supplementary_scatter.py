import numpy as np
import pandas as pd
from matplotlib.backends.backend_pdf import PdfPages
from scipy.stats import pearsonr, spearmanr

from common.config import NETWORKS, network_parser
from common.data import read_ranks
from common.plots import GRID, NAVY, ROSE, plt, use_style

ROWS, COLUMNS = 4, 4


def select(net, expression):
    pairs, ranks = read_ranks(net)
    chosen = (ranks <= net.top_n).all(axis=1)
    table, ranks = pairs[chosen].copy(), ranks[chosen]
    table["best_rank"] = ranks.min(axis=1).astype(int)
    table["worst_rank"] = ranks.max(axis=1).astype(int)
    table["mean_rank"] = ranks.mean(axis=1)
    table["pearson"] = [pearsonr(expression[a], expression[b])[0] for a, b in zip(table.TF, table.target)]
    table["spearman"] = [spearmanr(expression[a], expression[b])[0] for a, b in zip(table.TF, table.target)]
    return table.sort_values(["mean_rank", "TF", "target"]), ranks.shape[1]


def draw(ax, row, expression):
    x, y = expression[row.TF].to_numpy(float), expression[row.target].to_numpy(float)
    ax.scatter(x, y, s=3, color=NAVY, alpha=0.45, lw=0, rasterized=True)
    line = np.linspace(x.min(), x.max(), 20)
    ax.plot(line, np.polyval(np.polyfit(x, y, 1), line), color=ROSE, lw=0.8)
    ax.set_title(f"{row.TF} → {row.target}", pad=2)
    ax.set_xlabel(f"TF {row.TF}")
    ax.set_ylabel(f"Gene {row.target}")
    ax.grid(color=GRID, lw=0.4)
    ax.text(
        0.03,
        0.97,
        f"r = {row.pearson:.2f}\nρ = {row.spearman:.2f}\nrank {row.best_rank}–{row.worst_rank}",
        transform=ax.transAxes,
        va="top",
        fontsize=5.5,
        bbox={"boxstyle": "round,pad=0.25", "fc": "white", "ec": "#c9ced6", "lw": 0.4, "alpha": 0.85},
    )


def main():
    net = NETWORKS[network_parser().parse_args().network]
    expression = pd.read_csv(net.data / "expression.tsv", sep="\t")
    table, total = select(net, expression)
    table.round(4).to_csv(net.results / "regulations_all_measures.csv", index=False)

    use_style(
        **{"font.size": 7, "axes.titlesize": 7.5, "axes.labelsize": 6.5, "axes.linewidth": 0.5, "savefig.bbox": None},
        **{f"{axis}tick.labelsize": 5.5 for axis in "xy"},
        **{f"{axis}tick.major.size": 2 for axis in "xy"},
    )
    rows, size = list(table.itertuples()), ROWS * COLUMNS
    pages = [rows[i : i + size] for i in range(0, len(rows), size)]
    with PdfPages(net.results / "regulations_all_measures.pdf") as pdf:
        for number, page in enumerate(pages, 1):
            fig, axes = plt.subplots(ROWS, COLUMNS, figsize=(8.27, 11.69))
            for ax, row in zip(axes.flat, page):
                draw(ax, row, expression)
            for ax in axes.flat[len(page) :]:
                ax.set_visible(False)
            fig.suptitle(
                f"Regulations identified by all {total} measures within the top-{net.top_n} "
                f"(page {number}/{len(pages)}; sorted by mean rank). r: Pearson; ρ: Spearman; "
                "rank: best–worst rank across measures",
                fontsize=7.5,
                y=0.995,
            )
            fig.tight_layout(rect=(0, 0, 1, 0.985), h_pad=1.2, w_pad=0.8)
            pdf.savefig(fig, dpi=200)
            plt.close(fig)
    print(f"{len(table)} regulations identified by all {total} measures")


if __name__ == "__main__":
    main()
