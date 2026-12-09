import numpy as np
import pandas as pd
from matplotlib.colors import LinearSegmentedColormap

from common.config import NETWORKS, network_parser
from common.data import read_ranks
from common.measures import FAMILY, LABELS
from common.plots import (
    BOX,
    CONNECTOR,
    FAMILY_COLOR,
    FAMILY_MARKER,
    GRID,
    MEDIUM,
    MM,
    WIDE,
    family_handles,
    plt,
    save,
    use_style,
)

PALETTE = ["#1d3c6e", "#3f6fa8", "#8fb0d3", "#bdb5aa", "#e0957c", "#c8553d", "#8e1f1a"]


def plot_histogram(count, net):
    x, total = count.index.to_numpy(), count.index[-1]
    fig, ax = plt.subplots(figsize=(WIDE, 66 * MM))
    colors = LinearSegmentedColormap.from_list("counts", PALETTE)(x / total)
    ax.bar(x, count, width=0.8, color=colors, edgecolor="white", lw=0.4, zorder=2)
    for i, value in count[count > 0].items():
        ax.text(i, value + count.max() * 0.012, value, ha="center", va="bottom", fontsize=5.6, color="#333333")
    note = {"textcoords": "offset points", "fontsize": 7, "bbox": BOX, "arrowprops": CONNECTOR}
    missed = f"{count[0]} regulations\nmissed by every measure"
    found = f"{count[total]} regulations found\nby all {total} measures"
    ax.annotate(missed, (0, count[0]), xytext=(30, -8), va="top", **note)
    ax.annotate(found, (total, count[total]), xytext=(-40, 45), ha="right", va="center", **note)
    ax.set_xticks(x)
    ax.set_xlim(-0.7, total + 0.7)
    ax.set_ylim(0, count.max() * 1.13)
    ax.tick_params(axis="x", length=0, labelsize=6.8)
    ax.tick_params(axis="y", length=0)
    ax.spines["left"].set_visible(False)
    ax.set_xlabel(f"Number of measures detecting the regulation within their top-{net.top_n} predictions")
    ax.set_ylabel("Regulatory interactions")
    ax.grid(axis="y", color=GRID, lw=0.6)
    save(fig, f"measures_per_regulation_{net.name}")


def plot_unique(unique, net):
    unique = unique[unique > 0].sort_values()
    y, families = np.arange(len(unique)), [FAMILY[m] for m in unique.index]
    colors = [FAMILY_COLOR[f] for f in families]
    fig, ax = plt.subplots(figsize=(MEDIUM, (16 + 3.4 * len(unique)) * MM))
    ax.hlines(y, 0, unique, color=colors, lw=1.6, alpha=0.85, zorder=2)
    for i, (value, family) in enumerate(zip(unique, families)):
        style = {"color": FAMILY_COLOR[family], "marker": FAMILY_MARKER[family]}
        ax.scatter(value, i, s=30, edgecolors="white", lw=0.8, zorder=3, **style)
        ax.text(value + unique.max() * 0.015, i, value, va="center", fontsize=7, color="#333333")
    ax.set_yticks(y, [LABELS[m] for m in unique.index])
    ax.tick_params(axis="y", length=0)
    ax.spines["left"].set_visible(False)
    ax.set_ylim(-0.7, len(unique) - 0.3)
    ax.set_xlim(0, unique.max() * 1.12)
    ax.set_xlabel(f"Regulations identified exclusively by the measure (top-{net.top_n}); total = {unique.sum()}")
    ax.grid(axis="x", color=GRID, lw=0.6)
    handles = family_handles(families)
    ax.legend(handles=handles, title="Nature of the measure", title_fontsize=7.5, loc="lower right", handletextpad=0.3)
    save(fig, f"unique_detections_{net.name}")


def main():
    net = NETWORKS[network_parser().parse_args().network]
    pairs, ranks = read_ranks(net)
    detected = ranks <= net.top_n
    hits = detected.sum(axis=1)
    count = hits.value_counts().reindex(range(ranks.shape[1] + 1), fill_value=0)
    count.rename_axis("measures").rename("regulations").to_csv(net.results / "measures_per_regulation.csv")

    alone = hits == 1
    unique = detected[alone].sum()
    table = pd.DataFrame({"name": pd.Series(LABELS), "unique": unique, "coverage": detected.sum()}).dropna()
    table = table.astype({"unique": int, "coverage": int}).sort_values("unique", ascending=False)
    table.to_csv(net.results / "unique_detections.csv", index_label="measure")
    found = pairs[alone].assign(measure=detected[alone].idxmax(axis=1), rank=ranks[alone].min(axis=1))
    found.sort_values(["measure", "rank"]).to_csv(net.results / "unique_regulations.csv", index=False)
    print(f"detected: {(hits > 0).sum()}, missed: {count[0]}, single: {count[1]}, all: {count.iloc[-1]}")

    use_style()
    plot_histogram(count, net)
    plot_unique(unique, net)


if __name__ == "__main__":
    main()
