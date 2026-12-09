import numpy as np
import pandas as pd
from scipy.cluster.hierarchy import leaves_list, linkage, optimal_leaf_ordering
from scipy.spatial.distance import squareform
from sklearn.manifold import MDS

from common.config import NETWORKS, SEED, network_parser
from common.data import read_ranks
from common.labels import place_labels
from common.measures import CAGC, FAMILY, LABELS
from common.plots import (
    FAMILY_COLOR,
    FAMILY_MARKER,
    INK,
    MM,
    WIDE,
    family_handles,
    plt,
    save,
    use_style,
)
from common.stats import jaccard


def plot_heatmap(similarity, net):
    distance = 1 - similarity.to_numpy()
    np.fill_diagonal(distance, 0)
    condensed = squareform(distance, checks=False)
    order = leaves_list(optimal_leaf_ordering(linkage(condensed, method="average"), condensed))
    names = [LABELS[m] for m in similarity.index[order]]
    fig, ax = plt.subplots(figsize=(WIDE, WIDE * 0.9))
    image = ax.imshow(similarity.iloc[order, order], cmap="RdBu_r", vmin=0, vmax=1, interpolation="nearest")
    ax.set_xticks(range(len(names)), names, rotation=90, fontsize=6.5)
    ax.set_yticks(range(len(names)), names, fontsize=6.5)
    edges = np.arange(-0.5, len(names))
    ax.set_xticks(edges, minor=True)
    ax.set_yticks(edges, minor=True)
    ax.grid(which="minor", color="white", lw=0.4)
    ax.tick_params(which="both", length=0)
    ax.tick_params(pad=2)
    ax.spines[:].set_visible(False)
    bar = fig.colorbar(image, ax=ax, fraction=0.035, pad=0.02)
    bar.set_label(f"Jaccard similarity (top-{net.top_n})", fontsize=7.5)
    bar.outline.set_visible(False)
    bar.ax.tick_params(labelsize=6.8, length=2)
    save(fig, f"jaccard_heatmap_{net.name}")


def plot_mds(xy, measures, net):
    fig, ax = plt.subplots(figsize=(WIDE, 122 * MM))
    ax.set_facecolor("#f7f8fa")
    ax.spines[:].set_visible(False)
    ax.grid(color="white", lw=1)
    ax.tick_params(length=0)
    pad = 0.07 * np.ptp(xy, axis=0)
    (x0, y0), (x1, y1) = xy.min(0) - pad, xy.max(0) + pad * (2.2, 1)
    ax.set_xlim(x0, x1)
    ax.set_ylim(y0, y1)
    ax.set_xlabel("MDS dimension 1")
    ax.set_ylabel("MDS dimension 2")
    for (x, y), m in zip(xy, measures):
        style = {"color": FAMILY_COLOR[FAMILY[m]], "marker": FAMILY_MARKER[FAMILY[m]]}
        ax.scatter(x, y, s=42, edgecolors="white", lw=0.9, zorder=4, **style)
    ax.legend(
        handles=family_handles(FAMILY_COLOR, 6.5),
        title="Nature of the measure",
        title_fontsize=7.5,
        loc="lower center",
        bbox_to_anchor=(0.5, 1.0),
        ncol=6,
        columnspacing=1.1,
        handletextpad=0.2,
    )
    add_labels(fig, ax, xy, [LABELS[m] for m in measures])
    save(fig, f"mds_{net.name}")


def add_labels(fig, ax, xy, names):
    fig.canvas.draw()
    renderer, point = fig.canvas.get_renderer(), fig.dpi / 72
    sizes = []
    for name in names:
        text = ax.text(0, 0, name, fontsize=6.8)
        extent = text.get_window_extent(renderer)
        sizes.append((extent.width + 2 * point, extent.height + 0.6 * point))
        text.remove()
    frame = ax.get_window_extent(renderer)
    area = (frame.x0 + 2, frame.y0 + 2, frame.x1 - 2, frame.y1 - 2)
    pixels, radius = ax.transData.transform(xy), 4.2 * point
    gaps = np.linalg.norm(pixels[:, None] - pixels[None], axis=2)
    np.fill_diagonal(gaps, np.inf)
    crowded = gaps.min(1) < 7.5 * point
    to_data = ax.transData.inverted().transform
    for i, (box, anchor, _, length) in enumerate(place_labels(pixels, sizes, area, radius, crowded)):
        x, y = to_data(((box[0] + box[2]) / 2, (box[1] + box[3]) / 2))
        ax.text(x, y, names[i], fontsize=6.8, ha="center", va="center_baseline", zorder=5, color=INK)
        if length > radius + 3 or crowded[i]:
            direction = np.array(anchor) - pixels[i]
            start = pixels[i] + direction / np.linalg.norm(direction) * radius
            ax.plot(*np.transpose(to_data([start, anchor])), color="#8a9096", lw=0.45, zorder=3)


def main():
    net = NETWORKS[network_parser().parse_args().network]
    detected = read_ranks(net)[1] <= net.top_n
    names = detected.columns
    similarity = pd.DataFrame(jaccard(detected), index=names, columns=names)
    similarity.to_csv(net.results / "jaccard.csv", index_label="measure")

    kept = names.drop(CAGC)
    distance = 1 - similarity.loc[kept, kept].to_numpy()
    np.fill_diagonal(distance, 0)
    xy = MDS(n_components=2, dissimilarity="precomputed", random_state=SEED, n_init=10).fit_transform(distance)
    pd.DataFrame(xy, index=kept, columns=["MDS1", "MDS2"]).to_csv(net.results / "mds.csv", index_label="measure")

    use_style()
    plot_heatmap(similarity, net)
    plot_mds(xy, kept, net)


if __name__ == "__main__":
    main()
