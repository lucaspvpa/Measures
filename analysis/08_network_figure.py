import networkx as nx
import numpy as np
import pandas as pd
from matplotlib.collections import LineCollection
from matplotlib.patheffects import withStroke

from common.config import DATA, NETWORKS
from common.plots import Line2D, panel_letter, plt, save, use_style

NET = NETWORKS["ecoli"]
CLASSES = ["majority", "partial", "missed"]
COLOR = {"majority": "#1d3c6e", "partial": "#b8bec6", "missed": "#c8553d"}
BACKGROUND, NODE_GRAY = "#f3f3f3", "#8a8f98"
MIN_TARGETS_LABEL = 20


def load_edges():
    pairs = pd.read_csv(NET.results / "clr_significant.csv")
    edges = pairs[pairs.label == 1].copy()
    methods = edges.columns.drop(["TF", "target", "label"])
    count = edges[methods].sum(axis=1)
    edges["status"] = np.select([count == 0, count >= len(methods) / 2], ["missed", "majority"], "partial")
    edges["out_degree"] = edges.groupby("TF").target.transform("size")
    edges["in_degree"] = edges.groupby("target").TF.transform("size")
    return edges, len(methods)


def curved(start, end, bend, points=30):
    delta = end - start
    control = (start + end) / 2 + bend * np.array([-delta[1], delta[0]])
    t = np.linspace(0, 1, points)[:, None]
    return (1 - t) ** 2 * start + 2 * (1 - t) * t * control + t**2 * end


def draw_network(ax, edges, names, total):
    graph = nx.DiGraph(list(zip(edges.TF, edges.target)))
    position = nx.forceatlas2_layout(
        graph.to_undirected(), max_iter=1500, scaling_ratio=4.0, gravity=0.6, strong_gravity=True, seed=7
    )
    position = {node: np.asarray(p) for node, p in position.items()}
    ax.axis("off")
    ax.add_patch(plt.Rectangle((0, 0), 1, 1, transform=ax.transAxes, color=BACKGROUND, zorder=-10))

    rng = np.random.default_rng(3)
    layers = {"partial": (0.3, 0.18), "missed": (0.45, 0.35), "majority": (0.55, 0.50)}
    for z, (status, (width, alpha)) in enumerate(layers.items(), 1):
        group = edges[edges.status == status]
        bends = rng.uniform(0.12, 0.35, len(group)) * rng.choice([-1, 1], len(group))
        lines = [curved(position[a], position[b], k) for a, b, k in zip(group.TF, group.target, bends)]
        ax.add_collection(
            LineCollection(lines, colors=COLOR[status], linewidths=width, alpha=alpha, zorder=z, capstyle="round")
        )

    degree = edges.groupby("TF").size()
    tf_class = edges.groupby("TF").status.agg(lambda s: s.value_counts().idxmax())
    gene_class = edges.groupby("target").status.agg(lambda s: min(s, key=CLASSES.index))
    genes = [node for node in graph if node not in degree.index]
    tfs = sorted(degree.index, key=lambda node: degree[node])
    xy = np.array([position[g] for g in genes])
    colors = [COLOR[gene_class[g]] for g in genes]
    ax.scatter(*xy.T, s=5, c=colors, edgecolors=BACKGROUND, linewidths=0.25, alpha=0.9, zorder=4)
    xy = np.array([position[t] for t in tfs])
    colors, sizes = [COLOR[tf_class[t]] for t in tfs], [10 + 1.6 * degree[t] for t in tfs]
    ax.scatter(*xy.T, s=sizes, c=colors, edgecolors="white", linewidths=0.8, alpha=0.95, zorder=5)

    merge_distance = 0.012 * np.ptp(xy, axis=0).max()
    pending = sorted((t for t in tfs if degree[t] >= MIN_TARGETS_LABEL), key=lambda t: -degree[t])
    while pending:
        first = pending[0]
        group = [t for t in pending if np.linalg.norm(position[t] - position[first]) < merge_distance]
        pending = [t for t in pending if t not in group]
        ax.text(
            *position[first],
            "  " + "/".join(names[t] for t in group),
            fontsize=7,
            fontstyle="italic",
            va="center",
            zorder=6,
            path_effects=[withStroke(linewidth=2.2, foreground=BACKGROUND)],
        )
    ax.autoscale()
    ax.margins(0.01)

    half = total // 2
    text = {
        "majority": f"Recovered by the majority (≥ {half} of {total})",
        "partial": f"Partially recovered (1–{half - 1})",
        "missed": "Missed by all",
    }
    handles = [Line2D([], [], color=COLOR[c], lw=1.6, label=f"{text[c]}: {(edges.status == c).sum()}") for c in CLASSES]
    tf_label = "TF (size ∝ number of targets; colour = predominant class)"
    handles += [
        Line2D([], [], marker="o", ls="", mfc=NODE_GRAY, mec="white", ms=7, label=tf_label),
        Line2D([], [], marker="o", ls="", color=NODE_GRAY, ms=3, label="Target gene (colour = best class)"),
    ]
    legend = ax.legend(
        handles=handles,
        loc="upper left",
        frameon=True,
        fontsize=7.2,
        bbox_to_anchor=(0.005, 0.995),
        facecolor="white",
        edgecolor="#d0d4da",
        framealpha=0.92,
    )
    legend.set_zorder(10)


def draw_bars(ax, edges, column, bins, labels, title, letter):
    binned = pd.cut(edges[column], bins, labels=labels)
    shares = pd.crosstab(binned, edges.status, normalize="index")[CLASSES]
    count = binned.value_counts().reindex(labels)
    left = np.zeros(len(shares))
    for status in CLASSES:
        width = shares[status].to_numpy()
        ax.barh(range(len(shares)), width, left=left, color=COLOR[status], height=0.7, edgecolor="white", linewidth=1.5)
        for i in np.flatnonzero(width >= 0.08):
            color = "#222222" if status == "partial" else "white"
            x = left[i] + width[i] / 2
            ax.text(x, i, f"{100 * width[i]:.0f}%", ha="center", va="center", fontsize=6.8, color=color)
        left += width
    ax.set_yticks(range(len(shares)), [f"{label}  (n = {count[label]})" for label in labels])
    ax.invert_yaxis()
    ax.set_xlim(0, 1)
    ax.set_xticks([0, 0.25, 0.5, 0.75, 1], ["0", "25", "50", "75", "100"])
    ax.set_xlabel("% of gold-standard interactions")
    ax.set_title(title, fontsize=8, loc="left")
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0)
    panel_letter(ax, letter, x=-0.06, y=1.08)


def main():
    edges, total = load_edges()
    names = pd.read_csv(DATA / "raw" / "net3_gene_ids.tsv", sep="\t", header=0, names=["id", "name"])
    edges.to_csv(NET.results / "network_edges.csv", index=False)
    print(edges.status.value_counts().to_string())

    use_style()
    fig = plt.figure(figsize=(7.2, 8.4))
    ax = fig.add_axes([0, 0.33, 1, 0.64])
    draw_network(ax, edges, dict(zip(names.id, names.name)), total)
    panel_letter(ax, "a", x=-0.02, y=1.0)
    out_bins, out_labels = [0, 5, 20, 50, 100, 1000], ["1–5", "6–20", "21–50", "51–100", ">100"]
    in_bins, in_labels = [0, 1, 2, 4, 100], ["1", "2", "3–4", "≥5"]
    left, right = fig.add_axes([0.17, 0.05, 0.31, 0.22]), fig.add_axes([0.67, 0.05, 0.31, 0.22])
    draw_bars(left, edges, "out_degree", out_bins, out_labels, "Targets of the regulating TF", "b")
    draw_bars(right, edges, "in_degree", in_bins, in_labels, "Regulators of the target gene", "c")
    save(fig, "network_ecoli")


if __name__ == "__main__":
    main()
