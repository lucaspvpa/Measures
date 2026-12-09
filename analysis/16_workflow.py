import numpy as np
import pandas as pd
from matplotlib.colors import LinearSegmentedColormap, to_rgb
from matplotlib.patches import Circle, FancyArrowPatch, Polygon, Rectangle

from common.config import NETWORKS
from common.data import read_performance
from common.measures import CAGC
from common.plots import FAMILY_COLOR, MM, plt, save

NET = NETWORKS["ecoli"]
W, H, STEP, GAP = 188.0, 158.0, 36.0, 1.6
RIGHT, FAR_RIGHT = 102.0, 145.5
TOPS = [152.5 - k * (STEP + GAP) for k in range(4)]
FAMILIES = ["Rank", "Copula", "Covariance", "Information theory", "Kernel / distance", "Other"]
COLOR = FAMILY_COLOR | {"Other": "#8d8d8d"}
INK, MUTED, RED, GREEN = "#1a1a1a", "#5f5f5f", "#b2182b", "#009E73"
BACKGROUND, HEADER, BORDER = "#f8f7f3", "#ebe8e1", "#3a3a3a"
PANEL = {"b": "#2c5d8f", "c": "#D55E00", "d": GREEN, "e": "#8e1f1a"}
DIV = LinearSegmentedColormap.from_list("div", ["#2c5d8f", "#8fb3d3", "#f4f4f4", "#e5a28a", "#a8322d"])
SEQ = LinearSegmentedColormap.from_list("seq", ["#f6f6f6", "#c9d9e8", "#6f9cc4", "#2c5d8f", "#16304f"])
SHORT_TERMS = {
    "bacterial-type ": "",
    "nucleobase-containing compound biosynthetic process": "nucleobase biosynthesis",
    "flagellum-dependent cell motility": "flagellar motility",
}

plt.rcParams.update(
    {
        "font.family": "sans-serif",
        "font.sans-serif": ["Arial", "Helvetica", "Liberation Sans", "DejaVu Sans"],
        "mathtext.fontset": "custom",
        "mathtext.rm": "Arial",
        "mathtext.it": "Arial:italic",
        "font.size": 6,
        "axes.linewidth": 0.45,
        "xtick.major.width": 0.45,
        "ytick.major.width": 0.45,
        "xtick.major.size": 1.6,
        "ytick.major.size": 1.6,
        "xtick.labelsize": 5.2,
        "ytick.labelsize": 5.2,
        "axes.labelsize": 5.8,
        "axes.edgecolor": "#333333",
        "axes.spines.top": False,
        "axes.spines.right": False,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
        "savefig.pad_inches": 0.02,
    }
)
FIG = plt.figure(figsize=(W * MM, H * MM))
CANVAS = FIG.add_axes([0, 0, 1, 1], zorder=-1)
CANVAS.set_xlim(0, W)
CANVAS.set_ylim(0, H)
CANVAS.axis("off")


def axes(x, y, width, height, off=False):
    ax = FIG.add_axes([x / W, y / H, width / W, height / H])
    if off:
        ax.axis("off")
    return ax


def text(x, y, label, **style):
    CANVAS.text(x, y, label, **({"fontsize": 5.6, "color": INK, "zorder": 8} | style))


def panel(x, y, letter, title="", color=INK):
    text(x, y, letter, fontsize=9, fontweight="bold")
    text(x + 4.2, y, title, fontsize=7.0, fontweight="bold", color=color)


def arrow(start, end):
    style = {"arrowstyle": "-|>", "mutation_scale": 6, "color": BORDER, "lw": 0.7, "shrinkA": 0, "shrinkB": 0}
    CANVAS.add_patch(FancyArrowPatch(start, end, zorder=9, **style))


def step(y, number, title, x=2.0, width=94.0):
    middle = y + STEP - 2.7
    CANVAS.add_patch(Rectangle((x, y), width, STEP, fc=BACKGROUND, ec=BORDER, lw=0.7, zorder=0.5))
    CANVAS.add_patch(Rectangle((x, y + STEP - 5.4), width, 5.4, fc=HEADER, ec=BORDER, lw=0.7, zorder=0.6))
    text(x + 1.6, middle, f"{number}.", fontsize=7.0, fontweight="bold", va="center")
    text(x + width / 2, middle, title, fontsize=7.0, fontweight="bold", va="center", ha="center")


def small_network(x, y, scale, seed, color="#2c5d8f", size=8):
    rng = np.random.default_rng(seed)
    center = np.array([x, y])
    tfs = center + scale * np.array([[-3.0, 2.0], [0.6, 2.8], [3.4, 1.3]])
    targets = np.c_[x + scale * rng.uniform(-4.8, 4.8, size), y + scale * rng.uniform(-3.4, -0.2, size)]
    links = [(tfs[np.argmin(np.hypot(*(tfs - t).T))], t) for t in targets] + [(tfs[0], tfs[1])]
    for a, b in links:
        CANVAS.plot([a[0], b[0]], [a[1], b[1]], color="#9e9e9e", lw=0.35, zorder=3)
    for t in targets:
        CANVAS.add_patch(Circle(t, 0.6 * scale, fc="white", ec=color, lw=0.45, zorder=4))
    for t in tfs:
        CANVAS.add_patch(Circle(t, 0.9 * scale, fc=color, ec="white", lw=0.3, zorder=4))


def expression_block(expression):
    rng = np.random.default_rng(7)
    genes = rng.choice(expression.var().sort_values(ascending=False).index[:400], 26, replace=False)
    samples = np.sort(rng.choice(len(expression), 46, replace=False))
    block = expression.loc[samples, genes].T.to_numpy()
    block = (block - block.mean(1, keepdims=True)) / (block.std(1, keepdims=True) + 1e-9)
    block = block[np.argsort(np.linalg.svd(block, full_matrices=False)[0][:, 0])]
    return block[:, np.argsort(np.linalg.svd(block, full_matrices=False)[2][0])]


def step_data(expression):
    y0 = TOPS[0] - STEP
    step(y0, "I", "Expression data and gold standards")
    ax = axes(5.0, y0 + 11.0, 16.0, 15.5, off=True)
    ax.imshow(expression_block(expression), aspect="auto", cmap=DIV, vmin=-2.2, vmax=2.2, interpolation="nearest")
    small_network(27.0, y0 + 18.0, 0.8, seed=4)
    text(16.0, y0 + 7.6, "$\\it{E. coli}$ (DREAM5)", fontsize=5.8, fontweight="bold", ha="center")
    text(16.0, y0 + 4.8, "805 arrays · 4,511 genes", fontsize=4.7, ha="center")
    text(16.0, y0 + 2.4, "334 TFs · 2,066 regulations", fontsize=4.7, ha="center")
    text(5.0, y0 + 27.6, "expression", fontsize=4.6, color=MUTED)
    text(27.0, y0 + 11.8, "gold standard", fontsize=4.6, color=MUTED, ha="center")
    CANVAS.plot([36.5, 36.5], [y0 + 2.0, y0 + STEP - 7.5], color="#cfcbc2", lw=0.5)
    small_network(47.5, y0 + 19.0, 1.0, seed=11, color="#5b8db8")
    text(47.5, y0 + 11.8, "GeneNetWeaver", fontsize=4.6, color=MUTED, ha="center")
    text(47.5, y0 + 7.6, "$\\it{In\\ silico}$ (DREAM5)", fontsize=5.8, fontweight="bold", ha="center")
    text(47.5, y0 + 4.8, "805 arrays · 1,643 genes", fontsize=4.7, ha="center")
    text(47.5, y0 + 2.4, "195 TFs · 4,012 regulations", fontsize=4.7, ha="center")
    CANVAS.plot([58.5, 58.5], [y0 + 2.0, y0 + STEP - 7.5], color="#cfcbc2", lw=0.5)
    r2 = np.random.default_rng(3)
    fun = [lambda x: x, lambda x: 2 * x**2 - 1, lambda x: np.sin(3.2 * x)]
    for i, f in enumerate(fun):
        for j, sd in enumerate([0.05, 0.3, 0.7]):
            a = axes(61.5 + j * 10.8, y0 + 23.0 - i * 6.2, 9.2, 5.4, off=True)
            x = r2.uniform(-1, 1, 60)
            a.scatter(x, f(x) + sd * r2.normal(size=60), s=0.3, color="#444444", lw=0)
            a.set_xlim(-1.15, 1.15)
            a.set_ylim(-2.2, 2.2)
            a.add_patch(Rectangle((-1.15, -2.2), 2.3, 4.4, fc="white", ec="#c8c8c8", lw=0.3, zorder=-1))
    text(77.0, y0 + 29.5, "increasing noise →", fontsize=4.4, color=MUTED, ha="center", va="center")
    text(77.0, y0 + 7.6, "Simulated X–Y pairs", fontsize=5.8, fontweight="bold", ha="center")
    text(77.0, y0 + 4.8, "linear and nonlinear functions", fontsize=4.7, ha="center")
    text(77.0, y0 + 2.4, "× noise levels", fontsize=4.7, ha="center")


def step_quantification():
    y0 = TOPS[1] - STEP
    step(y0, "II", "Dependence quantification")
    t = np.linspace(0, 1, 40)
    r3 = np.random.default_rng(9)
    u = np.cumsum(r3.normal(size=40))
    v = 0.7 * u + 2.2 * np.sin(u / 1.5) + r3.normal(size=40)
    ax = axes(5.0, y0 + 9.0, 15.0, 17.0, off=True)
    ax.plot(t, (u - u.mean()) / u.std() + 2.2, color="#2c5d8f", lw=0.7)
    ax.plot(t, (v - v.mean()) / v.std() - 2.2, color="#a8322d", lw=0.7)
    text(12.5, y0 + 27.2, "TF profile", fontsize=4.8, color="#2c5d8f", ha="center")
    text(12.5, y0 + 7.2, "target profile", fontsize=4.8, color="#a8322d", ha="center")
    arrow((20.0, y0 + 17.5), (23.8, y0 + 17.5))
    text(31.4, y0 + 17.5, "$\\it{f}$(TF, target)", fontsize=6.6, ha="center", va="center")
    text(31.4, y0 + 13.6, "every TF–gene pair", fontsize=4.6, color=MUTED, ha="center", va="center")
    arrow((39.2, y0 + 17.5), (43.8, y0 + 17.5))
    counts = {"Rank": 16, "Copula": 10, "Covariance": 8, "Information theory": 5, "Kernel / distance": 5, "Other": 4}
    for k, family in enumerate(FAMILIES):
        y = y0 + 26.5 - k * 3.3
        for q in range(counts[family]):
            CANVAS.add_patch(Rectangle((45.5 + q * 1.3, y - 0.95), 1.05, 1.9, fc=COLOR[family], ec="none", zorder=3))
        text(45.5 + counts[family] * 1.3 + 0.9, y, f"{family.lower()} ({counts[family]})", fontsize=4.8, va="center")
    text(45.5, y0 + 4.0, "48 quantifiers: 39 measures + 9 tests", fontsize=4.8, color=MUTED, va="center")


def step_ranking(curve):
    y0 = TOPS[2] - STEP
    step(y0, "III", "Ranking and top-$\\it{n}$ selection")
    ax = axes(5.0, y0 + 7.0, 12.0, 19.5, off=True)
    scores = np.random.default_rng(1).beta(1.1, 4, size=(13, 8))
    scores[:, 4] = np.sort(scores[:, 4])[::-1] * 1.4
    ax.imshow(scores, aspect="auto", cmap=SEQ, interpolation="nearest")
    ax.add_patch(Rectangle((3.5, -0.5), 1, 13, fc="none", ec=RED, lw=0.6))
    text(11.0, y0 + 27.6, "scores", fontsize=4.6, color=MUTED, ha="center")
    text(11.0, y0 + 5.6, "targets", fontsize=4.6, color=MUTED, ha="center", va="top")
    text(4.2, y0 + 16.8, "TFs", fontsize=4.6, color=MUTED, ha="right", va="center", rotation=90)
    arrow((18.5, y0 + 16.8), (23.0, y0 + 16.8))
    values = np.sort(np.random.default_rng(5).uniform(0.15, 1, 10))[::-1]
    for i, value in enumerate(values):
        CANVAS.add_patch(
            Rectangle(
                (24.5, y0 + 25.0 - i * 1.85),
                9.5 * value,
                1.3,
                fc="#2c5d8f" if i < 4 else "#cfcfcf",
                ec="none",
                zorder=3,
            )
        )
    CANVAS.plot([24.0, 35.0], [y0 + 25.0 - 3.5 * 1.85 - 0.2] * 2, color=RED, lw=0.6, ls=(0, (2, 1)), zorder=4)
    text(35.3, y0 + 25.0 - 3.5 * 1.85 - 0.2, "top-$\\it{n}$", fontsize=4.6, color=RED, va="center")
    text(29.0, y0 + 27.6, "TFs ranked per target", fontsize=4.6, color=MUTED, ha="center")
    arrow((40.5, y0 + 16.8), (45.0, y0 + 16.8))
    ax = axes(53.0, y0 + 8.5, 39.0, 17.0)
    ax.patch.set_alpha(0)
    ax.plot(curve["n"], curve["fraction"] * 100, color="#2c5d8f", lw=0.8)
    nk = NET.top_n
    fk = float(curve.loc[curve["n"] == nk, "fraction"].iloc[0]) * 100
    ax.plot([nk, nk], [0, fk], color=RED, lw=0.5, ls=(0, (2, 1)))
    ax.plot(nk, fk, "o", ms=2.4, color=RED, mec="white", mew=0.3)
    ax.text(nk + 6, fk - 14, f"knee, $\\it{{n}}$ = {nk}", fontsize=4.8, color=RED)
    ax.set_xlim(0, 200)
    ax.set_ylim(0, 100)
    ax.set_xlabel("$\\it{n}$", labelpad=0.5)
    ax.set_ylabel("regulations (%)", labelpad=1)
    ax.tick_params(labelsize=4.6)
    text(52.0, y0 + 27.6, "Kneedle cut-off ($\\it{n}$ = 16 in silico)", fontsize=4.6, color=MUTED)


def step_analyses():
    y0 = TOPS[3] - STEP
    step(y0, "IV", "Downstream analyses")
    centers = [13.5, 36.5, 59.5, 82.5]
    cy = y0 + 16.0
    tt = np.linspace(0, 1, 40)
    CANVAS.add_patch(Rectangle((centers[0] - 6, cy - 5.5), 12, 11, fc="white", ec="#9a9a9a", lw=0.4, zorder=2))
    for a_, c in [(0.22, PANEL["b"]), (0.4, "#6f9cc4"), (0.65, "#a9c3dc")]:
        CANVAS.plot(centers[0] - 5 + 10 * tt, cy - 4.5 + 9 * tt**a_, color=c, lw=0.7, zorder=3)
    CANVAS.plot(
        [centers[0] - 5, centers[0] + 5], [cy - 4.5, cy + 4.5], color="#9a9a9a", lw=0.4, ls=(0, (2, 1.5)), zorder=3
    )
    for dx, dy in [(-2.2, 1.3), (2.2, 1.3), (0, -2.2)]:
        CANVAS.add_patch(
            Circle((centers[1] + dx, cy + dy), 3.6, fc=(*to_rgb(PANEL["c"]), 0.18), ec=PANEL["c"], lw=0.6, zorder=3)
        )
    nodes = {
        0: (0, 4.6),
        1: (-3.2, 1.4),
        2: (3.0, 1.4),
        3: (-4.6, -1.8),
        4: (-1.4, -1.8),
        5: (1.6, -1.8),
        6: (4.6, -1.8),
        7: (0.2, -4.8),
    }
    for a_, b_ in [(0, 1), (0, 2), (1, 3), (1, 4), (2, 5), (2, 6), (4, 7), (5, 7)]:
        CANVAS.plot(
            [centers[2] + nodes[a_][0], centers[2] + nodes[b_][0]],
            [cy + nodes[a_][1], cy + nodes[b_][1]],
            color="#9e9e9e",
            lw=0.35,
            zorder=3,
        )
    for k, (dx, dy) in nodes.items():
        CANVAS.add_patch(
            Circle(
                (centers[2] + dx, cy + dy), 0.9, fc=GREEN if k in (0, 2, 5, 7) else "white", ec=GREEN, lw=0.45, zorder=4
            )
        )
    CANVAS.add_patch(Rectangle((centers[3] - 6, cy - 5.5), 12, 11, fc="white", ec="#9a9a9a", lw=0.4, zorder=2))
    xx = np.linspace(-3.2, 3.2, 80)
    X = centers[3] - 5.2 + 10.4 * (xx + 3.2) / 6.4
    Y = cy - 4.5 + 8.0 * np.exp(-(xx**2) / 2)
    CANVAS.plot(X, Y, color="#444444", lw=0.6, zorder=3)
    m = xx > 1.6
    CANVAS.fill_between(X[m], cy - 4.5, Y[m], color=PANEL["e"], lw=0, zorder=3)
    labels = [
        ("Benchmark", "MRR, AUROC, AUPRC,\nJaccard, power", "b"),
        ("Minimal subset", "weighted set-cover\nILP, λ by CV", "c"),
        ("Enrichment", "GO terms by\ndetection group", "d"),
        ("Significance", "CLR z-scores,\nBH FDR", "e"),
    ]
    for x_, (t1, t2, lp) in zip(centers, labels):
        text(x_, cy + 8.2, t1, fontsize=5.6, fontweight="bold", ha="center", color=PANEL[lp])
        text(x_, cy - 7.2, t2, fontsize=4.5, color=MUTED, ha="center", va="top", linespacing=1.1)
    for i in range(3):
        CANVAS.plot([centers[i] + 11.5, centers[i] + 11.5], [y0 + 2.0, y0 + STEP - 7.5], color="#cfcbc2", lw=0.5)


def step_arrows():
    for k in range(3):
        yb = TOPS[k] - STEP
        CANVAS.add_patch(
            Polygon([(47.0, yb + 0.3), (51.0, yb + 0.3), (49.0, yb - GAP - 0.3 + 0.2)], fc=BORDER, ec="none", zorder=10)
        )


def panel_benchmark(performance, jaccard):
    panel(RIGHT - 1.5, 154.6, "b", "Benchmark", PANEL["b"])
    p = performance.sort_values("AUPRC", ascending=False).reset_index(drop=True)
    ax = axes(RIGHT + 4.0, 125.0, 44.0, 25.0)
    x = np.arange(len(p))
    ax.vlines(x, p["AUPRC_low"], p["AUPRC_high"], color="#c4c4c4", lw=0.5)
    ax.scatter(x, p["AUPRC"], s=5, c=[COLOR[f] for f in p["family"]], lw=0, zorder=3)
    ax.set_xticks([])
    ax.set_xlim(-1, len(p))
    ax.set_ylabel("AUPRC (95% CI)", labelpad=1)
    ax.yaxis.set_major_locator(plt.MaxNLocator(4))
    ax.set_xlabel("39 measures (ranked)", labelpad=1.5)
    J = np.nan_to_num(jaccard.to_numpy(dtype=float), nan=0.5)
    order = np.argsort(np.linalg.eigh(J)[1][:, -2])
    ax = axes(RIGHT + 51.0, 125.5, 16.5, 16.5, off=True)
    ax.imshow(J[np.ix_(order, order)], cmap=SEQ, vmin=0.3, vmax=1, interpolation="nearest")
    text(RIGHT + 59.2, 124.0, "Jaccard overlap", fontsize=4.8, color=MUTED, ha="center", va="top")
    ax = axes(RIGHT + 75.5, 131.0, 9.5, 11.0)
    nz = np.linspace(0, 1, 30)
    for k, c in enumerate(["#0072B2", "#009E73", "#E69F00"]):
        ax.plot(nz, 1 / (1 + np.exp(9 * (nz - 0.25 * (k + 1)))), color=c, lw=0.7)
    ax.set_xticks([])
    ax.set_yticks([0, 1])
    ax.set_ylim(0, 1.05)
    ax.set_xlabel("noise", labelpad=1)
    ax.set_ylabel("power", labelpad=0)
    ax.tick_params(labelsize=4.4)
    text(RIGHT + 80.0, 145.5, "simulated", fontsize=4.6, color=MUTED, ha="center")
    handles = [plt.Line2D([], [], marker="o", ls="", ms=2.6, color=COLOR[f], label=f) for f in FAMILIES]
    FIG.legend(
        handles=handles,
        loc="lower left",
        bbox_to_anchor=((RIGHT + 4.0) / W, 113.5 / H),
        ncol=6,
        frameon=False,
        fontsize=4.6,
        handletextpad=0.05,
        columnspacing=0.7,
    )


def panel_subset(performance, selected, significant):
    panel(RIGHT - 1.5, 107.5, "c", "Minimal complementary subset", PANEL["c"])
    cols = [c for c in significant.columns if c in set(performance["measure"]) and c != CAGC]
    found = significant.loc[significant["label"] == 1, cols]
    found = found[found.sum(1) > 0]
    subset = found.iloc[np.random.default_rng(2).choice(len(found), 70, replace=False)]
    chosen = set(selected["measure"])
    columns = sorted(cols, key=lambda c: (c not in chosen, -subset[c].sum()))
    subset = subset[columns]
    subset = subset.iloc[np.lexsort([-subset.sum(1).to_numpy()] + [-subset[c].to_numpy() for c in columns[:10][::-1]])]
    family = dict(zip(performance["measure"], performance["family"]))
    image = np.ones((len(subset), len(columns), 3))
    for j, c in enumerate(columns):
        on = subset[c].to_numpy() == 1
        image[on, j] = np.array(to_rgb(COLOR[family[c]])) if c in chosen else np.array(to_rgb("#a8a8a8"))
    ax = axes(RIGHT + 3.5, 62.0, 20.0, 39.0, off=True)
    ax.imshow(image, aspect="auto", interpolation="nearest")
    ax.add_patch(Rectangle((-0.5, -0.5), 10, len(subset), fc="none", ec=INK, lw=0.6))
    text(RIGHT + 3.5, 102.0, "selected", fontsize=4.8, va="bottom")
    text(RIGHT + 13.5, 60.8, "measures", fontsize=4.8, color=MUTED, ha="center", va="top")
    text(RIGHT + 2.4, 81.5, "true regulations", fontsize=4.8, color=MUTED, rotation=90, ha="center", va="center")
    text(RIGHT + 25.5, 95.0, "max coverage $-$ $\\lambda$·cost", fontsize=5.0, va="center")
    text(RIGHT + 25.5, 90.6, "$\\lambda$ by 5×5 CV", fontsize=4.8, color=MUTED, va="center")
    text(RIGHT + 25.5, 82.0, "10", fontsize=13, fontweight="bold", color=PANEL["c"], va="center")
    text(RIGHT + 32.8, 82.5, "measures", fontsize=5.2, va="center")
    text(
        RIGHT + 25.5,
        73.5,
        "51.7% of the gold\nstandard\n(95.4% of detectable)",
        fontsize=4.9,
        va="center",
        linespacing=1.15,
    )


def panel_enrichment(go):
    panel(FAR_RIGHT - 1.5, 107.5, "d", "Functional enrichment", PANEL["d"])
    for i, (lab, c) in enumerate([("$\\it{k}$ = 0", "#d9d9d9"), ("1–37", "#9bcdb8"), ("> 37", GREEN)]):
        CANVAS.add_patch(Rectangle((FAR_RIGHT + 3.0 + i * 8.5, 98.6), 7.6, 2.2, fc=c, ec="none"))
        text(FAR_RIGHT + 6.8 + i * 8.5, 97.6, lab, fontsize=4.6, color=MUTED, ha="center", va="top")
    text(FAR_RIGHT + 3.0, 103.0, "targets by $\\it{k}$ (measures detecting them)", fontsize=4.7, color=MUTED)
    g = go[go["comparison"] == "consensus_vs_rest"].sort_values("q")
    g = g[(g["odds_ratio"] > 1) & ~g["name"].str.contains("organelle|archaeal|cilium")]
    g = g.drop_duplicates("genes").head(6)
    ax = axes(FAR_RIGHT + 20.0, 64.0, 20.5, 26.0)
    lo = np.log2(g["odds_ratio"].clip(upper=200).to_numpy())[::-1]
    yv = np.arange(len(lo))
    ax.hlines(yv, 0, lo, color="#9bcdb8", lw=1.0)
    ax.scatter(lo, yv, s=7, color=GREEN, lw=0, zorder=3)
    ax.set_yticks(yv)
    ax.set_yticklabels(
        [shorten(t) for t in g["name"][::-1]],
        fontsize=4.6,
    )
    ax.tick_params(axis="y", length=0, pad=1)
    ax.set_xlabel("log$_2$ odds ratio", labelpad=1)
    ax.set_xlim(0, max(lo) * 1.12)
    text(FAR_RIGHT + 3.0, 93.0, "$\\it{k}$ > 37 vs other targets (Fisher, BH)", fontsize=4.7, color=MUTED)


def panel_significance(clr):
    panel(RIGHT - 1.5, 53.5, "e", "Statistical significance (CLR)", PANEL["e"])
    ax = axes(RIGHT + 3.5, 25.0, 15.0, 19.0, off=True)
    Z = np.random.default_rng(6).beta(1.3, 4, size=(11, 12))
    ax.imshow(Z, aspect="auto", cmap=SEQ, interpolation="nearest")
    ax.add_patch(Rectangle((-0.5, 3.5), 12, 1, fc="none", ec="#8e1f1a", lw=0.5))
    ax.add_patch(Rectangle((6.5, -0.5), 1, 11, fc="none", ec="#8e1f1a", lw=0.5))
    ax.add_patch(Rectangle((6.5, 3.5), 1, 1, fc="#8e1f1a", ec="none"))
    text(RIGHT + 11.0, 23.6, "target $\\it{j}$", fontsize=4.6, color=MUTED, ha="center", va="top")
    text(RIGHT + 2.6, 34.5, "TF $\\it{i}$", fontsize=4.6, color=MUTED, ha="right", va="center", rotation=90)
    text(RIGHT + 21.5, 41.5, "$z_{ij}=\\sqrt{z_i^2+z_j^2}$", fontsize=7.4, va="center")
    text(
        RIGHT + 21.5,
        35.5,
        "robust $z$ within TF $i$\nand within target $j$",
        fontsize=4.8,
        color=MUTED,
        va="center",
        linespacing=1.15,
    )
    text(RIGHT + 21.5, 29.5, "χ²-mixture $p$, BH FDR", fontsize=4.8, color=MUTED, va="center")
    text(RIGHT + 21.5, 25.6, "balanced sample; vs permutation", fontsize=4.8, color=MUTED, va="center")
    ax = axes(RIGHT + 57.0, 9.0, 26.0, 37.0)
    m = clr["type"] == "measure"
    lim = [
        min(clr["AUROC_raw"].min(), clr["AUROC_clr"].min()) - 0.01,
        max(clr["AUROC_raw"].max(), clr["AUROC_clr"].max()) + 0.01,
    ]
    ax.plot(lim, lim, color="#bdbdbd", lw=0.45, ls=(0, (2, 1)))
    ax.scatter(clr.loc[m, "AUROC_raw"], clr.loc[m, "AUROC_clr"], s=6, color="#8e1f1a", lw=0, label="measures")
    ax.scatter(
        clr.loc[~m, "AUROC_raw"], clr.loc[~m, "AUROC_clr"], s=7, marker="^", color="#444444", lw=0, label="tests"
    )
    ax.set_xlim(lim)
    ax.set_ylim(lim)
    ax.xaxis.set_major_locator(plt.MaxNLocator(3))
    ax.yaxis.set_major_locator(plt.MaxNLocator(3))
    ax.set_xlabel("AUROC, raw score", labelpad=1)
    ax.set_ylabel("AUROC, CLR", labelpad=1)
    ax.legend(frameon=False, fontsize=4.8, loc="upper left", handletextpad=0.1, borderpad=0.1)
    text(
        RIGHT + 3.5,
        13.0,
        "Results shown for $\\it{E. coli}$; all analyses\nreplicated on the $\\it{in\\ silico}$ network.",
        fontsize=4.8,
        color=MUTED,
        va="center",
        linespacing=1.2,
    )


def shorten(term):
    for long, short in SHORT_TERMS.items():
        term = term.replace(long, short)
    return term


def main():
    results = NET.results
    performance = read_performance(NET).reset_index()
    jaccard = pd.read_csv(results / "jaccard.csv", index_col=0).drop(index=CAGC, columns=CAGC)
    clr = pd.read_csv(results / "clr_summary.csv")

    panel(0.6, 154.6, "a")
    step_data(pd.read_csv(NET.data / "expression.tsv", sep="\t"))
    step_quantification()
    step_ranking(pd.read_csv(results / "top_n_curve.csv"))
    step_analyses()
    step_arrows()
    panel_benchmark(performance, jaccard)
    panel_subset(performance, pd.read_csv(results / "ilp_selected.csv"), pd.read_csv(results / "clr_significant.csv"))
    panel_enrichment(pd.read_csv(results / "go_fisher.csv"))
    panel_significance(clr)
    save(FIG, "workflow")


if __name__ == "__main__":
    main()
