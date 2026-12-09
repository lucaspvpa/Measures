from matplotlib.colors import to_rgb
from matplotlib.patches import Circle, FancyBboxPatch

from common.plots import FAMILY_COLOR, MM, plt, save, use_style

COLOR = FAMILY_COLOR | {"Other": "#8d8d8d"}
TITLE = {"Rank": "Rank-based", "Covariance": "Covariance-based", "Copula": "Copula-based"}
INK, ROOT, LINE = "#1f2328", "#3a3f45", "#5b6168"
WIDTH, GAP, ROW, HEIGHT, INDENT = 32.4, 2.5, 4.55, 3.55, 2.6

RANK = [
    ("Concordance", ["Kendall τ", "Goodman–Kruskal γ", "Bergsma–Dassios τ*"]),
    ("Correlation of ranks", ["Spearman ρ", "TaBaWil (rank)", "Lancaster correlation"]),
    ("Empirical distribution", ["Hoeffding D", "Hoeffding (refined)"]),
    ("Quadrant (median split)", ["Blomqvist β", "G-correlation"]),
    ("Ordering / nearest neighbour", ["Chatterjee ξ", "IRD"]),
    ("Local rank patterns", ["W2"]),
]
COPULA = [
    ("Copula density", ["Copula correlation", "RCD"]),
    ("Empirical copula", ["Copula statistic", "qad"]),
    ("Random projections", ["RDC"]),
    ("Rearranged measures (RMD)", ["RMD (BKR)", "RMD (DSS)", "RMD (Kendall)", "RMD (Spearman)", "RMD (ζ1)"]),
]
COVARIANCE = [
    ("Linear", ["Pearson r"]),
    ("Robust (median-centred)", ["TaBa", "TaBaWil"]),
    ("Rank-weighted", ["Gini correlation"]),
    ("Maximal / nonlinear", ["Maximal correlation (ACE)", "nlcor", "CAGC (principal curve)"]),
    ("Ball covariance", ["Ball correlation"]),
]
INFORMATION = [
    ("Mutual information", ["Mutual information (disc.)", "Linfoot correlation"]),
    ("Maximal information", ["MIC", "GMIC"]),
]
KERNEL = [("Kernel embedding", ["HSIC"]), ("Pairwise distances", ["Distance correlation"])]
OTHER = [("Predictive association (PRE)", ["Goodman–Kruskal τ"]), ("Local density", ["aLDG"])]
MEASURES = [
    [("Rank", RANK)],
    [("Copula", COPULA)],
    [("Covariance", COVARIANCE)],
    [("Information theory", INFORMATION), ("Kernel / distance", KERNEL), ("Other", OTHER)],
]
TESTS = [
    ("Rank", [("Smooth (Legendre)", ["Kallenberg V", "Kallenberg TS2"]), ("Ordering / neighbourhood", ["CANOVA"])]),
    ("Information theory", [(None, ["TIC"])]),
    ("Kernel / distance", [(None, ["HHG", "MGC", "KMERF"])]),
    ("Other", [("Empirical likelihood", ["EL", "Vexler"])]),
]
SECONDARY = {
    "TaBaWil (rank)": ["Covariance"],
    "Lancaster correlation": ["Covariance"],
    "Blomqvist β": ["Copula"],
    "RDC": ["Kernel / distance", "Covariance"],
    "RMD (Kendall)": ["Rank"],
    "RMD (Spearman)": ["Rank"],
    "Gini correlation": ["Rank"],
    "Ball correlation": ["Kernel / distance"],
    "aLDG": ["Kernel / distance"],
    "Kallenberg V": ["Copula"],
    "Kallenberg TS2": ["Copula"],
    "HHG": ["Rank"],
}


def tint(color, alpha):
    return tuple(1 - alpha + alpha * c for c in to_rgb(color))


def box(ax, x, y, width, height, face, edge=None, lw=0.0, radius=0.9):
    style = f"round,pad=0,rounding_size={radius}"
    ax.add_patch(
        FancyBboxPatch((x, y - height / 2), width, height, boxstyle=style, fc=face, ec=edge or face, lw=lw, zorder=3)
    )


def line(ax, xs, ys):
    ax.plot(xs, ys, color=LINE, lw=0.55, solid_capstyle="butt", solid_joinstyle="miter", zorder=1)


def text(ax, x, y, label, **style):
    ax.text(x, y, label, **({"va": "center_baseline", "color": INK, "zorder": 4} | style))


def bracket(ax, x, start, ys, end):
    line(ax, [x, x], [start, ys[-1]])
    for y in ys:
        line(ax, [x, end], [y, y])


def draw_family(ax, x, y, family, groups):
    color, top = COLOR[family], y
    size = sum(len(members) for _, members in groups)
    title = f"{TITLE.get(family, family)}  ({size})"
    box(ax, x, y, WIDTH, HEIGHT + 0.5, color, radius=1.0)
    text(ax, x + WIDTH / 2, y, title, ha="center", color="white", fontsize=6.9, fontweight="bold")
    y -= ROW + 0.35
    branches = []
    for group, members in groups:
        left = x + INDENT
        if group:
            box(ax, left, y, WIDTH - INDENT, HEIGHT, tint(color, 0.42), radius=0.8)
            text(ax, left + 1.3, y, group, fontsize=6.3, style="italic")
            branches.append(y)
            head, left = y, left + INDENT
            y -= ROW
        leaves = []
        for member in members:
            box(ax, left, y, x + WIDTH - left, HEIGHT, tint(color, 0.13), tint(color, 0.45), 0.45, 0.8)
            text(ax, left + 1.3, y, member, fontsize=6.4)
            for j, other in enumerate(reversed(SECONDARY.get(member, []))):
                center = (x + WIDTH - 1.65 - 2 * j, y)
                ax.add_patch(Circle(center, 0.72, fc=COLOR[other], ec="white", lw=0.4, zorder=5))
            leaves.append(y)
            y -= ROW
        if group:
            bracket(ax, x + INDENT * 1.55, head - HEIGHT / 2, leaves, left)
        else:
            branches += leaves
    bracket(ax, x + INDENT * 0.55, top - (HEIGHT + 0.5) / 2, branches, x + INDENT)
    return y


def draw_column(ax, x, y, families):
    heads = []
    for family, groups in families:
        heads.append(y)
        end = draw_family(ax, x, y, family, groups)
        y = end - 1.6
    if len(heads) > 1:
        bracket(ax, x - GAP / 2, heads[0], heads, x)
    return end


def main():
    use_style()
    fig = plt.figure()
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, 174)
    ax.set_aspect("equal")
    ax.axis("off")

    columns = [1.5 + i * (WIDTH + GAP) for i in range(5)]
    center = [x + WIDTH / 2 for x in columns]
    root, category, bar, family = -4.0, -14.0, -20.5, -25.5
    middle, split = (center[0] + center[4]) / 2, (root + category) / 2
    measures, tests = (center[0] + center[3]) / 2, center[4]

    box(ax, middle - 39, root, 78, 5.0, ROOT, radius=1.2)
    title = "Bivariate dependence quantifiers  (48)"
    text(ax, middle, root, title, ha="center", color="white", fontsize=7.6, fontweight="bold")
    line(ax, [middle, middle], [root - 2.5, split])
    line(ax, [measures, tests], [split, split])
    for x, label, width in ((measures, "Dependence measures  (39)", 56), (tests, "Independence tests  (9)", WIDTH)):
        line(ax, [x, x], [split, category + 2.2])
        box(ax, x - width / 2, category, width, 4.4, "#d9dde2", radius=1.1)
        text(ax, x, category, label, ha="center", fontsize=7.2, fontweight="bold")
    line(ax, [measures, measures], [category - 2.2, bar])
    line(ax, [center[0], center[3]], [bar, bar])
    line(ax, [tests, tests], [category - 2.2, family + 2.0])
    for x in center[:4]:
        line(ax, [x, x], [bar, family + 2.0])
    ends = [draw_column(ax, x, family, families) for x, families in zip(columns, [*MEASURES, TESTS])]

    y, x = min(ends) - 4.5, 45.5
    text(ax, 1.5, y, "Secondary nature (hybrid quantifiers):", fontsize=6.6, style="italic")
    for name in ("Rank", "Covariance", "Copula", "Kernel / distance"):
        ax.add_patch(Circle((x, y + 0.15), 0.85, fc=COLOR[name], ec="white", lw=0.4))
        text(ax, x + 1.7, y, TITLE.get(name, name), fontsize=6.6)
        x += 27
    ax.set_ylim(y - 3, 0)
    fig.set_size_inches(174 * MM, (3 - y) * MM)
    save(fig, "taxonomy")


if __name__ == "__main__":
    main()
