import numpy as np
import pandas as pd
from matplotlib.patches import Patch
from scipy.stats import fisher_exact

from common.config import DATA, NETWORKS
from common.data import read_ranks
from common.measures import LABELS
from common.plots import (
    GRAY,
    GRID,
    INK,
    MEDIUM,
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
from common.stats import benjamini_hochberg

NET = NETWORKS["ecoli"]
CONSENSUS = 37
TERM_SIZE = (5, 500)
MAX_JACCARD = 0.5
MIN_TARGETS = 15
HARD = 5
HARD_MEASURES = 6
LIGHT = "#d9dce1"
ASPECTS = {"BP": "Biological process", "MF": "Molecular function", "CC": "Cellular component"}
TF_GROUPS = {
    "crp": ("#0072B2", "CRP"),
    "fnr": ("#E69F00", "FNR"),
    "fis": ("#009E73", "Fis"),
    "ihfA/B": ("#CC79A7", "IHF (A/B)"),
    "hns": ("#D55E00", "H-NS"),
    "other": (LIGHT, "Other TFs"),
}


def load_regulations():
    pairs, ranks = read_ranks(NET)
    detected = ranks <= NET.top_n
    names = pd.read_csv(DATA / "raw" / "net3_gene_ids.tsv", sep="\t", header=0, names=["id", "name"])
    names = dict(zip(names.id, names.name))
    return pairs.assign(k=detected.sum(axis=1), tf_name=pairs.TF.map(names)), detected


def test_terms(group, population, annotation):
    rows = []
    for (term, name, aspect), genes in (
        annotation[annotation.gene.isin(population)].groupby(["term", "name", "aspect"]).gene
    ):
        genes = set(genes)
        if not TERM_SIZE[0] <= len(genes) <= TERM_SIZE[1]:
            continue
        a, c = len(genes & group), len(genes - group)
        b, d = len(group) - a, len(population) - len(group) - c
        ratio, p = fisher_exact([[a, b], [c, d]])
        rows.append(
            (
                term,
                name,
                aspect,
                a,
                len(group),
                c,
                len(population) - len(group),
                ratio,
                p,
                " ".join(sorted(genes & group)),
            )
        )
    columns = ["term", "name", "aspect", "inside", "group_size", "outside", "rest_size", "odds_ratio", "p", "genes"]
    table = pd.DataFrame(rows, columns=columns)
    table["q"] = table.groupby("aspect").p.transform(benjamini_hochberg)
    return table.sort_values(["q", "p"])


def target_comparisons(regulations, annotation):
    k = regulations.groupby("target").k.max()
    population = set(k.index) & set(annotation.gene)
    detected = set(k.index[k >= 1]) & population
    consensus = set(k.index[k > CONSENSUS]) & population
    return {
        "consensus_vs_detected": test_terms(consensus, detected, annotation),
        "detected_vs_missed": test_terms(detected, population, annotation),
        "consensus_vs_rest": test_terms(consensus, population, annotation),
    }, {"consensus_vs_detected": detected, "detected_vs_missed": population}


def representative_terms(table, annotation, population):
    members = annotation[annotation.gene.isin(population)].groupby("term").gene.agg(set)
    chosen = []
    for term in table.term[table.q < 0.05]:
        genes = members[term]
        if all(len(genes & members[t]) / len(genes | members[t]) <= MAX_JACCARD for t in chosen):
            chosen.append(term)
    return chosen


def log_odds(row):
    a, c = row.inside + 0.5, row.outside + 0.5
    b, d = row.group_size - row.inside + 0.5, row.rest_size - row.outside + 0.5
    estimate, error = np.log(a * d / (b * c)), np.sqrt(1 / a + 1 / b + 1 / c + 1 / d)
    return np.array([estimate, estimate - 1.96 * error, estimate + 1.96 * error]) / np.log(2)


def draw_terms(ax, table, positions):
    limit, margin = 7, 7.6
    ax.axvline(0, color="#666666", lw=0.7, zorder=1)
    for term, y in positions.items():
        ax.axhline(y, color=GRID, lw=0.5, zorder=0)
        if term not in table.index:
            ax.text(margin, y, "not tested", va="center", fontsize=6, color=MUTED, style="italic")
            continue
        row = table.loc[term]
        estimate, low, high = np.clip(log_odds(row), -limit, limit)
        significant = row.q < 0.05
        color = (NAVY if estimate > 0 else ROSE) if significant else GRAY
        ax.plot([low, high], [y, y], color=color, lw=1.4, solid_capstyle="round", zorder=2)
        ax.plot(estimate, y, "o", ms=5, color=color, mec="white", mew=0.8, zorder=3)
        stars = "*" * sum(row.q < threshold for threshold in (0.05, 0.01, 0.001))
        text = f"{row.inside}/{row.inside + row.outside} {stars}"
        ax.text(margin, y, text, va="center", fontsize=6.4, color=INK if significant else MUTED)
    ax.set_xlim(-limit, limit)
    ax.set_xticks(range(-6, 7, 2))
    ax.set_xlabel("log$_2$ odds ratio (95% CI)")
    ax.text(-0.3, -0.9, "◀ less often", ha="right", fontsize=6.3, color=ROSE)
    ax.text(0.3, -0.9, "more often ▶", fontsize=6.3, color=NAVY)
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0)


def plot_targets(comparisons, populations, annotation):
    tables = {name: comparisons[name].set_index("term") for name in populations}
    chosen = [t for name in populations for t in representative_terms(comparisons[name], annotation, populations[name])]
    info = annotation.drop_duplicates("term").set_index("term")
    first = tables["consensus_vs_detected"]

    def position(term):
        effect = np.log2(first.odds_ratio[term] + 1e-9) if term in first.index else 0
        return list(ASPECTS).index(info.aspect[term]), -effect

    terms = sorted(dict.fromkeys(chosen), key=position)
    positions, headers, y = {}, {}, 0
    for aspect, title in ASPECTS.items():
        members = [t for t in terms if info.aspect[t] == aspect]
        if members:
            headers[title] = y
            positions |= {t: y + 1 + i for i, t in enumerate(members)}
            y += 1 + len(members)

    fig, axes = plt.subplots(1, 2, figsize=(WIDE, (y * 4.6 + 22) * MM), sharey=True, gridspec_kw={"wspace": 0.55})
    titles = [f"Consensus (>{CONSENSUS} of 39) vs detected by 1–{CONSENSUS}", "Detected (≥1 of 39) vs not detected"]
    for ax, table, title, letter in zip(axes, tables.values(), titles, "AB"):
        draw_terms(ax, table, positions)
        ax.set_title(title, fontsize=8, loc="left", pad=14)
        panel_letter(ax, letter, x=-0.06, y=1.005)
    labels = {info.name[t]: i for t, i in positions.items()} | headers
    axes[0].set_yticks(list(labels.values()), list(labels))
    for tick in axes[0].get_yticklabels()[len(positions) :]:
        tick.set_fontweight("bold")
    axes[0].set_ylim(y - 0.4, -1.4)
    entries = {
        "More frequent in the group (FDR < 0.05)": NAVY,
        "Less frequent in the group (FDR < 0.05)": ROSE,
        "Not significant": GRAY,
    }
    handles = [Line2D([], [], color=c, marker="o", lw=1.4, label=text) for text, c in entries.items()]
    fig.legend(handles=handles, loc="upper center", ncol=3, bbox_to_anchor=(0.5, 1.03), fontsize=6.8)
    save(fig, "go_targets")


def plot_tfs(regulations):
    table = regulations.groupby("tf_name").k.agg(
        targets="size", consensus=lambda k: (k > CONSENSUS).mean(), detected=lambda k: (k >= 1).mean()
    )
    table.to_csv(NET.results / "tf_detection.csv", index_label="TF")
    rho = table.targets.corr(table.detected, method="spearman")
    table = table[table.targets >= MIN_TARGETS].sort_values(["detected", "consensus"])
    y = np.arange(len(table))
    fig, ax = plt.subplots(figsize=(MEDIUM, (len(table) * 3.4 + 18) * MM))
    style = {"height": 0.72, "edgecolor": "white", "lw": 0.6}
    ax.barh(y, 100 * table.consensus, color=NAVY, height=0.72, label=f"Consensus (>{CONSENSUS} of 39)")
    partial = 100 * (table.detected - table.consensus)
    ax.barh(y, partial, left=100 * table.consensus, color="#8fb0d3", label=f"Detected by 1–{CONSENSUS}", **style)
    ax.barh(y, 100 * (1 - table.detected), left=100 * table.detected, color=LIGHT, label="Not detected", **style)
    for i, row in enumerate(table.itertuples()):
        ax.text(101.5, i, f"{100 * row.detected:.0f}%  (n = {row.targets})", va="center", fontsize=6.4, color=INK)
    ax.set_yticks(y, [f"$\\it{{{name}}}$" for name in table.index])
    ax.set_xlim(0, 100)
    ax.set_ylim(-0.6, len(table) - 0.4)
    ax.set_xlabel(f"Regulations of the TF (%), top-{NET.top_n}")
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0)
    ax.grid(axis="x", color=GRID, lw=0.6)
    ax.legend(loc="lower center", bbox_to_anchor=(0.45, 1.0), ncol=3, fontsize=6.8, handlelength=1.2, columnspacing=1)
    save(fig, "tf_detection")
    print(f"detection vs number of targets: Spearman rho = {rho:.2f}")


def test_hard_regulations(hard, detected):
    rows = []
    count = detected.sum()
    for measure in count.index[count >= 10]:
        for tf, members in hard.groupby("tf_name"):
            if len(members) < 5:
                continue
            a = int(detected.loc[members.index, measure].sum())
            b, c = count[measure] - a, len(members) - a
            ratio, p = fisher_exact([[a, b], [c, len(hard) - a - b - c]])
            rows.append((LABELS[measure], tf, a, count[measure], len(members), ratio, p))
    columns = ["measure", "TF", "found", "found_by_measure", "hard_of_TF", "odds_ratio", "p"]
    table = pd.DataFrame(rows, columns=columns)
    table["q"] = benjamini_hochberg(table.p)
    return table.sort_values("q")


def plot_complementary(regulations, detected):
    hard = regulations[regulations.k.between(1, HARD)]
    detected = detected.loc[hard.index]
    group = hard.tf_name.replace({"ihfA": "ihfA/B", "ihfB": "ihfA/B"})
    group = group.where(group.isin(TF_GROUPS), "other")
    test_hard_regulations(hard, detected).to_csv(NET.results / "hard_regulations_fisher.csv", index=False)

    top = detected.sum().sort_values(ascending=False).index[:HARD_MEASURES]
    bars = {"All hard regulations": group} | {LABELS[m]: group[detected[m]] for m in top}
    fig, ax = plt.subplots(figsize=(MEDIUM, (len(bars) * 6.5 + 20) * MM))
    for i, members in enumerate(bars.values()):
        share, left = 100 * members.value_counts(normalize=True), 0
        for tf, (color, _) in TF_GROUPS.items():
            width = share.get(tf, 0)
            ax.barh(i, width, left=left, color=color, height=0.66, edgecolor="white", lw=1)
            if width >= 7 and tf != "other":
                shade = "white" if tf in ("crp", "hns") else INK
                ax.text(left + width / 2, i, f"{width:.0f}%", ha="center", va="center", fontsize=6.2, color=shade)
            left += width
        ax.text(101.5, i, f"n = {len(members)}", va="center", fontsize=6.4)
    ax.set_yticks(range(len(bars)), list(bars))
    ax.get_yticklabels()[0].set_fontweight("bold")
    ax.axhline(0.5, color="#666666", lw=0.6)
    ax.set_ylim(len(bars) - 0.5, -0.6)
    ax.set_xlim(0, 100)
    ax.set_xlabel(f"Hard regulations (detected by 1–{HARD} of 39 measures) recovered, by TF (%)")
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0)
    handles = [Patch(color=color, label=label) for color, label in TF_GROUPS.values()]
    ax.legend(
        handles=handles,
        loc="lower center",
        bbox_to_anchor=(0.45, 1.0),
        ncol=6,
        fontsize=6.8,
        handlelength=1,
        columnspacing=0.9,
    )
    save(fig, "complementary_measures")


def main():
    annotation = pd.read_csv(NET.results / "go_annotation.tsv.gz", sep="\t")
    regulations, detected = load_regulations()
    comparisons, populations = target_comparisons(regulations, annotation)
    table = pd.concat(comparisons, names=["comparison"]).reset_index(level=0)
    table.to_csv(NET.results / "go_fisher.csv", index=False)
    print((table.q < 0.05).groupby(table.comparison).agg(["size", "sum"]).to_string())

    use_style()
    plot_targets(comparisons, populations, annotation)
    plot_tfs(regulations)
    plot_complementary(regulations, detected)


if __name__ == "__main__":
    main()
