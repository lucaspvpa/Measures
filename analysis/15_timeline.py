import numpy as np
import pandas as pd
import seaborn as sns

from common.plots import plt, save

EVENTS = [
    ("Pearson Correlation", 1895, 5312, "Covariance"),
    ("Spearman Correlation", 1904, 11847, "Rank"),
    ("Kendall Correlation", 1938, 10278, "Rank"),
    ("Hoeffding", 1948, 900, "Rank"),
    ("Mutual Information", 1948, 173578, "Information theory"),
    ("Blomqvist", 1950, 470, "Rank"),
    ("Goodman-Kruskal Gamma", 1954, 5092, "Rank"),
    ("Goodman-Kruskal Tau", 1954, 5092, "Other"),
    ("Maximal Correlation Coefficient", 1959, 1180, "Covariance"),
    ("Gini Correlation", 1999, 256, "Rank"),
    ("Kallenberg V and TS2", 1999, 90, "Rank"),
    ("Empirical likelihood", 2003, 146, "Other"),
    ("Distance Correlation", 2007, 3665, "Distance"),
    ("HSIC", 2007, 1333, "Kernel"),
    ("Correlation along a generating curve", 2008, 57, "Covariance"),
    ("Bergsma-Dassios Tau", 2010, 211, "Rank"),
    ("Maximal Information Coefficient", 2011, 3882, "Information theory"),
    ("HHG", 2012, 323, "Distance"),
    ("RDC", 2013, 301, "Copula"),
    ("GMIC", 2013, 16, "Information theory"),
    ("Copula Correlation", 2013, 41, "Copula"),
    ("Vexler", 2014, 26, "Rank"),
    ("WWH", 2014, 42, "Rank"),
    ("CANOVA", 2015, 75, "Rank"),
    ("Copula Statistic", 2016, 1, "Copula"),
    ("Robust Copula Dependence", 2016, 32, "Copula"),
    ("Ball Covariance", 2017, 113, "Covariance"),
    ("TIC", 2018, 132, "Information theory"),
    ("KMERF", 2018, 3, "Kernel"),
    ("MGC", 2019, 40, "Distance"),
    ("Taba", 2019, 27, "Covariance"),
    ("TabWill", 2019, 27, "Covariance"),
    ("TabWill Rank", 2019, 27, "Rank"),
    ("Xi Correlation", 2020, 527, "Rank"),
    ("nlcor", 2020, 13, "Covariance"),
    ("Lancaster", 2022, 3, "Rank"),
    ("Rearranged dependence", 2023, 26, "Copula"),
    ("qad", 2022, 9, "Copula"),
    ("aLDG", 2024, 1, "Other"),
    ("g-correlation", 2024, 1, "Rank"),
    ("IRSD", 2025, 5, "Rank"),
]
GROUPS = ["Covariance", "Rank", "Information theory", "Other", "Distance", "Kernel", "Copula"]
LABELLED = 8


def main():
    events = pd.DataFrame(EVENTS, columns=["name", "year", "citations", "group"])
    size = np.log1p(events.citations)
    events["size"] = (size - size.min()) / (size.max() - size.min())
    position = {group: i for i, group in enumerate(events.group.unique())}

    sns.set_theme(style="white")
    plt.rcParams.update({"font.family": "serif", "font.size": 11, "axes.titlesize": 13, "axes.labelsize": 11})
    fig, ax = plt.subplots(figsize=(14, 5))
    sns.scatterplot(
        data=events,
        x="year",
        y="group",
        hue="group",
        size="size",
        sizes=(40, 400),
        palette=dict(zip(GROUPS, sns.color_palette("RdBu_r", len(GROUPS)))),
        edgecolor="black",
        linewidth=0.3,
        alpha=0.85,
        legend="brief",
        ax=ax,
    )
    for row in events.nlargest(LABELLED, "citations").itertuples():
        above = row.name == "Goodman-Kruskal Gamma"
        offset, text = (-0.4, row.name) if above else (0.1, f"\n{row.name}")
        ax.text(row.year, position[row.group] + offset, text, fontsize=8, ha="center", va="top")
    handles, labels = ax.get_legend_handles_labels()
    shown = len(position) + 1
    ax.legend(
        handles[:shown],
        labels[:shown],
        title="Method Class",
        bbox_to_anchor=(1.02, 1),
        loc="upper left",
        fontsize=10,
    )
    ax.set(title="Evolution of Dependence Measures", xlabel="Year", ylabel="")
    ax.grid(axis="x", linestyle="--", alpha=0.3)
    sns.despine(left=True, bottom=True)
    fig.tight_layout()
    save(fig, "timeline")


if __name__ == "__main__":
    main()
