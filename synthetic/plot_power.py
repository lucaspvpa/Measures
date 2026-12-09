import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import seaborn as sns
from dataset import RESULTS
from functions import LABELS as FUNCTIONS

from common.measures import LABELS

ALPHA = 0.01
COLUMNS = 4


def plot_function(power, function, n):
    names = sorted(power.measure.unique(), key=lambda m: LABELS[m].lower())
    rows = int(np.ceil(len(names) / COLUMNS))
    fig, axes = plt.subplots(rows, COLUMNS, figsize=(3.2 * COLUMNS, 2.6 * rows), sharey=True)
    color = sns.color_palette("RdBu_r", 7)[2]
    for ax, name in zip(axes.flat, names):
        curve = power[power.measure == name].sort_values("noise")
        ax.plot(curve.noise, curve.value, marker="o", linewidth=1.6, markersize=3.5, color=color)
        ax.axhline(ALPHA, linestyle="--", linewidth=0.9, color="black", alpha=0.6)
        ax.set_title(LABELS[name], fontsize=9)
        ax.set_ylim(0, 1)
        ax.grid(axis="y", linestyle="--", alpha=0.3)
        sns.despine(ax=ax, left=True, bottom=True)
    for ax in axes.flat[len(names) :]:
        ax.remove()
    fig.suptitle(f"Statistical power vs noise ({FUNCTIONS[function]}, n = {n}, $\\alpha$ = {ALPHA})", fontsize=13)
    fig.supxlabel("Noise level")
    fig.supylabel("Power")
    fig.tight_layout()
    output = RESULTS / "power" / f"n{n}"
    output.mkdir(parents=True, exist_ok=True)
    fig.savefig(output / f"{function}.png", dpi=150)
    plt.close(fig)


def main():
    sns.set_theme(style="white")
    plt.rcParams.update({"font.family": "serif", "font.size": 10, "axes.titlesize": 10, "axes.labelsize": 10})
    power = pd.read_csv(RESULTS / "power.csv")
    for (n, function), group in power.groupby(["n", "function"]):
        plot_function(group, function, n)


if __name__ == "__main__":
    main()
