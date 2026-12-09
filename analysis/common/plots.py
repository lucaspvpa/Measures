import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D

from .config import FIGURES

MM = 1 / 25.4
WIDE, MEDIUM = 174 * MM, 129 * MM
NAVY, ROSE, INK, MUTED = "#1d3c6e", "#c0392b", "#222222", "#5f6368"
GRID, GRAY = "#e3e6ea", "#9aa0a6"
FAMILY_COLOR = {
    "Rank": "#0072B2",
    "Covariance": "#D55E00",
    "Information theory": "#E69F00",
    "Copula": "#009E73",
    "Kernel / distance": "#CC79A7",
    "Other": "#9a9a9a",
}
FAMILY_MARKER = dict(zip(FAMILY_COLOR, "osD^PX"))
STYLE = {
    "font.family": "serif",
    "font.serif": ["STIXGeneral", "DejaVu Serif"],
    "mathtext.fontset": "stix",
    "font.size": 8,
    "axes.labelsize": 8.5,
    "xtick.labelsize": 7.5,
    "ytick.labelsize": 7.5,
    "legend.fontsize": 7.5,
    "axes.linewidth": 0.7,
    "axes.edgecolor": "#444444",
    "axes.labelcolor": INK,
    "text.color": INK,
    "xtick.color": "#444444",
    "ytick.color": "#444444",
    "xtick.major.width": 0.7,
    "ytick.major.width": 0.7,
    "xtick.major.size": 3,
    "ytick.major.size": 3,
    "axes.spines.top": False,
    "axes.spines.right": False,
    "axes.axisbelow": True,
    "pdf.fonttype": 42,
    "ps.fonttype": 42,
    "savefig.bbox": "tight",
    "savefig.pad_inches": 0.03,
    "legend.frameon": False,
}
CONNECTOR = {"arrowstyle": "-", "color": "#8a8f98", "lw": 0.6}
BOX = {"boxstyle": "round,pad=0.35,rounding_size=0.25", "fc": "white", "ec": "#c9ced6", "lw": 0.6}


def use_style(**extra):
    plt.rcParams.update(STYLE | extra)


def save(fig, name):
    FIGURES.mkdir(parents=True, exist_ok=True)
    fig.savefig(FIGURES / f"{name}.pdf")
    fig.savefig(FIGURES / f"{name}.png", dpi=300)
    fig.savefig(FIGURES / f"{name}.tiff", dpi=600, pil_kwargs={"compression": "tiff_lzw"})
    plt.close(fig)


def panel_letter(ax, letter, x=-0.13, y=1.03):
    ax.text(x, y, letter, transform=ax.transAxes, fontsize=11, fontweight="bold", va="bottom")


def family_handles(families, size=6):
    return [
        Line2D([], [], marker=FAMILY_MARKER[f], ls="", color=FAMILY_COLOR[f], mec="white", ms=size, label=f)
        for f in FAMILY_COLOR
        if f in families
    ]
