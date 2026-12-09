import argparse
import os
import shutil
import sys
from dataclasses import dataclass
from pathlib import Path

if hasattr(sys.stdout, "reconfigure"):
    sys.stdout.reconfigure(encoding="utf-8")

ROOT = Path(__file__).resolve().parents[2]
DATA = Path(os.environ.get("GRN_DATA", ROOT / "data"))
RESULTS = Path(os.environ.get("GRN_RESULTS", ROOT / "output"))
FIGURES = RESULTS / "figures"
if not RESULTS.exists():
    shutil.copytree(ROOT / "results", RESULTS, ignore=shutil.ignore_patterns("figures", "extra", "power"))

LAMBDA = 0.01
LAMBDAS = (0.005, 0.01, 0.02, 0.05)
ALPHA = 0.05
SEED = 42


@dataclass(frozen=True)
class Network:
    name: str
    title: str
    dream5_id: int
    n_tfs: int
    top_n: int
    cv_max_n: int
    sensitivity: tuple
    zero_fill_cagc: bool
    ignore_case: bool

    @property
    def data(self):
        return DATA / self.name

    @property
    def results(self):
        path = RESULTS / self.name
        path.mkdir(parents=True, exist_ok=True)
        return path

    @property
    def tfs(self):
        return [f"G{i}" for i in range(1, self.n_tfs + 1)]


NETWORKS = {
    "ecoli": Network("ecoli", "E. coli", 3, 334, 27, 150, (17, 27, 34), False, True),
    "insilico": Network("insilico", "In silico", 1, 195, 16, 88, (16,), True, False),
}


def network_parser():
    parser = argparse.ArgumentParser()
    parser.add_argument("--network", choices=NETWORKS, default="ecoli")
    parser.add_argument("--jobs", type=int, default=-1)
    return parser
