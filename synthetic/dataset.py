import os
import sys
import zipfile
from pathlib import Path

import pandas as pd

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
DATA = HERE / "data"
sys.path.insert(0, str(ROOT / "analysis"))
from common.config import RESULTS as OUTPUT

RAW = Path(os.environ.get("GRN_DATA", ROOT / "data")) / "synthetic"
RESULTS = OUTPUT / "synthetic"
SIZES = (50, 100, 1000)
TARGETS = ["y", "y_noise_0.3", "y_noise_0.65", "y_noise_1.0", "y_noise_1.65"]


def read_function(n, function):
    member = f"n{n}/{function}.csv"
    for path in sorted(DATA.glob(f"simulated_n{n}*.zip")):
        with zipfile.ZipFile(path) as archive:
            if member in archive.namelist():
                return pd.read_csv(archive.open(member))
    raise FileNotFoundError(f"{member} not found in {DATA}/simulated_n{n}*.zip")
