import argparse
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
from dataset import DATA
from functions import FUNCTIONS, NOISE


def simulate(function, low, high, n, replicates):
    blocks = []
    for i in range(replicates):
        x = np.random.uniform(low, high, n)
        y = function(x)
        columns = {"simulation": i, "x": x, "y": y}
        for level in NOISE:
            columns[f"y_noise_{level}"] = y + np.random.normal(0, level * np.std(y), n)
        blocks.append(pd.DataFrame(columns))
    return pd.concat(blocks, ignore_index=True)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--n", type=int, required=True)
    parser.add_argument("--replicates", type=int, default=1000)
    parser.add_argument("--seed", type=int, default=42)
    parser.add_argument("--output", type=Path, default=DATA / "generated")
    args = parser.parse_args()
    np.random.seed(args.seed)
    args.output.mkdir(parents=True, exist_ok=True)
    for name, (function, low, high) in FUNCTIONS.items():
        table = simulate(function, low, high, args.n, args.replicates)
        path = args.output / f"simulated_n{args.n}_{name}.zip"
        with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as archive:
            archive.writestr(f"n{args.n}/{name}.csv", table.to_csv(index=False))


if __name__ == "__main__":
    main()
