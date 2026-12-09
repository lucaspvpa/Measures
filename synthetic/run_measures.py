import argparse
import sys

import numpy as np
import pandas as pd
from dataset import RAW, ROOT, SIZES, TARGETS, read_function
from functions import FUNCTIONS
from joblib import Parallel, delayed

sys.path.insert(0, str(ROOT / "measures" / "python"))
from measures import DISCRETE, MEASURES, TESTS

NAMES = [m for m in MEASURES if m not in DISCRETE] + ["KMERF"]


def measure_replicate(name, block):
    sys.path.insert(0, str(ROOT / "measures" / "python"))
    function = MEASURES.get(name) or TESTS[name]
    simulation, x = block.simulation.iloc[0], block.x.to_numpy()
    np.random.seed(simulation)
    values = [np.atleast_1d(function(x, block[y].to_numpy())) for y in TARGETS]
    return simulation, [v[0] for v in values], [v[1] if len(v) > 1 else np.nan for v in values]


def measure_function(name, n, function, args):
    data = read_function(n, function)
    blocks = [block for i, block in data.groupby("simulation") if i < args.replicates]
    rows = Parallel(n_jobs=args.jobs)(delayed(measure_replicate)(name, block) for block in blocks)
    tables = []
    for k in (1, 2):
        table = pd.DataFrame([row[k] for row in rows], columns=TARGETS)
        table.insert(0, "simulation", [row[0] for row in rows])
        table.insert(0, "function", function)
        tables.append(table)
    return tables


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("measures", nargs="*", metavar="measure", help=", ".join(NAMES))
    parser.add_argument("--n", type=int, choices=SIZES, required=True)
    parser.add_argument("--functions", nargs="+", choices=FUNCTIONS, default=list(FUNCTIONS))
    parser.add_argument("--replicates", type=int, default=1000)
    parser.add_argument("--jobs", type=int, default=-1)
    args = parser.parse_args()
    output = RAW / f"n{args.n}"
    for name in args.measures or NAMES:
        tables = [measure_function(name, args.n, function, args) for function in args.functions]
        for folder, parts in zip(("measure", "test"), zip(*tables)):
            table = pd.concat(parts)
            if table[TARGETS].notna().any(axis=None):
                (output / folder).mkdir(parents=True, exist_ok=True)
                table.to_csv(output / folder / f"{name}.csv", index=False)
        print(name, flush=True)


if __name__ == "__main__":
    main()
