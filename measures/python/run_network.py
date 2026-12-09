import argparse
import os
from pathlib import Path

import numpy as np
import pandas as pd
from joblib import Parallel, delayed
from measures import DISCRETE, MEASURES, STATISTICS, TESTS

DATA = Path(os.environ.get("GRN_DATA", Path(__file__).resolve().parents[2] / "data"))
TFS = {"ecoli": 334, "insilico": 195}
SEED = 42


def pair_seed(tf, gene):
    return SEED + 100000 * int(tf[1:]) + int(gene[1:])


def score_row(tf, x, block, genes, function, self_value, row_seed):
    if row_seed:
        np.random.seed(int(tf[1:]))
    rows = []
    for j, gene in enumerate(genes):
        if gene == tf:
            rows.append((self_value, np.nan))
            continue
        if not row_seed:
            np.random.seed(pair_seed(tf, gene))
        try:
            result = function(x, np.ascontiguousarray(block[:, j]))
        except (ValueError, np.linalg.LinAlgError):
            result = np.nan
        rows.append(tuple(result) if np.ndim(result) else (result, np.nan))
    return np.array(rows, dtype=float)


def score_matrix(name, network, args):
    folder = DATA / network
    statistic = name in STATISTICS
    function = STATISTICS[name] if statistic else MEASURES[name]
    filename = "expression_discrete.tsv" if name in DISCRETE else "expression.tsv"
    expression = pd.read_csv(folder / filename, sep="\t")
    tfs = [f"G{i}" for i in range(1, TFS[network] + 1)][: args.tfs]
    positive = statistic or network == "insilico"
    genes = (folder / "targets.txt").read_text().split() if positive else list(expression.columns)
    genes = genes[: args.targets]
    block = expression[genes].to_numpy()
    self_value = np.nan if statistic else 1.0
    rows = Parallel(n_jobs=args.jobs)(
        delayed(score_row)(tf, expression[tf].to_numpy(), block, genes, function, self_value, statistic) for tf in tfs
    )
    values = np.stack(rows)
    args.output.mkdir(parents=True, exist_ok=True)
    for k, suffix in enumerate(("", "_significance")):
        if not np.isnan(values[..., k]).all():
            table = pd.DataFrame(values[..., k], index=tfs, columns=genes)
            table.to_excel(args.output / f"Result_{name}{suffix}.xlsx")


def test_pair(name, tf, gene, x, y):
    np.random.seed(pair_seed(tf, gene))
    statistic, p = TESTS[name](x, y)
    return tf, gene, statistic, p


def test_pairs(name, network, args):
    folder = DATA / network
    expression = pd.read_csv(folder / "expression.tsv", sep="\t")
    gold = pd.read_csv(folder / "gold_standard.tsv", sep="\t")
    pairs = gold[(gold.label == 1) & (gold.TF != gold.target)].head(args.pairs)
    rows = Parallel(n_jobs=args.jobs)(
        delayed(test_pair)(name, tf, gene, expression[tf].to_numpy(), expression[gene].to_numpy())
        for tf, gene in zip(pairs.TF, pairs.target)
    )
    args.output.mkdir(parents=True, exist_ok=True)
    table = pd.DataFrame(rows, columns=["Fator", "Gene", "stat", "p_value"])
    table.to_excel(args.output / f"Result_{name}_significance.xlsx", index=False)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("measures", nargs="*", metavar="measure", help=", ".join([*MEASURES, *STATISTICS]))
    parser.add_argument("--network", choices=TFS, default="ecoli")
    parser.add_argument("--pvalues", action="store_true", help="permutation p-values of the gold-standard regulations")
    parser.add_argument("--jobs", type=int, default=-1)
    parser.add_argument("--tfs", type=int, help="only the first TFs")
    parser.add_argument("--targets", type=int, help="only the first targets")
    parser.add_argument("--pairs", type=int, help="only the first regulations")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    args.output = args.output or DATA / args.network / ("pairs" if args.pvalues else "scores")
    names = args.measures or (list(TESTS) if args.pvalues else [*MEASURES, *STATISTICS])
    for name in names:
        (test_pairs if args.pvalues else score_matrix)(name, args.network, args)
        print(name, flush=True)


if __name__ == "__main__":
    main()
