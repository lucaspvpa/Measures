import numpy as np
import pandas as pd

from .measures import ALIASES, CAGC, SIGNED, TESTS


def score_files(net):
    stems = [p.stem.removeprefix("Result_") for p in (net.data / "scores").glob("Result_*.xlsx")]
    stems.sort(key=str.lower if net.ignore_case else None)
    files = {"measure": {}, "test": {}, "pvalue": {}}
    for stem in stems:
        name = stem.removesuffix("_significance")
        kind = "pvalue" if name != stem else "test" if name in TESTS else "measure"
        files[kind][ALIASES.get(name, name)] = net.data / "scores" / f"Result_{stem}.xlsx"
    return files


def read_matrix(path):
    matrix = pd.read_excel(path)
    first = matrix.columns[0]
    if matrix[first].astype(str).str.match(r"^G\d+$").all():
        matrix = matrix.set_index(first)
    else:
        matrix.index = [f"G{i}" for i in range(1, len(matrix) + 1)]
    matrix.index = matrix.index.astype(str)
    matrix.columns = matrix.columns.astype(str)
    return matrix.apply(pd.to_numeric, errors="coerce")


def strength(matrix, name):
    return matrix if name in SIGNED or name in TESTS else matrix.abs()


def mask_self_pairs(matrix):
    values = matrix.to_numpy(float, copy=True)
    for i, tf in enumerate(matrix.index):
        if tf in matrix.columns:
            values[i, matrix.columns.get_loc(tf)] = np.nan
    return pd.DataFrame(values, index=matrix.index, columns=matrix.columns)


def rank_tfs(matrix, name):
    if name == CAGC:
        matrix = matrix.fillna(0)
    return mask_self_pairs(strength(matrix, name)).rank(axis=0, method="min", ascending=False)


def lookup(matrix, pairs):
    rows = matrix.index.get_indexer(pairs.TF)
    cols = matrix.columns.get_indexer(pairs.target)
    found = (rows >= 0) & (cols >= 0)
    values = np.full(len(pairs), np.nan)
    values[found] = matrix.to_numpy(float)[rows[found], cols[found]]
    return values


def gold_standard(net):
    gold = pd.read_csv(net.data / "gold_standard.tsv", sep="\t")
    gold = gold[gold.TF != gold.target]
    targets = set(gold.target[gold.label == 1])
    return gold[gold.target.isin(targets)].reset_index(drop=True)


def target_genes(gold):
    return sorted(gold.target.unique(), key=lambda g: int(g[1:]))


def read_ranks(net):
    ranks = pd.read_csv(net.results / "ranks.csv")
    return ranks[["TF", "target"]], ranks.drop(columns=["TF", "target"])


def read_gold_scores(net):
    stored = np.load(net.data / "gold_scores.npz")
    measures = [str(m) for m in stored["measures"]]
    return gold_standard(net), measures, stored["scores"], stored["ranks"]


def read_performance(net):
    return pd.read_csv(net.results / "performance.csv").set_index("measure")
