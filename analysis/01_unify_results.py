import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from common.config import NETWORKS, network_parser
from common.data import gold_standard, lookup, rank_tfs, read_matrix, score_files, strength, target_genes
from common.measures import CAGC

NO_PVALUE = {"RCD", "RMD_bkr", "RMD_dss", "RMD_kendall", "RMD_spearman", "RMD_zeta1"}


def load_measure(name, path, net, gold, targets):
    matrix = read_matrix(path).reindex(index=net.tfs, columns=targets)
    values, ranks = lookup(matrix, gold), lookup(rank_tfs(matrix, name), gold)
    if name == CAGC and net.zero_fill_cagc:
        matrix = matrix.fillna(0)
    return values, lookup(strength(matrix, name), gold), ranks


def load_pvalues(path, pairs):
    return lookup(read_matrix(path), pairs)


def load_pair_files(net, pairs):
    columns = {}
    for path in sorted((net.data / "pairs").glob("Result_*_significance.xlsx")):
        table = pd.read_excel(path).drop_duplicates(["Fator", "Gene"])
        merged = pairs.merge(table, left_on=["TF", "target"], right_on=["Fator", "Gene"], how="left")
        columns[path.stem.removeprefix("Result_").removesuffix("_significance")] = merged.p_value.to_numpy()
    return columns


def main():
    parser = network_parser()
    parser.set_defaults(jobs=4)
    args = parser.parse_args()
    net = NETWORKS[args.network]
    gold, files = gold_standard(net), score_files(net)
    targets, names = target_genes(gold), list(files["measure"])

    loaded = Parallel(n_jobs=args.jobs)(
        delayed(load_measure)(m, path, net, gold, targets) for m, path in files["measure"].items()
    )
    values, scores, ranks = (np.column_stack(x) for x in zip(*loaded))
    np.savez(net.data / "gold_scores.npz", measures=names, scores=scores, ranks=ranks.astype(np.float32))

    positive = gold.label.to_numpy() == 1
    pairs = gold.loc[positive, ["TF", "target"]].reset_index(drop=True)
    for filename, block in (("ranks.csv", ranks), ("values.csv", values)):
        table = pd.concat([pairs, pd.DataFrame(block[positive], columns=names)], axis=1)
        table.to_csv(net.results / filename, index=False)

    tested = {m: path for m, path in files["pvalue"].items() if m not in NO_PVALUE}
    pvalues = Parallel(n_jobs=args.jobs)(delayed(load_pvalues)(path, pairs) for path in tested.values())
    columns = dict(zip(tested, pvalues)) | load_pair_files(net, pairs)
    pd.concat([pairs, pd.DataFrame(columns)], axis=1).to_csv(net.results / "pvalues.csv", index=False)
    print(f"{net.title}: {len(pairs)} regulations, {len(names)} measures, {len(columns)} tests")


if __name__ == "__main__":
    main()
