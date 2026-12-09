import zipfile

import numpy as np
import pandas as pd

from common.config import DATA, NETWORKS, network_parser
from common.data import target_genes

RAW = DATA / "raw"


def read_gold(number):
    path = RAW / f"DREAM5_NetworkInference_GoldStandard_Network{number}.tsv"
    gold = pd.read_csv(path, sep="\t", header=None, names=["TF", "target", "label"], dtype=str)
    gold = gold[gold.TF.str.match(r"^G\d+$") & (gold.TF != gold.target)]
    return gold.astype({"label": int})


def discretize(column):
    from astroML.density_estimation import bayesian_blocks
    from astropy import log

    log.setLevel("ERROR")
    values = column.to_numpy()
    return np.digitize(values, bayesian_blocks(values))


def main():
    parser = network_parser()
    parser.add_argument("--discretize", action="store_true")
    args = parser.parse_args()
    net = NETWORKS[args.network]
    with zipfile.ZipFile(net.data / f"dream5_{net.name}.zip") as archive:
        archive.extractall(RAW)

    expression = pd.read_csv(RAW / f"net{net.dream5_id}_expression_data.tsv", sep="\t")
    expression.to_csv(net.data / "expression.tsv", sep="\t", index=False)
    gold = read_gold(net.dream5_id)
    gold.to_csv(net.data / "gold_standard.tsv", sep="\t", index=False)
    targets = target_genes(gold[gold.label == 1])
    (net.data / "targets.txt").write_text("\n".join(targets) + "\n")
    if args.discretize:
        expression.apply(discretize).to_csv(net.data / "expression_discrete.tsv", sep="\t", index=False)
    print(f"{net.title}: {len(expression)} samples, {gold.label.sum()} regulations, {len(targets)} targets")


if __name__ == "__main__":
    main()
