from itertools import combinations

import numpy as np
import pandas as pd
from scipy.stats import hypergeom, spearmanr

from common.config import LAMBDA, NETWORKS, RESULTS
from common.data import read_performance, read_ranks
from common.ilp import selected_measures
from common.measures import CAGC, LABELS
from common.stats import jaccard

METRICS = ["MRR", "coverage", "AUROC", "AUPRC", "per_gene_AUPRC"]
CLR_METRICS = ["clr_recall", "clr_FPR", "clr_precision", "AUROC_clr"]


def ilp_table(selected):
    common = set.intersection(*map(set, selected.values()))
    columns = {}
    for name, chosen in selected.items():
        net = NETWORKS[name]
        detected = read_ranks(net)[1].drop(columns=CAGC) <= net.top_n
        covered, detectable = detected[chosen].any(axis=1).sum(), detected.any(axis=1).sum()
        similarity = pd.DataFrame(jaccard(detected), detected.columns, detected.columns)
        pairs = [similarity.loc[a, b] for a, b in combinations(chosen, 2)]
        cv = pd.read_csv(net.results / "cross_validation.csv")
        cv = cv[np.isclose(cv.lam, LAMBDA) & (cv.n == net.top_n)].iloc[0]
        columns[net.title] = {
            "n": net.top_n,
            "lambda": LAMBDA,
            "selected": len(chosen),
            "shared": len(common),
            "measures": ", ".join(LABELS[m] for m in chosen),
            "regulations": len(detected),
            "detectable": detectable,
            "covered": covered,
            "covered_of_detectable_percent": round(100 * covered / detectable, 1),
            "covered_of_all_percent": round(100 * covered / len(detected), 1),
            "best_single_measure": LABELS[detected.sum().idxmax()],
            "best_single_coverage": detected.sum().max(),
            "cv_measures_per_fold": round(cv.k, 2),
            "cv_test_coverage_percent": round(100 * cv.test_coverage, 1),
            "cv_gain_points": round(100 * cv.gain, 2),
            "cv_gain_se_points": round(100 * cv.se, 2),
            "cv_jaccard": round(cv.jaccard, 2),
            "median_jaccard_selected": round(np.median(pairs), 2),
        }
    return pd.DataFrame(columns)


def correlation_table(tables, metrics, drop_cagc):
    rows = []
    for metric in metrics:
        a, b = (t[metric] for t in tables)
        rho, p = spearmanr(a, b)
        row = {"metric": metric, "rho": rho, "p": p}
        if drop_cagc:
            row |= dict(zip(("rho_without_CAGC", "p_without_CAGC"), spearmanr(a.drop(CAGC), b.drop(CAGC))))
            shared = set(a.nlargest(10).index) & set(b.nlargest(10).index)
            row |= {"shared_top10": len(shared), "which": ", ".join(sorted(LABELS[m] for m in shared))}
            row |= {"best_ecoli": LABELS[a.idxmax()], "best_insilico": LABELS[b.idxmax()]}
        rows.append(row)
    return pd.DataFrame(rows)


def best_measures(tables, count=5):
    ranks = {
        title: t[METRICS[:4]].rank(ascending=False, method="min").astype(int).mean(axis=1)
        for title, t in tables.items()
    }
    ranks["Both"] = pd.concat(ranks, axis=1).mean(axis=1)
    blocks = []
    for title, mean_rank in ranks.items():
        order = mean_rank.sort_values(kind="stable").index
        order = sorted(order, key=lambda m: (mean_rank[m], -tables["In silico"].MRR[m]))[:count]
        block = pd.DataFrame({"ranking": title, "measure": [LABELS[m] for m in order], "mean_rank": mean_rank[order]})
        for source in [title] if title in tables else tables:
            block = block.join(tables[source][METRICS[:4]].add_suffix(f" ({source})"))
        blocks.append(block)
    return pd.concat(blocks)


def main():
    folder = RESULTS / "comparison"
    folder.mkdir(parents=True, exist_ok=True)
    ecoli, insilico = NETWORKS["ecoli"], NETWORKS["insilico"]
    selected = {net.name: selected_measures(net) for net in (ecoli, insilico)}
    ilp = ilp_table(selected)
    shared = set(selected["ecoli"]) & set(selected["insilico"])
    p_shared = hypergeom.sf(len(shared) - 1, len(LABELS) - 10, len(selected["ecoli"]), len(selected["insilico"]))
    performance = read_performance(ecoli)
    tables = {"E. coli": performance, "In silico": read_performance(insilico).loc[performance.index]}
    for table in tables.values():
        table.drop(columns="name", inplace=True)
    performance_rho = correlation_table(tables.values(), METRICS, True)

    unique = [pd.read_csv(net.results / "unique_detections.csv", index_col="measure") for net in (ecoli, insilico)]
    unique_rho = correlation_table([unique[0], unique[1].loc[unique[0].index]], ["unique"], True)
    clr = [pd.read_csv(net.results / "clr_summary.csv").set_index("measure") for net in (ecoli, insilico)]
    clr_rho = correlation_table([clr[0], clr[1].loc[clr[0].index]], CLR_METRICS, False)

    ilp.to_csv(folder / "ilp.csv", index_label="item")
    pd.concat([performance_rho, unique_rho]).to_csv(folder / "rank_correlation.csv", index=False)
    clr_rho.to_csv(folder / "clr_correlation.csv", index=False)
    best_measures(tables).to_csv(folder / "best_measures.csv", index=False)
    print(ilp.to_string())
    print(f"shared measures: {len(shared)} (hypergeometric p = {p_shared:.3g})")
    print(pd.concat([performance_rho, unique_rho]).round(3).to_string(index=False))
    print(best_measures(tables).round(3).to_string(index=False))
    print(clr_rho.round(3).to_string(index=False))


if __name__ == "__main__":
    main()
