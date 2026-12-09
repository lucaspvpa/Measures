import numpy as np
from scipy.optimize import Bounds, LinearConstraint, milp
from scipy.sparse import csr_matrix, hstack, identity

from .config import LAMBDA
from .data import read_performance, read_ranks
from .measures import CAGC


def measure_weights(mrr, auprc):
    a, b = 1 / np.asarray(mrr), 1 / np.asarray(auprc)
    return 0.5 * a / a.mean() + 0.5 * b / b.mean()


def solve(detected, lam, weights, size=None):
    detected = detected[detected.any(1)]
    patterns, counts = np.unique(detected, axis=0, return_counts=True)
    n, m = patterns.shape
    links = hstack([-csr_matrix(patterns.astype(float)), identity(n)])
    constraints = [LinearConstraint(links, -np.inf, 0)]
    if size is not None:
        lam = 0
        constraints.append(LinearConstraint(np.r_[np.ones(m), np.zeros(n)], size, size))
    result = milp(
        np.r_[lam * np.asarray(weights), -counts / len(detected)],
        constraints=constraints,
        integrality=np.r_[np.ones(m), np.zeros(n)],
        bounds=Bounds(0, 1),
        options={"mip_rel_gap": 1e-7},
    )
    if result.x is None:
        raise RuntimeError(result.message)
    return [j for j in range(m) if result.x[j] > 0.5]


def eligible(net):
    ranks = read_ranks(net)[1].drop(columns=CAGC)
    performance = read_performance(net).loc[ranks.columns]
    return ranks <= net.top_n, measure_weights(performance.MRR, performance.AUPRC)


def selected_measures(net, lam=LAMBDA):
    detected, weights = eligible(net)
    return [detected.columns[j] for j in solve(detected.to_numpy(), lam, weights)]
