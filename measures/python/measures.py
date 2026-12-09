import warnings

import numpy as np
from scipy.stats import kendalltau, pearsonr, spearmanr
from sklearn.feature_selection import mutual_info_regression
from sklearn.metrics import normalized_mutual_info_score

from rdc import rdc

warnings.filterwarnings("ignore")


def hyppo_test(name):
    def test(x, y):
        from hyppo import independence

        return getattr(independence, name)().test(x, y)[:2]

    return test


def hyppo_statistic(name):
    def statistic(x, y):
        from hyppo import independence

        value = getattr(independence, name)().statistic(x.reshape(-1, 1), y.reshape(-1, 1))
        return float(value[0] if isinstance(value, tuple) else value)

    return statistic


def linfoot(x, y):
    mi = mutual_info_regression(x.reshape(-1, 1), y, discrete_features=False, random_state=0)[0]
    return np.sqrt(1 - np.exp(-2 * mi))


MEASURES = {
    "pearson": pearsonr,
    "spearman": spearmanr,
    "kendalltau": kendalltau,
    "Distance_Correlation_euclidian": hyppo_test("Dcorr"),
    "Hilbert_Schmidt_Independence_Criterion": hyppo_test("Hsic"),
    "Linfoot_correlation": linfoot,
    "Randomized_Dependence_Coefficient": lambda x, y: rdc(y, x),
    "mutual_information_discrete": normalized_mutual_info_score,
}
DISCRETE = {"mutual_information_discrete"}
STATISTICS = {name: hyppo_statistic(name) for name in ("HHG", "MGC", "KMERF")}
TESTS = {name: hyppo_test(name) for name in ("HHG", "MGC", "KMERF")}
