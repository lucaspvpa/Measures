import numpy as np
from scipy.stats import chi2, rankdata


def benjamini_hochberg(p):
    p = np.asarray(p, float)
    order = np.argsort(p)
    q = p[order] * len(p) / np.arange(1, len(p) + 1)
    q = np.minimum.accumulate(q[::-1])[::-1]
    out = np.empty(len(p))
    out[order] = np.minimum(q, 1)
    return out


def auroc(scores, y):
    ranks = rankdata(np.where(np.isnan(scores), -np.inf, scores))
    n1 = int(y.sum())
    return (ranks[y == 1].sum() - n1 * (n1 + 1) / 2) / (n1 * (len(y) - n1))


def roc_pr(y, weight, last):
    tp = np.cumsum(weight * y)[last]
    fp = np.cumsum(weight * (1 - y))[last]
    tpr, fpr = np.r_[0, tp / tp[-1]], np.r_[0, fp / fp[-1]]
    return np.trapezoid(tpr, fpr), np.sum(np.diff(tpr) * tp / np.maximum(tp + fp, 1e-300))


def average_precision(y_sorted):
    precision = np.cumsum(y_sorted) / np.arange(1, len(y_sorted) + 1)
    return precision[y_sorted == 1].sum() / y_sorted.sum()


def robust_z(x, axis):
    median = np.nanmedian(x, axis=axis, keepdims=True)
    mad = 1.4826 * np.nanmedian(np.abs(x - median), axis=axis, keepdims=True)
    sd = np.nanstd(x, axis=axis, keepdims=True)
    return (x - median) / np.where(mad > 0, mad, np.where(sd > 0, sd, np.nan))


def clr_score(x):
    z_gene = np.nan_to_num(np.clip(robust_z(x, 0), 0, None))
    z_tf = np.nan_to_num(np.clip(robust_z(x, 1), 0, None))
    score = np.sqrt(z_gene**2 + z_tf**2)
    score[np.isnan(x)] = np.nan
    return score


def clr_pvalue(score):
    c2 = np.asarray(score, float) ** 2
    p = 0.5 * chi2.sf(c2, 1) + 0.25 * chi2.sf(c2, 2)
    return np.where(c2 > 0, p, 1.0)


def wilson(p, n, z=1.96):
    center = (p + z**2 / (2 * n)) / (1 + z**2 / n)
    half = z * np.sqrt(p * (1 - p) / n + z**2 / (4 * n**2)) / (1 + z**2 / n)
    return center - half, center + half


def jaccard(detected):
    x = np.asarray(detected, float)
    shared = x.T @ x
    size = np.diag(shared)
    union = size[:, None] + size[None] - shared
    return np.where(union > 0, shared / np.maximum(union, 1), 1.0)


def normalize(v):
    v = np.asarray(v, float)
    return (v - v.min()) / (v.max() - v.min())


def kneedle(x, y):
    return int(x[np.argmax(normalize(y) - normalize(x))])


def penalized_kneedle(x, y, percentile, sensitivity=1.0):
    xn, yn = normalize(x), normalize(y)
    diff = yn - np.percentile(np.gradient(yn, xn), 100 * percentile) * xn
    window = max(3, int(len(diff) * 0.05))
    diff = np.convolve(diff, np.ones(window) / window, mode="same")
    peaks = [i for i in range(1, len(diff) - 1) if diff[i - 1] < diff[i] > diff[i + 1]]
    if not peaks:
        return int(x[np.argmax(diff)])
    above = [i for i in peaks if diff[i] > sensitivity * np.std(diff)]
    return int(x[above[0] if above else max(peaks, key=lambda i: diff[i])])
