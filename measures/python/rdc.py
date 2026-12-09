import numpy as np
from scipy.stats import rankdata


def rdc(x, y, f=np.sin, k=20, s=1 / 6):
    n = len(x)

    def project(values):
        copula = np.column_stack([rankdata(values, method="ordinal") / n, np.ones(n)])
        return copula, (s / 2) * np.random.randn(2, k)

    (cx, rx), (cy, ry) = project(x), project(y)
    c = np.cov(np.hstack([f(cx @ rx), f(cy @ ry)]).T)

    total, low, high = k, 1, k
    while True:
        cxx, cyy = c[:k, :k], c[total : total + k, total : total + k]
        cxy, cyx = c[:k, total : total + k], c[total : total + k, :k]
        eigs = np.linalg.eigvals(np.linalg.pinv(cxx) @ cxy @ (np.linalg.pinv(cyy) @ cyx))
        if not (np.all(np.isreal(eigs)) and 0 <= np.min(eigs) and np.max(eigs) <= 1):
            high -= 1
            k = (high + low) // 2
            continue
        if low == high:
            break
        low = k
        k = high if high == low + 1 else (high + low) // 2
    return np.sqrt(np.max(eigs))
