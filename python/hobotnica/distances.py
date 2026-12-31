"""Distance-matrix backends.

GADES (GPU/CPU, ``pip install ./python`` in this repository) is used when it is
importable; otherwise SciPy provides a pure-CPU fallback.  Both are addressed
through the same ``(metric, backend)`` interface so that H-score code never has
to branch on which one is present.

Throughout this package expression matrices are **features x samples**
(genes in rows, samples in columns), matching both GADES and the R Hobotnica
convention of gene names in ``rownames``.
"""

from __future__ import annotations

import numpy as np

__all__ = ["METRICS", "has_gades", "compute_distance"]

#: Metrics supported by every backend.
METRICS = ("euclidean", "cosine", "pearson", "manhattan", "spearman", "kendall")

_SCIPY_METRIC = {
    "euclidean": "euclidean",
    "cosine": "cosine",
    "pearson": "correlation",
    "manhattan": "cityblock",
}


def has_gades():
    """Whether the GADES backend is importable."""
    try:
        import gades  # noqa: F401
    except ImportError:
        return False
    return True


def _tied_pairs(values):
    """Number of index pairs tied in ``values`` (1-D)."""
    counts = np.unique(values, return_counts=True)[1].astype(np.float64)
    return float((counts * (counts - 1) / 2).sum())


def _kendall_discordant_fraction(samples):
    """Discordant-pair fraction between every pair of rows of ``samples``.

    GADES defines the Kendall distance as ``n_discordant / C(n, 2)``: ties
    count towards neither concordance nor discordance, and the denominator is
    the untied total.  SciPy reports tau-b, so the discordant count is
    recovered from tau-b plus the tie counts, which keeps the fallback
    O(n log n) per pair instead of O(n^2).
    """
    from scipy.stats import kendalltau

    m, n = samples.shape
    n_pairs = n * (n - 1) / 2.0
    ties = np.array([_tied_pairs(samples[i]) for i in range(m)])

    out = np.zeros((m, m), dtype=np.float64)
    for i in range(m):
        for j in range(i + 1, m):
            x, y = samples[i], samples[j]
            tau_b = kendalltau(x, y, variant="b").statistic
            # tau_b = (nc - nd) / sqrt((T - tx) * (T - ty))
            surplus = tau_b * np.sqrt((n_pairs - ties[i]) * (n_pairs - ties[j]))
            # pairs tied in x and y simultaneously
            both = _tied_pairs(
                np.unique(np.stack([x, y], axis=1), axis=0, return_inverse=True)[1]
            )
            untied = n_pairs - ties[i] - ties[j] + both
            out[i, j] = out[j, i] = (untied - surplus) / 2.0 / n_pairs
    return out


def _scipy_distance(X, metric):
    from scipy.spatial.distance import pdist, squareform

    # pdist works on rows; our samples are columns.
    samples = np.ascontiguousarray(np.asarray(X, dtype=np.float64).T)

    if metric in _SCIPY_METRIC:
        return squareform(pdist(samples, metric=_SCIPY_METRIC[metric]))

    if metric == "spearman":
        from scipy.stats import rankdata

        ranked = np.apply_along_axis(rankdata, 1, samples)
        return squareform(pdist(ranked, metric="correlation"))

    if metric == "kendall":
        return _kendall_discordant_fraction(samples)

    raise ValueError(f"unknown metric {metric!r}; supported: {', '.join(METRICS)}")


def compute_distance(X, metric="kendall", backend="auto"):
    """Pairwise distance matrix between the **columns** of ``X``.

    Parameters
    ----------
    X : ndarray or scipy.sparse matrix of shape (n_features, n_samples)
    metric : str
        One of :data:`METRICS`.
    backend : {'auto', 'gpu', 'cpu', 'scipy'}
        ``'auto'`` prefers GADES (GPU if a CUDA device is present) and falls
        back to SciPy.  ``'scipy'`` forces the fallback.

    Returns
    -------
    numpy.ndarray of shape (n_samples, n_samples)
    """
    if metric not in METRICS:
        raise ValueError(f"unknown metric {metric!r}; supported: {', '.join(METRICS)}")

    if backend == "scipy":
        import scipy.sparse

        if scipy.sparse.issparse(X):
            X = X.toarray()
        return _scipy_distance(X, metric)

    if not has_gades():
        if backend in ("gpu", "cpu"):
            raise RuntimeError(
                f"backend={backend!r} requires the GADES package "
                "(pip install ./python from the Hobotnica-GPU repository)"
            )
        import scipy.sparse

        if scipy.sparse.issparse(X):
            X = X.toarray()
        return _scipy_distance(X, metric)

    import gades
    import scipy.sparse

    if not scipy.sparse.issparse(X):
        X = np.asfortranarray(np.asarray(X, dtype=np.float64))
    return gades.distance(X, metric=metric, backend=backend)
