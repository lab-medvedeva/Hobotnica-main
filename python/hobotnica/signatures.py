"""Scoring gene signatures with the H-score.

A signature is a subset of features (genes).  Its H-score is the H-score of the
distance matrix built from the expression matrix restricted to that subset --
a direct measure of how well the signature separates the annotated groups,
with no classifier and no cross-validation involved.
"""

from __future__ import annotations

import numpy as np

from .core import h_score
from .distances import compute_distance

__all__ = [
    "random_signatures",
    "subset_features",
    "signature_h_score",
    "length_curve",
]


def _feature_names(expr):
    """Feature labels of a features x samples matrix."""
    if hasattr(expr, "index"):
        return np.asarray(expr.index)
    return np.arange(np.asarray(expr).shape[0])


def subset_features(expr, signature):
    """Restrict a features x samples matrix to ``signature``.

    Accepts feature names (for pandas input) or positional indices.
    """
    signature = np.asarray(signature)

    if hasattr(expr, "loc") and signature.dtype.kind not in "iub":
        return expr.loc[signature]
    if hasattr(expr, "iloc"):
        return expr.iloc[signature]

    if signature.dtype.kind not in "iub":
        raise TypeError(
            "signature holds feature names but expr has no index; pass a "
            "pandas DataFrame or use positional indices"
        )
    return expr[signature]


def random_signatures(
    expr,
    signature_length=100,
    n_signatures=0,
    random_state=None,
):
    """Draw random feature subsets, the null model for signature scoring.

    Mirrors ``Hobotnica::GenerateRandomSignatures``: sampling is without
    replacement within a signature, and ``n_signatures=0`` defaults to
    ``10 * n_features``.

    Parameters
    ----------
    expr : array-like of shape (n_features, n_samples), or a sequence of names
    signature_length : int
    n_signatures : int
    random_state : int, numpy.random.Generator or None

    Returns
    -------
    list of numpy.ndarray
    """
    if hasattr(expr, "shape") and len(getattr(expr, "shape", ())) == 2:
        names = _feature_names(expr)
    else:
        names = np.asarray(expr)

    n_features = len(names)
    if signature_length <= 0:
        raise ValueError("signature_length must be greater than zero")
    if signature_length > n_features:
        raise ValueError(
            f"signature_length ({signature_length}) exceeds the number of "
            f"features ({n_features})"
        )
    if n_signatures == 0:
        n_signatures = n_features * 10

    rng = np.random.default_rng(random_state)
    return [
        rng.choice(names, size=signature_length, replace=False)
        for _ in range(n_signatures)
    ]


def signature_h_score(
    expr,
    signature,
    annotation,
    metric="kendall",
    backend="auto",
    return_distance=False,
):
    """H-score of one signature.

    Parameters
    ----------
    expr : array-like of shape (n_features, n_samples)
        Expression matrix, features in rows and samples in columns.
    signature : sequence
        Feature names or positional indices.  ``None`` uses every feature.
    annotation : array-like of length n_samples
    metric : str
        Distance metric, see :data:`hobotnica.METRICS`.
    backend : str
        ``'auto'``, ``'gpu'``, ``'cpu'`` or ``'scipy'``.
    return_distance : bool
        Also return the distance matrix.

    Returns
    -------
    float, or (float, ndarray) when ``return_distance`` is set.
    """
    subset = expr if signature is None else subset_features(expr, signature)
    values = subset.to_numpy() if hasattr(subset, "to_numpy") else subset

    dist = compute_distance(values, metric=metric, backend=backend)
    score = h_score(dist, annotation)
    return (score, dist) if return_distance else score


def length_curve(
    expr,
    ranked_features,
    annotation,
    min_length=10,
    max_length=200,
    step=1,
    metric="kendall",
    backend="auto",
):
    """H-score as a function of signature length.

    Features are taken as the first ``length`` entries of ``ranked_features``
    (typically ordered by differential-expression significance), so the curve
    shows how many top genes are actually needed to separate the groups.

    This is the computation behind ``Hobotnica::LengthPlotter``, returned as
    data rather than a plot.

    Returns
    -------
    (lengths, scores) : tuple of numpy.ndarray
    """
    if min_length >= max_length:
        raise ValueError("max_length must be greater than min_length")
    ranked_features = np.asarray(ranked_features)
    if max_length > len(ranked_features):
        raise ValueError(
            f"max_length ({max_length}) exceeds the number of ranked features "
            f"({len(ranked_features)})"
        )

    lengths = np.arange(min_length, max_length + 1, step)
    scores = np.array(
        [
            signature_h_score(
                expr,
                ranked_features[:length],
                annotation,
                metric=metric,
                backend=backend,
            )
            for length in lengths
        ]
    )
    return lengths, scores
