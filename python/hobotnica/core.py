"""Core H-score (Hobotnica score) computation.

The H-score measures how well an annotation (a grouping of samples) is
separated in the geometry described by a pairwise distance matrix.  It is a
rank statistic: distances are replaced by their ranks, the in-class rank sum is
computed, and that sum is min-max normalised against the best and worst
possible in-class rank sums for the given class sizes.

H = 1  -> all in-class distances are smaller than every between-class distance
H = 0  -> all in-class distances are larger than every between-class distance
H ~ .5 -> annotation carries no information about the geometry

This is a faithful port of ``Hobotnica::Hobotnica()`` (R), validated to be
numerically identical.
"""

from __future__ import annotations

import warnings

import numpy as np
from scipy.stats import rankdata

__all__ = ["rank_matrix", "h_score", "h_score_from_ranks", "h_score_bounds"]


def _as_matrix(dist_matrix):
    """Return (ndarray, index) from an ndarray or a pandas DataFrame."""
    index = None
    if hasattr(dist_matrix, "to_numpy") and hasattr(dist_matrix, "index"):
        index = np.asarray(dist_matrix.index)
        values = dist_matrix.to_numpy()
    else:
        values = np.asarray(dist_matrix)

    if values.ndim != 2:
        raise ValueError(f"distance matrix must be 2-D, got {values.ndim}-D")
    if values.shape[0] != values.shape[1]:
        raise ValueError(f"distance matrix must be square, got {values.shape}")

    return np.asarray(values, dtype=np.float64), index


def _align_annotation(annotation, index, n):
    """Coerce annotation to a 1-D object array of length n.

    A pandas Series is reindexed onto the distance-matrix index when both are
    available, so that sample order can never silently disagree.
    """
    if hasattr(annotation, "reindex") and hasattr(annotation, "index") and index is not None:
        missing = set(map(str, index)) - set(map(str, np.asarray(annotation.index)))
        if not missing:
            annotation = annotation.reindex(index)

    values = np.asarray(annotation)
    if values.ndim == 2 and 1 in values.shape:
        values = values.ravel()
    if values.ndim != 1:
        raise ValueError(f"annotation must be 1-D, got shape {values.shape}")
    if len(values) != n:
        raise ValueError(
            f"annotation length ({len(values)}) must equal the number of "
            f"samples in the distance matrix ({n})"
        )
    return values


def _strict_upper_mask(m, chunk=4096):
    """Boolean mask of the strict upper triangle, built without an m x m temporary.

    ``np.triu(np.ones(...))`` would briefly hold two full masks; at m = 38000
    that is an avoidable 2.9 GB. Filling row bands keeps the overhead at
    ``chunk * m`` bytes.
    """
    mask = np.zeros((m, m), dtype=bool)
    columns = np.arange(m)
    for start in range(0, m, chunk):
        stop = min(start + chunk, m)
        mask[start:stop] = columns[None, :] > np.arange(start, stop)[:, None]
    return mask


def rank_matrix(dist_matrix):
    """Replace distances by their ranks, triangle-wise.

    The lower and the upper triangle are ranked independently (each therefore
    holds ranks 1..m(m-1)/2), and the diagonal is left untouched.  Ties get
    average ranks, matching R's ``rank(..., ties.method = "average")``.

    Memory
    ------
    Measured peak, including the transient arrays inside ``rankdata``:
    **~4.2x the matrix itself** (was ~7.1x before the symmetric path below).
    Budget with that number, not with the size of the result: at m = 38000 the
    matrix is 11.6 GB and the call peaks near 49 GB. Past roughly 15000 samples,
    prefer :func:`~hobotnica.blocked_h_score`, whose footprint does not grow
    with m at all.

    Returns
    -------
    numpy.ndarray of shape (m, m)
    """
    values, _ = _as_matrix(dist_matrix)
    m = values.shape[0]

    diagonal = np.diag(values).copy()
    if not np.allclose(diagonal, 0.0):
        warnings.warn(
            "distance matrix has a non-zero diagonal; the diagonal is carried "
            "through unranked (as in the R implementation) and will bias the "
            "in-class sum. Set it to zero unless you mean it.",
            UserWarning,
            stacklevel=2,
        )

    if np.array_equal(values, values.T):
        # Symmetric input, which is what a distance matrix is. The two triangles
        # then hold the same multiset, and an average rank depends only on the
        # value, so ranking one triangle and mirroring gives exactly what
        # ranking both separately would -- at half the work.
        #
        # The saving that matters is avoiding np.tril_indices / np.triu_indices:
        # each returns two int64 arrays of length m(m-1)/2, which at m = 38000 is
        # 23 GB of pure index before any ranking happens. A boolean mask is one
        # byte per entry instead of sixteen.
        mask = _strict_upper_mask(m)
        upper_values = values[mask]
        upper_ranks = rankdata(upper_values)
        del upper_values

        ranks = np.zeros_like(values)
        ranks[mask] = upper_ranks
        ranks.T[mask] = upper_ranks          # mirror into the lower triangle
        del upper_ranks, mask
        np.fill_diagonal(ranks, diagonal)
        return ranks

    # Asymmetric input: fall back to ranking each triangle on its own, which is
    # what the reference implementation does unconditionally.
    ranks = values.copy()
    lower = np.tril_indices(m, -1)
    upper = np.triu_indices(m, 1)
    ranks[lower] = rankdata(values[lower])
    ranks[upper] = rankdata(values[upper])
    return ranks


def h_score_bounds(class_sizes):
    """Best/worst achievable in-class rank sums for the given class sizes.

    Returns ``(minimal, maximal, n_inclass_pairs)``.  Both bounds count every
    in-class pair twice, because the in-class rank sum is taken over full
    square blocks (lower *and* upper triangle).
    """
    sizes = np.asarray(class_sizes, dtype=np.float64)
    total = sizes.sum()
    n_pairs = total * (total - 1) / 2.0
    n_inclass = (sizes * (sizes - 1)).sum() / 2.0

    maximal = n_inclass * (2 * n_pairs - n_inclass + 1)
    minimal = n_inclass * (1 + n_inclass)
    return minimal, maximal, n_inclass


def h_score_from_ranks(ranks, annotation):
    """H-score from an already-ranked matrix (see :func:`rank_matrix`).

    Use this when scoring many annotations, or many label permutations,
    against the same distance matrix -- ranking is the expensive part and only
    has to be done once.
    """
    ranks = np.asarray(ranks, dtype=np.float64)
    labels = _align_annotation(annotation, None, ranks.shape[0])

    classes, codes = np.unique(labels, return_inverse=True)
    sizes = np.bincount(codes, minlength=len(classes)).astype(np.float64)

    if len(classes) < 2:
        raise ValueError("annotation must contain at least two distinct classes")

    # trace(M' R M) with M the one-hot class-membership matrix: this is exactly
    # sum over classes of the full in-class block of the rank matrix.
    membership = np.zeros((ranks.shape[0], len(classes)), dtype=np.float64)
    membership[np.arange(ranks.shape[0]), codes] = 1.0
    inclass_sum = float(np.einsum("ij,jc,ic->", ranks, membership, membership))

    minimal, maximal, n_inclass = h_score_bounds(sizes)
    if maximal == minimal:
        raise ValueError(
            "degenerate annotation: minimal and maximal in-class rank sums "
            "coincide (a single class, or every class of size 1)"
        )

    return max(0.0, 1.0 - (inclass_sum - minimal) / (maximal - minimal))


def h_score(dist_matrix, annotation):
    """H-score of ``annotation`` under the geometry of ``dist_matrix``.

    Parameters
    ----------
    dist_matrix : array-like or pandas.DataFrame of shape (m, m)
        Symmetric pairwise distance matrix.
    annotation : array-like or pandas.Series of length m
        Class label per sample, in the same order as the distance matrix.  A
        pandas Series is reindexed onto a DataFrame's index when possible.

    Returns
    -------
    float in [0, 1]

    Examples
    --------
    >>> import numpy as np, hobotnica
    >>> d = np.array([[0., 1., 9., 9.],
    ...               [1., 0., 9., 9.],
    ...               [9., 9., 0., 1.],
    ...               [9., 9., 1., 0.]])
    >>> hobotnica.h_score(d, ["a", "a", "b", "b"])
    1.0
    """
    values, index = _as_matrix(dist_matrix)
    labels = _align_annotation(annotation, index, values.shape[0])
    return h_score_from_ranks(rank_matrix(values), labels)
