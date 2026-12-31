"""Significance of an H-score by label permutation.

The null hypothesis is that the annotation is unrelated to the geometry of the
distance matrix.  Shuffling the labels (class sizes preserved) samples from
that null directly.

The distance matrix is ranked once and reused for every permutation, and
permutations are evaluated in batched matrix products, so a few thousand
permutations on a few thousand samples take seconds rather than hours.
"""

from __future__ import annotations

from dataclasses import dataclass, field

import numpy as np

from .core import _align_annotation, _as_matrix, h_score_bounds, rank_matrix

__all__ = ["PermutationResult", "permutation_null", "permutation_test"]


@dataclass
class PermutationResult:
    """Outcome of :func:`permutation_test`."""

    h_score: float
    null: np.ndarray = field(repr=False)
    p_value: float
    z_score: float
    null_mean: float
    null_std: float
    n_permutations: int
    alternative: str = "greater"

    def __str__(self):  # pragma: no cover - cosmetic
        arrow = {"greater": ">", "less": "<", "two-sided": "!="}[self.alternative]
        return (
            f"H = {self.h_score:.4f}   null = {self.null_mean:.4f} "
            f"+/- {self.null_std:.4f}   z = {self.z_score:.2f}   "
            f"p({arrow} null) = {self.p_value:.3g}  "
            f"({self.n_permutations} permutations)"
        )


def _inclass_sums(ranks, codes_batch, n_classes):
    """In-class rank sums for a batch of label assignments.

    Parameters
    ----------
    ranks : (m, m) ndarray
    codes_batch : (batch, m) int ndarray
        Integer class codes, one row per permutation.
    """
    batch, m = codes_batch.shape

    # One-hot membership for the whole batch, laid out as (m, batch * n_classes)
    # so a single GEMM covers every permutation in the batch.
    membership = np.zeros((m, batch * n_classes), dtype=np.float64)
    rows = np.tile(np.arange(m), batch)
    cols = (np.repeat(np.arange(batch), m) * n_classes) + codes_batch.ravel()
    membership[rows, cols] = 1.0

    product = ranks @ membership                       # (m, batch * n_classes)
    per_class = np.einsum("ij,ij->j", membership, product)
    return per_class.reshape(batch, n_classes).sum(axis=1)


def permutation_null(
    dist_matrix,
    annotation,
    n_permutations=0,
    random_state=None,
    batch_size=64,
    ranks=None,
):
    """Sample the null distribution of the H-score by shuffling labels.

    Parameters
    ----------
    dist_matrix : array-like of shape (m, m)
    annotation : array-like of length m
    n_permutations : int
        Number of shuffles.  ``0`` uses ``5 * m``, the default of
        ``Hobotnica::GenerateDistributionByPermutations``.
    random_state : int, numpy.random.Generator or None
    batch_size : int
        Permutations evaluated per matrix product.  Larger is faster and uses
        ``m * batch_size * n_classes * 8`` bytes of scratch.
    ranks : ndarray, optional
        Pre-computed :func:`~hobotnica.core.rank_matrix` output, to avoid
        re-ranking when several annotations are tested on one matrix.

    Returns
    -------
    numpy.ndarray of shape (n_permutations,)
    """
    values, index = _as_matrix(dist_matrix)
    labels = _align_annotation(annotation, index, values.shape[0])
    m = values.shape[0]

    if n_permutations == 0:
        n_permutations = 5 * m
    if n_permutations < 1:
        raise ValueError("n_permutations must be positive")

    if ranks is None:
        ranks = rank_matrix(values)
    ranks = np.asarray(ranks, dtype=np.float64)

    classes, codes = np.unique(labels, return_inverse=True)
    if len(classes) < 2:
        raise ValueError("annotation must contain at least two distinct classes")
    sizes = np.bincount(codes, minlength=len(classes)).astype(np.float64)

    # Class sizes are permutation-invariant, so the bounds are computed once.
    minimal, maximal, _ = h_score_bounds(sizes)
    if maximal == minimal:
        raise ValueError("degenerate annotation: H-score bounds coincide")

    rng = np.random.default_rng(random_state)
    out = np.empty(n_permutations, dtype=np.float64)

    done = 0
    while done < n_permutations:
        batch = min(batch_size, n_permutations - done)
        codes_batch = np.stack([rng.permutation(codes) for _ in range(batch)])
        sums = _inclass_sums(ranks, codes_batch, len(classes))
        out[done : done + batch] = np.maximum(
            0.0, 1.0 - (sums - minimal) / (maximal - minimal)
        )
        done += batch

    return out


def permutation_test(
    dist_matrix,
    annotation,
    n_permutations=0,
    random_state=None,
    batch_size=64,
    ranks=None,
    alternative="greater",
):
    """H-score plus a permutation-based p-value and z-score.

    Parameters
    ----------
    alternative : {'greater', 'less', 'two-sided'}
        ``'greater'`` tests whether the annotation separates the samples
        better than chance -- the usual question for a biological label.
        ``'less'`` tests the opposite tail, where within-group distances are
        *larger* than between-group ones; an H-score significantly below 0.5
        means the samples are actively anti-clustered by the annotation, which
        is how over-correction shows up after batch correction.
        ``'two-sided'`` tests either direction.

    Notes
    -----
    p-values use the standard add-one estimate, e.g.
    ``(1 + #{null >= observed}) / (1 + n_permutations)`` for ``'greater'``, and
    are therefore bounded below by ``1 / (1 + n_permutations)``.  The z-score is
    signed and unbounded, so report it alongside when the observed H-score
    falls far outside the null.

    Returns
    -------
    PermutationResult
    """
    if alternative not in ("greater", "less", "two-sided"):
        raise ValueError(
            f"alternative must be 'greater', 'less' or 'two-sided', got {alternative!r}"
        )

    values, index = _as_matrix(dist_matrix)
    labels = _align_annotation(annotation, index, values.shape[0])

    if ranks is None:
        ranks = rank_matrix(values)

    from .core import h_score_from_ranks

    observed = h_score_from_ranks(ranks, labels)
    null = permutation_null(
        values,
        labels,
        n_permutations=n_permutations,
        random_state=random_state,
        batch_size=batch_size,
        ranks=ranks,
    )

    null_mean = float(null.mean())
    null_std = float(null.std(ddof=1)) if len(null) > 1 else 0.0
    n = len(null)

    if alternative == "greater":
        p_value = (1 + np.sum(null >= observed)) / (1 + n)
    elif alternative == "less":
        p_value = (1 + np.sum(null <= observed)) / (1 + n)
    else:
        deviation = abs(observed - null_mean)
        p_value = (1 + np.sum(np.abs(null - null_mean) >= deviation)) / (1 + n)

    z_score = float((observed - null_mean) / null_std) if null_std > 0 else np.inf

    return PermutationResult(
        h_score=observed,
        null=null,
        p_value=float(p_value),
        z_score=z_score,
        null_mean=null_mean,
        null_std=null_std,
        n_permutations=n,
        alternative=alternative,
    )
