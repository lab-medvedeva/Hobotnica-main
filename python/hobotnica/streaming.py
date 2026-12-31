"""H-score over a distance matrix that never exists in full.

The H-score needs global ranks, which cannot be produced from one block in
isolation. But it does not need the rank *matrix* -- only the in-class rank sum.
With average ranks,

    rank(v) = #{d < v} + (1 + #{d = v}) / 2

so the in-class rank sum over unordered pairs is

    S = sum_v  G[v] * ( C[v] + (H[v] + 1) / 2 )

where ``H[v]`` counts all pairs at value ``v``, ``G[v]`` counts the in-class
ones, and ``C[v]`` is the number of pairs strictly below ``v``. Both histograms
accumulate block by block in a single pass, so memory is O(distinct values)
instead of O(n^2).

**Exact for Kendall.** GADES defines the Kendall distance as
``n_discordant / C(n_features, 2)`` -- a rational with a known denominator. Pass
that denominator and every distance maps to an exact integer bin, so the result
is bit-identical to the in-memory computation, ties included. For a continuous
metric (euclidean, cosine) the values must be quantised, which makes the ranks
approximate; :func:`quantiser_for_kendall` exists to make the exact case easy to
reach for and the approximate case a deliberate choice.

Usage::

    acc = StreamingHScore(labels, denominator=n_genes * (n_genes - 1) // 2)
    for i0, i1, j0, j1 in blocks:                 # upper triangle only
        acc.add_block(D_block, i0, i1, j0, j1)
    acc.h_score()

What this does **not** give you is a permutation test: ``G`` depends on the
labels, so every shuffle would need another full pass over the blocks. Score the
full data this way and take the null from a subsample.
"""

from __future__ import annotations

import numpy as np

from .core import _align_annotation, h_score_bounds

__all__ = ["StreamingHScore", "quantiser_for_kendall", "blocked_h_score",
           "upper_triangle_blocks"]


def quantiser_for_kendall(n_features):
    """Exact denominator for GADES Kendall distances on ``n_features`` features.

    The distance is ``n_discordant / C(n_features, 2)``, so this is the value
    that turns every distance into an exact integer bin.
    """
    if n_features < 2:
        raise ValueError("n_features must be at least 2")
    return n_features * (n_features - 1) // 2


class StreamingHScore:
    """Accumulate the H-score from blocks of a distance matrix.

    Parameters
    ----------
    annotation : array-like of length n
        Class label per sample, in the order the distance matrix is indexed.
    denominator : int
        Distances are binned as ``round(d * denominator)``. For GADES Kendall
        use :func:`quantiser_for_kendall`, which makes the binning exact.
        Larger values cost memory (``denominator + 1`` int64 counters per
        histogram, two histograms) and buy resolution.

    Notes
    -----
    Blocks must together cover each unordered pair ``i < j`` exactly once.
    :meth:`add_block` enforces this for the two shapes that tile a symmetric
    matrix: a diagonal block contributes its strict upper triangle, an
    off-diagonal block contributes everything. The diagonal itself is never
    counted, which matches the in-memory implementation for a proper distance
    matrix.
    """

    def __init__(self, annotation, denominator):
        if denominator < 1:
            raise ValueError("denominator must be positive")

        labels = np.asarray(annotation)
        if labels.ndim != 1:
            raise ValueError(f"annotation must be 1-D, got shape {labels.shape}")

        self.classes, self._codes = np.unique(labels, return_inverse=True)
        if len(self.classes) < 2:
            raise ValueError("annotation must contain at least two distinct classes")

        self.n = len(labels)
        self.denominator = int(denominator)
        self._sizes = np.bincount(self._codes, minlength=len(self.classes)).astype(float)

        size = self.denominator + 1
        self._all = np.zeros(size, dtype=np.int64)
        self._inclass = np.zeros(size, dtype=np.int64)
        self._pairs_seen = 0

    # ------------------------------------------------------------------ input

    def _bins(self, block):
        keys = np.rint(np.asarray(block, dtype=np.float64) * self.denominator)
        if keys.size and (keys.min() < 0 or keys.max() > self.denominator):
            raise ValueError(
                "distance out of [0, 1] after scaling; the denominator does not "
                "match this metric's range"
            )
        return keys.astype(np.int64)

    def add_block(self, block, row_start, row_stop, col_start, col_stop):
        """Add the block ``D[row_start:row_stop, col_start:col_stop]``.

        A diagonal block (identical row and column range) contributes its strict
        upper triangle; an off-diagonal block contributes every entry. Pass only
        blocks with ``row_start <= col_start`` so the upper triangle is covered
        once.
        """
        block = np.asarray(block)
        expected = (row_stop - row_start, col_stop - col_start)
        if block.shape != expected:
            raise ValueError(f"block shape {block.shape} does not match {expected}")
        if row_start > col_start:
            raise ValueError(
                "pass upper-triangle blocks only (row_start <= col_start); "
                "the matrix is symmetric"
            )

        diagonal = (row_start, row_stop) == (col_start, col_stop)
        if diagonal:
            keep = np.triu_indices(block.shape[0], 1)
            values = block[keep]
            row_codes = self._codes[row_start:row_stop][keep[0]]
            col_codes = self._codes[col_start:col_stop][keep[1]]
        else:
            if row_stop > col_start:
                raise ValueError(
                    "off-diagonal blocks must not overlap the diagonal band; "
                    "split the block so ranges are either identical or disjoint"
                )
            values = block.ravel()
            row_codes = np.repeat(self._codes[row_start:row_stop], block.shape[1])
            col_codes = np.tile(self._codes[col_start:col_stop], block.shape[0])

        bins = self._bins(values)
        self._all += np.bincount(bins, minlength=self.denominator + 1)
        same = row_codes == col_codes
        if same.any():
            self._inclass += np.bincount(
                bins[same], minlength=self.denominator + 1
            )
        self._pairs_seen += bins.size

    # ----------------------------------------------------------------- output

    @property
    def pairs_seen(self):
        return self._pairs_seen

    @property
    def pairs_expected(self):
        return self.n * (self.n - 1) // 2

    def h_score(self, require_complete=True):
        """The H-score accumulated so far.

        Parameters
        ----------
        require_complete : bool
            Raise unless every unordered pair has been added.

            Turning this off does **not** give a valid H-score. The
            normalisation bounds are derived from the class sizes, i.e. from the
            full pair count, so a partially filled accumulator is scored against
            bounds it cannot reach and the result can exceed 1 or fall below the
            true value. It exists for inspecting a run in progress, not for
            reporting.
        """
        if require_complete and self._pairs_seen != self.pairs_expected:
            raise ValueError(
                f"{self._pairs_seen} pairs added but {self.pairs_expected} expected; "
                "blocks do not tile the upper triangle (pass "
                "require_complete=False to score anyway)"
            )

        below = np.cumsum(self._all) - self._all
        occupied = self._inclass > 0
        ranks = below[occupied] + (self._all[occupied] + 1) / 2.0
        # Both triangles are summed in the reference implementation, and the
        # matrix is symmetric, so each unordered pair counts twice.
        inclass_sum = 2.0 * float(np.dot(self._inclass[occupied], ranks))

        minimal, maximal, _ = h_score_bounds(self._sizes)
        if maximal == minimal:
            raise ValueError("degenerate annotation: H-score bounds coincide")
        return max(0.0, 1.0 - (inclass_sum - minimal) / (maximal - minimal))


def upper_triangle_blocks(n, block_size):
    """Block ranges ``(r0, r1, c0, c1)`` covering each pair ``i < j`` once."""
    if block_size < 1:
        raise ValueError("block_size must be positive")
    edges = list(range(0, n, block_size)) + [n]
    bounds = list(zip(edges[:-1], edges[1:]))
    for i, (r0, r1) in enumerate(bounds):
        for c0, c1 in bounds[i:]:
            yield r0, r1, c0, c1


def blocked_h_score(X, annotation, metric="kendall", block_size=5000,
                    backend="auto", denominator=None, progress=None):
    """H-score of ``annotation`` computed without ever holding the full matrix.

    Tiles the pairwise computation, so both host and device only ever see one
    ``block_size x block_size`` piece. This is what makes 10^5-cell groups
    reachable: the distance matrix for 130 000 cells would be 135 GB, while the
    blocks are megabytes and the accumulator is a pair of histograms.

    Parameters
    ----------
    X : ndarray or scipy.sparse matrix of shape (n_features, n_samples)
        Columns are the objects being compared, as everywhere in GADES.
    annotation : array-like of length n_samples
    metric : str
        ``'kendall'`` is exact here; see :class:`StreamingHScore`.
    block_size : int
        Larger blocks mean fewer launches and more device memory.
    backend : {'auto', 'gpu', 'cpu'}
    denominator : int, optional
        Binning denominator. Defaults to the exact Kendall one derived from
        ``X.shape[0]``; required for any other metric, where it sets the
        resolution of an *approximate* ranking.
    progress : callable, optional
        Called as ``progress(done_blocks, total_blocks)``.

    Returns
    -------
    float
    """
    from .distances import compute_distance

    n_features, n_samples = X.shape
    if denominator is None:
        if metric != "kendall":
            raise ValueError(
                f"metric={metric!r} has continuous values, so ranking from a "
                "histogram is approximate; pass an explicit denominator to say "
                "what resolution you accept"
            )
        denominator = quantiser_for_kendall(n_features)

    accumulator = StreamingHScore(annotation, denominator=denominator)
    blocks = list(upper_triangle_blocks(n_samples, block_size))

    for done, (r0, r1, c0, c1) in enumerate(blocks, start=1):
        if (r0, r1) == (c0, c1):
            block = compute_distance(X[:, r0:r1], metric=metric, backend=backend)
        else:
            block = _pairwise(X[:, r0:r1], X[:, c0:c1], metric, backend)
        accumulator.add_block(block, r0, r1, c0, c1)
        del block
        if progress is not None:
            progress(done, len(blocks))

    return accumulator.h_score()


def _pairwise(left, right, metric, backend):
    """Cross-block distances, via GADES when present and SciPy otherwise."""
    from .distances import compute_distance, has_gades

    if has_gades() and backend != "scipy":
        import gades

        return gades.pairwise_distance(left, right, metric=metric, backend=backend)

    # Fallback: score the concatenation and take the off-diagonal corner. The
    # metrics used here are pairwise-local, so this is exact, just wasteful.
    import scipy.sparse

    joined = (
        scipy.sparse.hstack([left, right], format="csc")
        if scipy.sparse.issparse(left)
        else np.hstack([left, right])
    )
    full = compute_distance(joined, metric=metric, backend=backend)
    return full[: left.shape[1], left.shape[1]:]
