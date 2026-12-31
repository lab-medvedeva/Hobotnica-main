"""Hobotnica -- rank statistics for comparing groups in a dataset.

The H-score quantifies how well an annotation (a grouping of samples) is
separated in the geometry of a pairwise distance matrix.  It needs no
classifier, no training split and no distributional assumption: distances
become ranks, and the in-class rank sum is normalised against its best and
worst attainable values.

    H = 1   in-class distances are all smaller than between-class distances
    H = 0   in-class distances are all larger
    H ~ .5  the annotation says nothing about the geometry

Quick start::

    import hobotnica, numpy as np

    expr = np.random.rand(2000, 60)          # genes x samples
    labels = ["ctrl"] * 30 + ["case"] * 30

    d = hobotnica.compute_distance(expr, metric="kendall")   # GADES if present
    print(hobotnica.h_score(d, labels))

    res = hobotnica.permutation_test(d, labels, n_permutations=1000)
    print(res)

This is a Python port of the R package ``Hobotnica``
(https://github.com/lab-medvedeva/Hobotnica-main), numerically identical to it, and
wired to GADES for GPU-accelerated distance matrices.
"""

from .core import h_score, h_score_bounds, h_score_from_ranks, rank_matrix
from .distances import METRICS, compute_distance, has_gades
from .permutation import PermutationResult, permutation_null, permutation_test
from .plotting import mds_embedding, plot_mds, plot_permutation_null
from .streaming import (StreamingHScore, blocked_h_score,
                        quantiser_for_kendall, upper_triangle_blocks)
from .signatures import (
    length_curve,
    random_signatures,
    signature_h_score,
    subset_features,
)

__version__ = "1.1.0"

__all__ = [
    "h_score",
    "h_score_from_ranks",
    "h_score_bounds",
    "rank_matrix",
    "compute_distance",
    "has_gades",
    "METRICS",
    "permutation_test",
    "permutation_null",
    "PermutationResult",
    "random_signatures",
    "signature_h_score",
    "subset_features",
    "length_curve",
    "StreamingHScore",
    "blocked_h_score",
    "upper_triangle_blocks",
    "quantiser_for_kendall",
    "mds_embedding",
    "plot_mds",
    "plot_permutation_null",
    "__version__",
]
