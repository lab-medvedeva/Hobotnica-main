"""Optional plotting helpers (require matplotlib).

Embeddings are returned as coordinates so they can be reused or styled freely;
the ``plot_*`` helpers are thin conveniences over them.
"""

from __future__ import annotations

import numpy as np

from .core import _as_matrix

__all__ = ["mds_embedding", "plot_mds", "plot_permutation_null"]


def mds_embedding(dist_matrix, n_components=2):
    """Classical (Torgerson) MDS -- the equivalent of R's ``cmdscale``.

    Returns
    -------
    (coords, eigenvalues) : ndarray of shape (m, n_components), ndarray
    """
    values, _ = _as_matrix(dist_matrix)
    m = values.shape[0]

    centering = np.eye(m) - np.ones((m, m)) / m
    gram = -0.5 * centering @ (values ** 2) @ centering
    gram = (gram + gram.T) / 2.0

    eigenvalues, eigenvectors = np.linalg.eigh(gram)
    order = np.argsort(eigenvalues)[::-1]
    eigenvalues = eigenvalues[order]
    eigenvectors = eigenvectors[:, order]

    positive = np.clip(eigenvalues[:n_components], 0, None)
    coords = eigenvectors[:, :n_components] * np.sqrt(positive)
    return coords, eigenvalues


def plot_mds(dist_matrix, annotation, ax=None, title=None, **scatter_kwargs):
    """Scatter the first two classical-MDS coordinates, coloured by class."""
    import matplotlib.pyplot as plt

    coords, eigenvalues = mds_embedding(dist_matrix, n_components=2)
    labels = np.asarray(annotation)

    if ax is None:
        _, ax = plt.subplots(figsize=(6, 5))

    total = np.clip(eigenvalues, 0, None).sum()
    for cls in np.unique(labels):
        mask = labels == cls
        ax.scatter(coords[mask, 0], coords[mask, 1], label=str(cls), **scatter_kwargs)

    ax.set_xlabel(f"MDS 1 ({100 * max(eigenvalues[0], 0) / total:.1f}%)")
    ax.set_ylabel(f"MDS 2 ({100 * max(eigenvalues[1], 0) / total:.1f}%)")
    if title:
        ax.set_title(title)
    ax.legend(fontsize=8, frameon=False)
    return ax


def plot_permutation_null(result, ax=None, title=None):
    """Histogram of a :class:`~hobotnica.permutation.PermutationResult` null."""
    import matplotlib.pyplot as plt

    if ax is None:
        _, ax = plt.subplots(figsize=(6, 3.2))

    ax.hist(result.null, bins=40, color="#B0B7C3", edgecolor="none")
    ax.axvline(result.h_score, color="#C1462F", lw=2)
    ax.set_xlabel("H-score")
    ax.set_ylabel("permutations")
    ax.set_title(
        title
        or f"H = {result.h_score:.3f}, z = {result.z_score:.1f}, p = {result.p_value:.3g}"
    )
    return ax
