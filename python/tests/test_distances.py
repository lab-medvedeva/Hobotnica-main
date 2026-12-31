import numpy as np
import pytest

import hobotnica
from hobotnica.distances import has_gades

gpu_only = pytest.mark.skipif(not has_gades(), reason="GADES not installed")


@pytest.fixture
def expr():
    rng = np.random.default_rng(0)
    return rng.random((300, 12))


def test_scipy_kendall_matches_discordant_fraction(expr):
    """The Kendall distance is n_discordant / C(n, 2), ties excluded."""
    d = hobotnica.compute_distance(expr, metric="kendall", backend="scipy")
    n = expr.shape[0]
    iu = np.triu_indices(n, 1)
    for i, j in [(0, 1), (2, 7), (5, 11)]:
        dx = np.sign(expr[:, i][:, None] - expr[:, i][None, :])
        dy = np.sign(expr[:, j][:, None] - expr[:, j][None, :])
        discordant = np.sum(dx[iu] * dy[iu] < 0)
        assert d[i, j] == pytest.approx(discordant / (n * (n - 1) / 2))


def test_scipy_kendall_handles_ties():
    rng = np.random.default_rng(1)
    x = rng.integers(0, 4, size=(200, 6)).astype(float)  # heavy ties
    d = hobotnica.compute_distance(x, metric="kendall", backend="scipy")
    n = x.shape[0]
    iu = np.triu_indices(n, 1)
    for i, j in [(0, 1), (3, 5)]:
        dx = np.sign(x[:, i][:, None] - x[:, i][None, :])
        dy = np.sign(x[:, j][:, None] - x[:, j][None, :])
        discordant = np.sum(dx[iu] * dy[iu] < 0)
        assert d[i, j] == pytest.approx(discordant / (n * (n - 1) / 2))


def test_distance_matrix_is_symmetric_with_zero_diagonal(expr):
    for metric in ("euclidean", "cosine", "pearson", "manhattan", "spearman"):
        d = hobotnica.compute_distance(expr, metric=metric, backend="scipy")
        assert d.shape == (12, 12)
        assert np.allclose(d, d.T)
        assert np.allclose(np.diag(d), 0, atol=1e-12)


def test_unknown_metric_is_rejected(expr):
    with pytest.raises(ValueError, match="unknown metric"):
        hobotnica.compute_distance(expr, metric="mahalanobis")


@gpu_only
@pytest.mark.parametrize("metric", ["euclidean", "cosine", "pearson", "manhattan", "kendall"])
def test_gades_agrees_with_scipy(expr, metric):
    a = hobotnica.compute_distance(expr, metric=metric, backend="scipy")
    b = hobotnica.compute_distance(expr, metric=metric, backend="auto")
    assert np.allclose(a, b, atol=1e-5)


@gpu_only
def test_kendall_is_invariant_to_monotone_rescaling(expr):
    """Per-sample library-size scaling and log1p leave the Kendall geometry fixed.

    Exactly so in real arithmetic.  GADES compares in float32, so a compressive
    transform such as log1p can collapse two close values into a tie and move a
    handful of pairs; the tolerance covers that, nothing more.
    """
    scaled = expr / expr.sum(axis=0, keepdims=True) * 1e6
    base = hobotnica.compute_distance(expr, metric="kendall")
    assert np.allclose(base, hobotnica.compute_distance(scaled, metric="kendall"), atol=1e-4)
    assert np.allclose(
        base, hobotnica.compute_distance(np.log1p(scaled), metric="kendall"), atol=1e-4
    )
