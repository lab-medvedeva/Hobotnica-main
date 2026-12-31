import numpy as np
import pytest

import hobotnica


def block_distance(sizes, within=1.0, between=9.0, seed=0):
    """Distance matrix with perfectly separated blocks."""
    labels = np.concatenate([[i] * n for i, n in enumerate(sizes)])
    same = labels[:, None] == labels[None, :]
    rng = np.random.default_rng(seed)
    noise = rng.random((len(labels), len(labels))) * 0.01
    noise = (noise + noise.T) / 2
    d = np.where(same, within, between) + noise
    np.fill_diagonal(d, 0.0)
    return d, labels


def test_perfect_separation_is_one():
    d, labels = block_distance([10, 10, 10])
    assert hobotnica.h_score(d, labels) == pytest.approx(1.0)


def test_inverted_separation_is_zero():
    d, labels = block_distance([10, 10, 10], within=9.0, between=1.0)
    assert hobotnica.h_score(d, labels) == pytest.approx(0.0)


def test_random_labels_are_near_one_half():
    rng = np.random.default_rng(7)
    a = rng.random((60, 60))
    d = (a + a.T) / 2
    np.fill_diagonal(d, 0.0)
    labels = rng.permutation(["a"] * 30 + ["b"] * 30)
    assert hobotnica.h_score(d, labels) == pytest.approx(0.5, abs=0.2)


def test_matches_reference_value():
    """Value produced by Hobotnica::Hobotnica() in R on the same input."""
    rs = np.random.RandomState(42)
    a = rs.rand(40, 40)
    d = (a + a.T) / 2
    np.fill_diagonal(d, 0.0)
    labels = np.array(["a"] * 15 + ["b"] * 13 + ["c"] * 12)
    assert hobotnica.h_score(d, labels) == pytest.approx(0.4942254895287365, abs=1e-12)


def test_label_encoding_does_not_matter():
    d, labels = block_distance([7, 9, 5], within=2.0, between=4.0)
    renamed = np.array(["z", "y", "x"], dtype=object)[labels]
    assert hobotnica.h_score(d, labels) == pytest.approx(hobotnica.h_score(d, renamed))


def test_monotone_transform_of_distances_does_not_matter():
    """H is a rank statistic, so any increasing map fixing 0 leaves it alone.

    The map has to fix zero because the diagonal is carried through unranked
    (as in the R implementation), so it must stay zero to contribute nothing.
    """
    d, labels = block_distance([8, 8, 8], within=1.0, between=3.0)
    for transform in (np.expm1, np.sqrt, lambda x: x ** 3):
        assert hobotnica.h_score(transform(d), labels) == pytest.approx(
            hobotnica.h_score(d, labels)
        )


def test_nonzero_diagonal_warns():
    d, labels = block_distance([5, 5], within=1.0, between=2.0)
    np.fill_diagonal(d, 0.5)
    with pytest.warns(UserWarning, match="diagonal"):
        hobotnica.h_score(d, labels)


def test_rank_matrix_triangles_are_ranked_independently():
    d, _ = block_distance([4, 4])
    r = hobotnica.rank_matrix(d)
    m = d.shape[0]
    n_pairs = m * (m - 1) // 2
    lower = r[np.tril_indices(m, -1)]
    upper = r[np.triu_indices(m, 1)]
    assert lower.sum() == pytest.approx(n_pairs * (n_pairs + 1) / 2)
    assert upper.sum() == pytest.approx(n_pairs * (n_pairs + 1) / 2)
    assert np.all(np.diag(r) == 0)


def test_from_ranks_matches_full_path():
    d, labels = block_distance([6, 11, 3], within=1.0, between=2.0)
    ranks = hobotnica.rank_matrix(d)
    assert hobotnica.h_score_from_ranks(ranks, labels) == pytest.approx(
        hobotnica.h_score(d, labels)
    )


def test_pandas_series_is_reindexed_onto_dataframe():
    pd = pytest.importorskip("pandas")
    d, labels = block_distance([5, 5], within=1.0, between=4.0)
    names = [f"s{i}" for i in range(10)]
    frame = pd.DataFrame(d, index=names, columns=names)
    ordered = pd.Series(labels, index=names)
    shuffled = ordered.sample(frac=1.0, random_state=0)
    assert hobotnica.h_score(frame, shuffled) == pytest.approx(
        hobotnica.h_score(frame, ordered)
    )


@pytest.mark.parametrize(
    "matrix, annotation, message",
    [
        (np.zeros((4, 5)), ["a", "a", "b", "b"], "square"),
        (np.zeros((4, 4)), ["a", "a", "b"], "annotation length"),
        (np.zeros((4, 4)), ["a", "a", "a", "a"], "two distinct classes"),
    ],
)
def test_input_validation(matrix, annotation, message):
    with pytest.raises(ValueError, match=message):
        hobotnica.h_score(matrix, annotation)


# ── rank_matrix: the memory-lean symmetric path ───────────────────────────


def reference_rank_matrix(values):
    """The original two-triangle implementation, kept as the oracle."""
    from scipy.stats import rankdata

    values = np.asarray(values, dtype=np.float64)
    m = values.shape[0]
    ranks = values.copy()
    lower = np.tril_indices(m, -1)
    upper = np.triu_indices(m, 1)
    ranks[lower] = rankdata(values[lower])
    ranks[upper] = rankdata(values[upper])
    return ranks


@pytest.mark.parametrize("seed", [0, 1, 2])
def test_symmetric_fast_path_equals_the_two_triangle_reference(seed):
    rng = np.random.default_rng(seed)
    a = rng.random((60, 60))
    d = (a + a.T) / 2
    np.fill_diagonal(d, 0.0)
    assert np.array_equal(hobotnica.rank_matrix(d), reference_rank_matrix(d))


def test_symmetric_fast_path_with_heavy_ties():
    """Ties are where mirroring could diverge, so pin it down explicitly."""
    rng = np.random.default_rng(5)
    k = rng.integers(0, 4, size=(50, 50))
    d = ((k + k.T) / 2).astype(float)
    np.fill_diagonal(d, 0.0)
    assert np.array_equal(hobotnica.rank_matrix(d), reference_rank_matrix(d))


def test_rank_matrix_is_symmetric_for_symmetric_input():
    d, _ = block_distance([8, 12], within=1.0, between=3.0)
    r = hobotnica.rank_matrix(d)
    assert np.array_equal(r, r.T)


def test_asymmetric_input_still_uses_the_reference_path():
    rng = np.random.default_rng(7)
    d = rng.random((40, 40))
    np.fill_diagonal(d, 0.0)
    assert not np.array_equal(d, d.T)
    assert np.array_equal(hobotnica.rank_matrix(d), reference_rank_matrix(d))


def test_strict_upper_mask_matches_numpy():
    from hobotnica.core import _strict_upper_mask

    for m in (1, 2, 17, 100):
        assert np.array_equal(_strict_upper_mask(m, chunk=7),
                              np.triu(np.ones((m, m), dtype=bool), 1))
