import numpy as np
import pytest

import hobotnica
from hobotnica.core import h_score_from_ranks

from .test_core import block_distance


def test_batched_null_matches_the_naive_loop():
    d, labels = block_distance([9, 11], within=1.0, between=2.0)
    ranks = hobotnica.rank_matrix(d)

    null = hobotnica.permutation_null(d, labels, n_permutations=50, random_state=1)

    rng = np.random.default_rng(1)
    expected = np.array(
        [h_score_from_ranks(ranks, rng.permutation(labels)) for _ in range(50)]
    )
    # Same generator, same draws -> the batched path must reproduce them exactly.
    assert np.allclose(np.sort(null), np.sort(expected))


def test_batch_size_does_not_change_results():
    d, labels = block_distance([8, 8, 8], within=1.0, between=2.0)
    a = hobotnica.permutation_null(d, labels, n_permutations=40, random_state=3, batch_size=7)
    b = hobotnica.permutation_null(d, labels, n_permutations=40, random_state=3, batch_size=40)
    assert np.allclose(a, b)


def test_null_is_centred_near_one_half():
    d, labels = block_distance([10, 10, 10], within=1.0, between=2.0)
    null = hobotnica.permutation_null(d, labels, n_permutations=400, random_state=5)
    assert null.mean() == pytest.approx(0.5, abs=0.05)


def test_separated_groups_are_significant():
    d, labels = block_distance([10, 10], within=1.0, between=9.0)
    res = hobotnica.permutation_test(d, labels, n_permutations=200, random_state=0)
    assert res.h_score == pytest.approx(1.0)
    # Bounded below by 1/(1+n); a shuffle can occasionally rebuild the blocks
    # exactly (1 in C(20,10) here), which legitimately costs one count.
    assert res.p_value <= 3 / 201
    assert res.z_score > 5


def test_unrelated_labels_are_not_significant():
    rng = np.random.default_rng(11)
    a = rng.random((50, 50))
    d = (a + a.T) / 2
    np.fill_diagonal(d, 0.0)
    labels = rng.permutation(["a"] * 25 + ["b"] * 25)
    res = hobotnica.permutation_test(d, labels, n_permutations=300, random_state=2)
    assert res.p_value > 0.05


def test_default_permutation_count_follows_the_r_package():
    d, labels = block_distance([5, 5], within=1.0, between=2.0)
    null = hobotnica.permutation_null(d, labels, random_state=0)
    assert len(null) == 5 * d.shape[0]


def test_precomputed_ranks_are_reused():
    d, labels = block_distance([7, 7], within=1.0, between=2.0)
    ranks = hobotnica.rank_matrix(d)
    a = hobotnica.permutation_test(d, labels, n_permutations=30, random_state=4)
    b = hobotnica.permutation_test(
        d, labels, n_permutations=30, random_state=4, ranks=ranks
    )
    assert a.h_score == pytest.approx(b.h_score)
    assert np.allclose(a.null, b.null)


def test_less_alternative_detects_anti_clustering():
    """H well below 0.5: within-group distances larger than between-group."""
    d, labels = block_distance([10, 10, 10], within=9.0, between=1.0)
    res = hobotnica.permutation_test(d, labels, n_permutations=200, random_state=1,
                                     alternative="less")
    assert res.h_score == pytest.approx(0.0)
    assert res.p_value <= 3 / 201
    assert res.z_score < -5
    # the same observation is entirely unremarkable in the other direction
    other = hobotnica.permutation_test(d, labels, n_permutations=200, random_state=1)
    assert other.p_value == pytest.approx(1.0, abs=0.01)


def test_two_sided_catches_both_tails():
    for within, between in [(1.0, 9.0), (9.0, 1.0)]:
        d, labels = block_distance([10, 10], within=within, between=between)
        res = hobotnica.permutation_test(d, labels, n_permutations=200, random_state=2,
                                         alternative="two-sided")
        assert res.p_value <= 3 / 201


def test_alternative_is_validated():
    d, labels = block_distance([5, 5], within=1.0, between=2.0)
    with pytest.raises(ValueError, match="alternative"):
        hobotnica.permutation_test(d, labels, n_permutations=10, alternative="bigger")
