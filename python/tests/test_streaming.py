import numpy as np
import pytest

import hobotnica
from hobotnica.streaming import StreamingHScore, quantiser_for_kendall


def kendall_like(n_cells, n_features, seed=0):
    """A distance matrix with GADES Kendall's exact value grid: k / C(g, 2)."""
    denom = quantiser_for_kendall(n_features)
    rng = np.random.default_rng(seed)
    k = rng.integers(0, denom // 2, size=(n_cells, n_cells))
    k = np.triu(k, 1)
    k = k + k.T
    return k / denom, denom


def tile(n, block):
    """Upper-triangle block ranges that cover every pair exactly once."""
    edges = list(range(0, n, block)) + [n]
    bounds = list(zip(edges[:-1], edges[1:]))
    for i, (a0, a1) in enumerate(bounds):
        for b0, b1 in bounds[i:]:
            yield a0, a1, b0, b1


def stream(D, labels, denom, block):
    acc = StreamingHScore(labels, denominator=denom)
    for a0, a1, b0, b1 in tile(D.shape[0], block):
        acc.add_block(D[a0:a1, b0:b1], a0, a1, b0, b1)
    return acc


@pytest.mark.parametrize("block", [7, 16, 40, 120])
def test_matches_in_memory_exactly_on_the_kendall_grid(block):
    D, denom = kendall_like(120, 300)
    labels = np.array(["a"] * 40 + ["b"] * 50 + ["c"] * 30)
    acc = stream(D, labels, denom, block)
    assert acc.pairs_seen == acc.pairs_expected
    assert acc.h_score() == pytest.approx(hobotnica.h_score(D, labels), abs=1e-12)


def test_heavy_ties_are_handled_like_the_reference():
    """Few distinct values -> almost every pair is tied; average ranks must match."""
    denom = quantiser_for_kendall(30)          # 435 possible values
    rng = np.random.default_rng(3)
    k = rng.integers(0, 5, size=(80, 80))      # only 5 distinct values
    k = np.triu(k, 1); k = k + k.T
    D = k / denom
    labels = np.array(["x"] * 40 + ["y"] * 40)
    assert stream(D, labels, denom, 13).h_score() == pytest.approx(
        hobotnica.h_score(D, labels), abs=1e-12
    )


def test_separated_and_anticlustered_extremes():
    denom = quantiser_for_kendall(200)
    labels = np.array(["a"] * 25 + ["b"] * 25)
    same = labels[:, None] == labels[None, :]
    for within, between, expected in [(10, 900, 1.0), (900, 10, 0.0)]:
        D = np.where(same, within, between).astype(float)
        np.fill_diagonal(D, 0)
        D = D / denom
        assert stream(D, labels, denom, 9).h_score() == pytest.approx(expected)


def test_block_size_does_not_change_the_answer():
    D, denom = kendall_like(90, 200, seed=5)
    labels = np.array(["p"] * 30 + ["q"] * 30 + ["r"] * 30)
    scores = [stream(D, labels, denom, b).h_score() for b in (5, 11, 30, 90)]
    assert np.allclose(scores, scores[0], atol=1e-12)


def test_incomplete_tiling_is_refused():
    D, denom = kendall_like(60, 200)
    labels = np.array(["a"] * 30 + ["b"] * 30)
    acc = StreamingHScore(labels, denominator=denom)
    acc.add_block(D[0:30, 0:30], 0, 30, 0, 30)      # diagonal block only
    assert acc.pairs_seen < acc.pairs_expected
    with pytest.raises(ValueError, match="do not tile"):
        acc.h_score()

    # The escape hatch returns a number but not a valid H-score: the bounds come
    # from the full class sizes, which a partial accumulator cannot reach, so it
    # is free to land outside [0, 1]. Documented, and asserted here so the
    # guard above is understood as load-bearing rather than decorative.
    partial = acc.h_score(require_complete=False)
    assert np.isfinite(partial) and partial > 1.0


def test_lower_triangle_block_is_refused():
    D, denom = kendall_like(40, 100)
    labels = np.array(["a"] * 20 + ["b"] * 20)
    acc = StreamingHScore(labels, denominator=denom)
    with pytest.raises(ValueError, match="upper-triangle"):
        acc.add_block(D[20:40, 0:20], 20, 40, 0, 20)


def test_block_overlapping_the_diagonal_band_is_refused():
    D, denom = kendall_like(40, 100)
    labels = np.array(["a"] * 20 + ["b"] * 20)
    acc = StreamingHScore(labels, denominator=denom)
    with pytest.raises(ValueError, match="disjoint"):
        acc.add_block(D[0:20, 10:30], 0, 20, 10, 30)


def test_shape_mismatch_is_refused():
    D, denom = kendall_like(40, 100)
    labels = np.array(["a"] * 20 + ["b"] * 20)
    acc = StreamingHScore(labels, denominator=denom)
    with pytest.raises(ValueError, match="does not match"):
        acc.add_block(D[0:20, 0:20], 0, 20, 0, 30)


def test_out_of_range_distance_is_refused():
    labels = np.array(["a"] * 10 + ["b"] * 10)
    acc = StreamingHScore(labels, denominator=100)
    with pytest.raises(ValueError, match="out of"):
        acc.add_block(np.full((10, 10), 5.0), 0, 10, 0, 10)


def test_quantiser_for_kendall():
    assert quantiser_for_kendall(2) == 1
    assert quantiser_for_kendall(2000) == 1_999_000
    with pytest.raises(ValueError):
        quantiser_for_kendall(1)


def test_memory_is_independent_of_n():
    """The point of the class: histograms, not an n x n matrix."""
    denom = quantiser_for_kendall(300)
    small = StreamingHScore(np.array(["a", "b"] * 25), denominator=denom)
    large = StreamingHScore(np.array(["a", "b"] * 5000), denominator=denom)
    assert small._all.nbytes == large._all.nbytes


@pytest.mark.parametrize("sizes", [[1, 59], [30, 30], [5, 20, 35], [2, 2, 56]])
def test_agrees_with_reference_across_class_layouts(sizes):
    D, denom = kendall_like(sum(sizes), 250, seed=11)
    labels = np.concatenate([[f"c{i}"] * n for i, n in enumerate(sizes)])
    assert stream(D, labels, denom, 17).h_score() == pytest.approx(
        hobotnica.h_score(D, labels), abs=1e-12
    )


# ── blocked_h_score ───────────────────────────────────────────────────────


def toy_counts(n_genes=400, n_cells=180, seed=0):
    import scipy.sparse
    m = scipy.sparse.random(n_genes, n_cells, density=0.15, format="csc",
                            random_state=seed)
    m.data = np.ceil(m.data * 10)
    labels = np.array([f"b{i % 5}" for i in range(n_cells)])
    return m, labels


@pytest.mark.parametrize("block_size", [23, 64, 180, 500])
def test_blocked_matches_the_full_computation(block_size):
    X, labels = toy_counts()
    denom = quantiser_for_kendall(X.shape[0])
    D = hobotnica.compute_distance(X, metric="kendall", backend="scipy")

    # The SciPy fallback reconstructs the discordant count from tau-b, so its
    # output carries float noise and lands just off the exact k / C(g, 2) grid.
    # Snapping restores the true value; the accumulator does the same thing when
    # it bins, so this compares like with like.
    reference = hobotnica.h_score(np.rint(D * denom) / denom, labels)

    blocked = hobotnica.blocked_h_score(X, labels, metric="kendall",
                                        block_size=block_size, backend="scipy")
    assert blocked == pytest.approx(reference, abs=1e-12)


def test_binning_repairs_ties_the_float_path_splits():
    """Why the reference above is snapped: the noise costs the reference its ties."""
    X, labels = toy_counts(n_cells=80)
    denom = quantiser_for_kendall(X.shape[0])
    D = hobotnica.compute_distance(X, metric="kendall", backend="scipy")
    snapped = np.rint(D * denom) / denom

    iu = np.triu_indices(D.shape[0], 1)
    assert len(np.unique(snapped[iu])) < len(np.unique(D[iu]))   # ties recovered
    assert np.abs(D - snapped).max() < 1e-9                      # and only noise moved


def test_blocked_reports_progress():
    X, labels = toy_counts(n_cells=90)
    seen = []
    hobotnica.blocked_h_score(X, labels, block_size=30, backend="scipy",
                              progress=lambda done, total: seen.append((done, total)))
    assert seen[-1] == (len(seen), len(seen))
    assert len(seen) == 6                       # 3 diagonal + 3 off-diagonal


def test_blocked_refuses_a_continuous_metric_without_a_denominator():
    X, labels = toy_counts(n_cells=60)
    with pytest.raises(ValueError, match="approximate"):
        hobotnica.blocked_h_score(X, labels, metric="euclidean", backend="scipy")


def test_blocked_accepts_an_explicit_denominator_for_other_metrics():
    X, labels = toy_counts(n_cells=60)
    dense = np.asarray(X.todense())
    D = hobotnica.compute_distance(dense, metric="cosine", backend="scipy")
    # Cosine lands in [0, 2] here, so scale into [0, 1] before binning.
    scaled = D / 2
    reference = hobotnica.h_score(scaled, labels)
    approx = hobotnica.blocked_h_score(dense / np.sqrt(2), labels, metric="cosine",
                                       block_size=25, backend="scipy",
                                       denominator=2_000_000)
    assert approx == pytest.approx(reference, abs=1e-3)


def test_upper_triangle_blocks_tiles_every_pair_once():
    n, block = 47, 10
    seen = np.zeros((n, n), dtype=int)
    for r0, r1, c0, c1 in hobotnica.upper_triangle_blocks(n, block):
        if (r0, r1) == (c0, c1):
            iu = np.triu_indices(r1 - r0, 1)
            seen[np.arange(r0, r1)[iu[0]], np.arange(c0, c1)[iu[1]]] += 1
        else:
            seen[r0:r1, c0:c1] += 1
    assert seen[np.triu_indices(n, 1)].min() == 1
    assert seen[np.triu_indices(n, 1)].max() == 1
    assert seen[np.tril_indices(n)].sum() == 0


def test_upper_triangle_blocks_validates_size():
    with pytest.raises(ValueError, match="block_size"):
        list(hobotnica.upper_triangle_blocks(10, 0))


@pytest.mark.skipif(not hobotnica.has_gades(), reason="GADES not installed")
@pytest.mark.parametrize("block_size", [40, 128])
def test_blocked_is_exact_against_gades(block_size):
    """GADES emits values already on the exact grid, so no snapping is needed."""
    X, labels = toy_counts(n_cells=150)
    reference = hobotnica.h_score(
        hobotnica.compute_distance(X, metric="kendall"), labels
    )
    blocked = hobotnica.blocked_h_score(X, labels, metric="kendall",
                                        block_size=block_size)
    assert blocked == pytest.approx(reference, abs=1e-12)
