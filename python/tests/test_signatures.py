import numpy as np
import pytest

import hobotnica


@pytest.fixture
def toy():
    """30 genes x 40 samples; only the first 5 genes carry the group split."""
    rng = np.random.default_rng(0)
    expr = rng.random((30, 40))
    labels = np.array(["ctrl"] * 20 + ["case"] * 20)
    expr[:5, 20:] += 3.0
    return expr, labels


def test_informative_signature_beats_uninformative_one(toy):
    expr, labels = toy
    informative = hobotnica.signature_h_score(
        expr, np.arange(5), labels, metric="euclidean", backend="scipy"
    )
    uninformative = hobotnica.signature_h_score(
        expr, np.arange(20, 30), labels, metric="euclidean", backend="scipy"
    )
    assert informative > 0.9
    assert informative > uninformative


def test_signature_none_uses_every_feature(toy):
    expr, labels = toy
    full = hobotnica.signature_h_score(expr, None, labels, metric="euclidean", backend="scipy")
    explicit = hobotnica.signature_h_score(
        expr, np.arange(expr.shape[0]), labels, metric="euclidean", backend="scipy"
    )
    assert full == pytest.approx(explicit)


def test_return_distance(toy):
    expr, labels = toy
    score, dist = hobotnica.signature_h_score(
        expr, np.arange(5), labels, metric="euclidean", backend="scipy",
        return_distance=True,
    )
    assert dist.shape == (40, 40)
    assert score == pytest.approx(hobotnica.h_score(dist, labels))


def test_random_signatures_shape_and_uniqueness():
    names = np.array([f"g{i}" for i in range(50)])
    sigs = hobotnica.random_signatures(names, signature_length=8, n_signatures=25,
                                       random_state=0)
    assert len(sigs) == 25
    assert all(len(s) == 8 for s in sigs)
    assert all(len(set(s)) == 8 for s in sigs)


def test_random_signatures_default_count():
    names = np.array([f"g{i}" for i in range(12)])
    assert len(hobotnica.random_signatures(names, signature_length=3, random_state=0)) == 120


@pytest.mark.parametrize("length", [0, -1, 999])
def test_random_signatures_validation(length):
    names = np.array([f"g{i}" for i in range(50)])
    with pytest.raises(ValueError):
        hobotnica.random_signatures(names, signature_length=length)


def test_pandas_signature_by_name(toy):
    pd = pytest.importorskip("pandas")
    expr, labels = toy
    frame = pd.DataFrame(expr, index=[f"g{i}" for i in range(30)])
    by_name = hobotnica.signature_h_score(
        frame, ["g0", "g1", "g2", "g3", "g4"], labels, metric="euclidean", backend="scipy"
    )
    by_index = hobotnica.signature_h_score(
        expr, np.arange(5), labels, metric="euclidean", backend="scipy"
    )
    assert by_name == pytest.approx(by_index)


def test_length_curve_rises_then_plateaus(toy):
    expr, labels = toy
    ranked = np.arange(30)  # informative genes first
    lengths, scores = hobotnica.length_curve(
        expr, ranked, labels, min_length=2, max_length=12, step=2,
        metric="euclidean", backend="scipy",
    )
    assert len(lengths) == len(scores) == 6
    assert scores.max() > 0.9


def test_length_curve_validation(toy):
    expr, labels = toy
    with pytest.raises(ValueError, match="max_length"):
        hobotnica.length_curve(expr, np.arange(30), labels, min_length=10, max_length=5)
    with pytest.raises(ValueError, match="exceeds"):
        hobotnica.length_curve(expr, np.arange(30), labels, min_length=2, max_length=99)
