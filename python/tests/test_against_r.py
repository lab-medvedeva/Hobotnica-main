"""Cross-validation against the reference R implementation.

Skipped unless ``Rscript`` and the R ``Hobotnica`` package are installed.
"""

import shutil
import subprocess
import tempfile
from pathlib import Path

import numpy as np
import pytest

import hobotnica


def _has_r_hobotnica():
    if shutil.which("Rscript") is None:
        return False
    probe = subprocess.run(
        ["Rscript", "-e", 'quit(status = !requireNamespace("Hobotnica", quietly=TRUE))'],
        capture_output=True,
    )
    return probe.returncode == 0


needs_r = pytest.mark.skipif(
    not _has_r_hobotnica(), reason="Rscript with the Hobotnica package not available"
)

R_SCRIPT = """
suppressMessages(library(Hobotnica))
cm <- as.matrix(read.csv("{dist}", row.names = 1))
an <- read.csv("{anno}")
cat(sprintf("%.17g", Hobotnica(cm, an$group)))
"""


def _r_h_score(dist, labels):
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        dist_path, anno_path = tmp / "d.csv", tmp / "a.csv"

        m = dist.shape[0]
        header = "," + ",".join(f"s{i}" for i in range(m))
        rows = [
            f"s{i}," + ",".join(f"{v:.17g}" for v in dist[i]) for i in range(m)
        ]
        dist_path.write_text("\n".join([header, *rows]) + "\n")
        anno_path.write_text(
            "\n".join(["group", *[str(x) for x in labels]]) + "\n"
        )

        out = subprocess.run(
            [
                "Rscript",
                "-e",
                R_SCRIPT.format(dist=dist_path, anno=anno_path),
            ],
            capture_output=True,
            text=True,
            check=True,
        )
    # Hobotnica() prints diagnostics; the score is the last token on stdout.
    return float(out.stdout.strip().split("\n")[-1])


def _random_symmetric(m, seed):
    rng = np.random.default_rng(seed)
    a = rng.random((m, m))
    d = (a + a.T) / 2
    np.fill_diagonal(d, 0.0)
    return d


@needs_r
@pytest.mark.parametrize(
    "m, sizes, seed",
    [
        (30, [15, 15], 0),
        (40, [15, 13, 12], 1),
        (50, [5, 20, 25], 2),
        (60, [1, 29, 30], 3),          # a singleton class
        (45, [9, 9, 9, 9, 9], 4),
    ],
)
def test_matches_r_on_random_matrices(m, sizes, seed):
    dist = _random_symmetric(m, seed)
    labels = np.concatenate([[f"c{i}"] * n for i, n in enumerate(sizes)])
    assert hobotnica.h_score(dist, labels) == pytest.approx(
        _r_h_score(dist, labels), abs=1e-12
    )


@needs_r
def test_matches_r_with_tied_distances():
    """Ties exercise the average-rank convention on both sides."""
    rng = np.random.default_rng(5)
    d = rng.integers(0, 4, size=(36, 36)).astype(float)
    d = (d + d.T) / 2
    np.fill_diagonal(d, 0.0)
    labels = np.array(["a"] * 12 + ["b"] * 12 + ["c"] * 12)
    assert hobotnica.h_score(d, labels) == pytest.approx(_r_h_score(d, labels), abs=1e-12)


@needs_r
def test_matches_r_on_a_separated_matrix():
    from .test_core import block_distance

    d, labels = block_distance([10, 10, 10], within=1.0, between=5.0)
    assert hobotnica.h_score(d, labels) == pytest.approx(_r_h_score(d, labels), abs=1e-12)
