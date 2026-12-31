# Hobotnica (Python)

Rank statistics for comparing groups in a dataset — the Python front-end of
[`Hobotnica`](https://github.com/lab-medvedeva/Hobotnica-main), wired to
[GADES](https://github.com/lab-medvedeva/GADES-main) for GPU-accelerated distance matrices.

The **H-score** answers one question: *given a pairwise distance matrix, how
well does an annotation separate the samples?* Distances are replaced by their
ranks, the in-class rank sum is computed, and that sum is normalised against
the best and worst sums attainable for the given class sizes.

| H | meaning |
|---|---|
| 1 | every in-class distance is smaller than every between-class distance |
| ~0.5 | the annotation says nothing about the geometry |
| 0 | every in-class distance is larger than every between-class distance |

No classifier, no train/test split, no distributional assumption. Because it
only uses ranks, the H-score is invariant to any increasing transform of the
distances.

## Install

```bash
# Directly from GitHub
pip install "git+https://github.com/lab-medvedeva/Hobotnica-main.git#subdirectory=python"

# Or from a local clone
pip install ./python              # core (numpy + scipy)
pip install "./python[plot]"      # + matplotlib helpers
```

For GPU-accelerated distance matrices (optional), install
[GADES](https://github.com/lab-medvedeva/GADES-main).

## Usage

```python
import numpy as np
import hobotnica

rng = np.random.default_rng(0)
expr = rng.random((2000, 60))               # genes x samples
labels = ["ctrl"] * 30 + ["case"] * 30
expr[:200, 30:] += 0.35                     # 200 genes shifted in the case group

d = hobotnica.compute_distance(expr, metric="kendall")   # GADES GPU if present
hobotnica.h_score(d, labels)
# 0.7640153256704981
```

Significance by label permutation (class sizes preserved):

```python
res = hobotnica.permutation_test(d, labels, n_permutations=1000, random_state=0)
print(res)
# H = 0.7640   null = 0.4994 +/- 0.0106   z = 25.05   p = 0.000999  (1000 permutations)
```

The null sits at 0.5 by construction, so the z-score is the honest read on
whether a mid-range H like 0.76 means anything.

Score a gene signature directly from the expression matrix:

```python
hobotnica.signature_h_score(expr, signature=my_genes, annotation=labels,
                            metric="kendall")

# how many top genes are actually needed?
lengths, scores = hobotnica.length_curve(expr, ranked_genes, labels,
                                         min_length=10, max_length=200)

# null model: random signatures of the same size
null = [hobotnica.signature_h_score(expr, s, labels)
        for s in hobotnica.random_signatures(expr, signature_length=len(my_genes),
                                             n_signatures=100, random_state=0)]
```

### Batched: scoring a distance matrix that never exists in full

At 130 000 cells an `n × n` float64 distance matrix is 135 GB. The H-score does
not need it — only the in-class rank sum, which accumulates from blocks:

```python
from hobotnica import StreamingHScore, quantiser_for_kendall

acc = StreamingHScore(labels, denominator=quantiser_for_kendall(n_genes))
for a0, a1, b0, b1 in upper_triangle_blocks(n, block=5000):
    acc.add_block(gades.pairwise_distance(X[:, a0:a1], X[:, b0:b1],
                                          metric="kendall"), a0, a1, b0, b1)
acc.h_score()
```

Memory is O(distinct distance values), not O(n²) — two int64 histograms,
16 MB each at 2000 genes, whatever `n` is.

**Exact for Kendall, approximate otherwise.** GADES defines the Kendall distance
as `n_discordant / C(n_features, 2)`, a rational with a known denominator, so
every distance lands in an exact integer bin and the result is identical to the
in-memory computation, ties included — `tests/test_streaming.py` asserts this to
1e-12 across block sizes and class layouts. A continuous metric (euclidean,
cosine) has to be quantised, which makes the ranks approximate; that is why the
denominator is an explicit argument rather than a hidden default.

**No permutation test.** The in-class histogram depends on the labels, so each
shuffle would need another full pass over the blocks. Score the full data this
way and take the null from a subsample.

## Conventions

- **Expression matrices are features × samples** (genes in rows), matching
  GADES and the R package's use of gene names in `rownames`.
- **Distance matrices are square and symmetric with a zero diagonal.** The
  diagonal is carried through unranked, exactly as in R, so a non-zero diagonal
  biases the in-class sum; the code warns when it sees one.
- Ties get average ranks (`rank(ties.method = "average")` in R).
- `compute_distance` uses GADES when importable and falls back to SciPy
  otherwise. `backend="scipy"` forces the fallback. GADES defines the Kendall
  distance as the *fraction of discordant pairs*, `n_discordant / C(n, 2)`;
  the SciPy fallback reproduces that convention rather than tau-b.

## API

| Function | Purpose |
|---|---|
| `h_score(dist, annotation)` | the H-score |
| `rank_matrix(dist)` / `h_score_from_ranks(ranks, annotation)` | rank once, score many annotations |
| `h_score_bounds(class_sizes)` | best/worst attainable in-class rank sums |
| `StreamingHScore(annotation, denominator)` | H-score from blocks, O(bins) memory |
| `quantiser_for_kendall(n_features)` | the denominator that makes Kendall exact |
| `permutation_test(dist, annotation, ...)` | H-score + p-value + z-score |
| `permutation_null(dist, annotation, ...)` | the null distribution alone |
| `compute_distance(expr, metric, backend)` | distance matrix (GADES or SciPy) |
| `signature_h_score(expr, signature, annotation, ...)` | score one gene signature |
| `random_signatures(expr, ...)` | random signatures for a null model |
| `length_curve(expr, ranked_features, annotation, ...)` | H-score vs signature length |
| `mds_embedding(dist)`, `plot_mds(...)`, `plot_permutation_null(...)` | visualisation |

Metrics: `euclidean`, `cosine`, `pearson`, `manhattan`, `spearman`, `kendall`.

## Correspondence with the R package

| R | Python |
|---|---|
| `Hobotnica(distMatrix, annotation)` | `h_score(dist, annotation)` |
| `GenerateDistributionByPermutations(...)` | `permutation_null(...)` (batched; adds `permutation_test`) |
| `GenerateRandomSignatures(dataset, ...)` | `random_signatures(expr, ...)` |
| `LengthPlotter(...)` | `length_curve(...)` — returns data, plot is yours |
| `MDSPlotter(distMatrix, annotation)` | `mds_embedding(...)` / `plot_mds(...)` |

`tests/test_against_r.py` runs both implementations on the same inputs and
asserts agreement to 1e-12, covering tied distances and singleton classes. It
is skipped automatically when R is not installed.

Note that in `Hobotnica >= 1.1.0` both R `LengthPlotter()` and Python
`length_curve()` score nested gene prefixes as documented (the legacy R bug
that scored the full dataset has been fixed).

## Performance

`permutation_test` ranks the distance matrix once and evaluates permutations in
batched matrix products. Measured on 2368 samples × 21 classes: **1000
permutations in 0.9 s**, against 1.16 s *per permutation* (~19 min for 1000) for
the straightforward loop that re-ranks the matrix each time.

## Tests

```bash
cd python && pytest -q
```

## License

MIT.
