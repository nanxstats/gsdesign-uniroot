# gsDesign research on `uniroot()`

Research on root finding in the [gsDesign](https://github.com/keaven/gsDesign)
R package for [keaven/gsDesign#394](https://github.com/keaven/gsDesign/issues/394),
against gsDesign 4.0.0.9002:

1. the impact of the changes to `uniroot()` and its C routine `zeroin` in
   R 4.7.0 on gsDesign, and what to do about them;
2. whether gsDesign should own a root finding routine in C and R instead of
   calling base R, with a design, an implementation and its verification;
3. a review of pull request
   [#395](https://github.com/keaven/gsDesign/pull/395), which validates
   tolerances before `uniroot()` is called.

- **Report**: [`docs/index.html`](docs/index.html), rendered from
  `report/index.qmd` with `quarto render report/`.
- **Patches**: `patches/`, five patches for gsDesign in two sets, one on the
  main branch and one on pull request #395 (see `patches/README.md`).
- **Review of #395**: `review/pr-395-review.md`, the review comment, with the
  scripts and results behind it in `review/pr-395-support.zip`.
- **Analysis scripts and results**: `analysis/` (see `analysis/README.md`).
- **Formal checks**: `lean/zeroin/`, Lean 4 and Mathlib proofs about the
  search of `uniroot()`.

`work/`, the working copy of gsDesign in which the patches were developed, is
not tracked.
