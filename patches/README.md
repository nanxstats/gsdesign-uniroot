# Patches for gsDesign

Five patches for [keaven/gsDesign#394](https://github.com/keaven/gsDesign/issues/394),
generated with `git format-patch`. The report (`docs/index.html`) has the
evidence behind each of them.

There are two sets with the same changes:

- `on-master/` applies to the main branch at `keaven/gsDesign@d3b119ce`
  (gsDesign 4.0.0.9002).
- `on-pr-395/` applies to the head of pull request
  [#395](https://github.com/keaven/gsDesign/pull/395), `cfcbb53b`. Use this
  set if #395 is merged first.

Apply a set in order from the root of a gsDesign checkout:

```sh
git am /path/to/patches/on-master/*.patch
```

Each patch leaves the package building and the full test suite passing, so
each can be a pull request of its own, in this order.

| # | Scope | Change in behavior |
|---|-------|--------------------|
| 0001 | Tests only. Pins the results of the exported functions that find roots: 18 groups of calls in `tests/testit/fixtures/root-fixtures.R` that reach all 32 calls of `uniroot()` and take 0.15 seconds. | None |
| 0002 | Adds `gsUniroot()` (`R/gsUniroot.R`) and `gs_zeroin()` (`src/gsroot.c`) with their tests. Nothing calls them yet. Adds the R Core Team to `Authors@R` as contributor and copyright holder, because the C code derives from `zeroin.c` in R. | None |
| 0003 | All 32 calls use `gsUniroot()` instead of `stats::uniroot()`. | Results identical. One function evaluation fewer per search on R 4.6 and earlier. A tolerance that is not a single positive, finite number is an error at every call. `solver$counts` of the conditional power spending search is one lower on R 4.6 and earlier, as it is with `uniroot()` on R 4.7.0. |
| 0004 | Callers pass function values that they already know at the end points of the search interval. | Results identical. Fewer function evaluations. |
| 0005 | `ciBinomial()` searches with a tolerance of 1e-12 instead of the default, about 1.2e-4. | Confidence limits of `ciBinomial()` change: by up to their own size for a difference of rare event rates, by about 1e-5 in relative terms otherwise. One pinned test value and the fixtures of patch 0001 are updated. `ciBinomial()` is 7 to 14 percent slower. |

Patches 0001 to 0004 preserve every result. Patch 0005 is a bug fix that
changes results and is independent of the other four in purpose, although it
is written on top of them. It can be left out or submitted later.

Each patch bumps the development version in `DESCRIPTION` (4.0.0.9003 to
4.0.0.9006 on the main branch, 4.0.0.9004 to 4.0.0.9007 on #395; patch 0001
changes only tests and keeps the version) and adds its entry to `NEWS.md`.

## Verification

Run for every commit of both sets, from an export of the commit:

| Check | Result |
|-------|--------|
| `Rscript tests/test-all.R` with R 4.6.2, each of the ten commits | All files pass, no snapshot changes. Files reported OK: 172, 173, 173, 173, 173 on the main branch (which has 171) and 173, 174, 174, 174, 174 on #395 (which has 172). |
| `Rscript tests/test-all.R` with R-devel r91092, the last commit of each set | All files pass, no snapshot changes |
| `git am` of each set on its base | Applies cleanly and gives the tree of the branch the patches were made from |
| `git diff --check`, `air format --check tests/`, `devtools::document()` | Clean, nothing to format, nothing to regenerate |
| `R CMD check --as-cran --no-manual` of the last commit on the main branch, R 4.6.2 and R-devel | One note, CRAN incoming feasibility: it names the maintainer and the development version number, and with R 4.6.2 a ROR ID that is in `DESCRIPTION` on the main branch |
| `R CMD check --no-manual` with `NOT_CRAN=true`, R 4.6.2 | OK |
| Traces of every root search before and after patches 0003 and 0004 | Identical evaluation points, function values, roots and printed output (report, section "Verification") |

## The two sets

On #395 the patches meet its changes in three places, resolved as follows.

- **Documentation of `tol`** in `nSurv()`, `gsSurv()` and `gsSurvPower()`:
  the sentence of #395 about the valid values and the sentence of patch 0003
  about what the tolerance applies to are merged ("A single positive, finite
  number: the absolute tolerance of the root search when solving for ...").
- **`NEWS.md`**: the entry of #395 under "Bug fixes" is kept, and the
  entries of the patches are added to their sections.
- **`DESCRIPTION`**: versions continue from 4.0.0.9003 of #395.

With both #395 and the patches, an invalid tolerance is an error in all the
functions probed, with the same message on R 4.6.2 and R-devel (report,
section "What does differ: unusual tolerances").

## Relation to #390 and #391

Patch 0004 changes lines in the harm and futility bound updates of
`R/gsDesign.R` and in `R/gsSurv.R`, close to the loops that #390 and #391 are
about. Work on those issues would replace some of these lines. It can build
on `gsUniroot()` either way.
