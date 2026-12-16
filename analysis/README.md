# Analysis

Scripts and results behind the report. `results/` holds what the report
reads, `data/` the plain text inputs, and `harness/` the tools that record
and replay root searches.

## Builds

The scripts take the paths of gsDesign sources and of libraries with
installed versions as arguments. The results in `results/` were made with
these builds, each installed with `R CMD INSTALL --with-keep.source` (the
tracer needs source references to tell where a search is called from), once
with R 4.6.2 and once with R-devel r91092:

| Build | Source |
|-------|--------|
| base | `keaven/gsDesign@d3b119ce`, the main branch (4.0.0.9002) |
| pr395 | The head of pull request #395, `cfcbb53b` |
| p2 to p5 | The main branch with patches 0001 to 0002, 0003, 0004 and 0005 of `patches/on-master/` |
| stacked | The head of #395 with the five patches of `patches/on-pr-395/` |
| nofma | p2 compiled with `-ffp-contract=off` |

R-devel was installed with [rig](https://rig.r-lib.org/). `Rscript` below is
the one of the R version named.

## Recording root searches

```sh
# Every test file, snapshot file, help page and vignette, one process each
harness/run-all-traced.sh <Rscript> <library> <gsDesign source> <trace dir> [replay script]
```

`MODE=emulate_old` makes the tracer evaluate the function once more at the
root after each search, as `uniroot()` did through R 4.6. `JOBS` sets the
number of parallel processes. A replay script solves each recorded search
again in place:

- `harness/replay-gsuniroot.R`: with `gsUniroot()` (build p2).
- `harness/replay-solvers.R`: with the nine root finders of
  `harness/solvers.R`, at the tolerance of the call and at 1e-10.
- `harness/replay-rules.R`: with a copy of zeroin that counts what its
  acceptance test decides.

## Scripts

| Script | Arguments | Result |
|--------|-----------|--------|
| `00-call-sites.R` | gsDesign source, output | `data/call-sites.csv`: the 32 calls of `uniroot()` |
| `01-compare-traces.R` | trace A, trace B, output | `01-devel-old-vs-new.rds` (base on R-devel, `MODE=emulate_old` against native), `01-release-vs-devel.rds` (base, R 4.6.2 against R-devel), `08-adoption-*.rds` (p2 against p3), `09-reuse-*.rds` (p3 against p4) |
| `02-tolerance-semantics.R` | library, output | `02-tolerance-<R>.rds` (base), `-pr395`, `-patched` (p5), `-stacked` |
| `03-port-equivalence.R` | trace with `replay-gsuniroot.R`, output | `03-port-release.rds`, `03-port-devel.rds`, `03-port-release-nofma.rds` |
| `04-make-test-problems.R` | none, run from this directory | `data/test-problems.csv` |
| `04-check-solvers.py` | test problems, output | `results/04-scipy.csv` (SciPy) |
| `04-check-solvers.R` | library with `gsUniroot()`, library with itp, `boost_toms748.so`; run from this directory | `04-check-solvers.rds` |
| `05-solver-benchmark.R` | trace with `replay-solvers.R` (base, R 4.6.2), output | `05-solver-benchmark.rds` |
| `06-make-root-fixtures.R` | output file | `tests/testit/fixtures/root-fixtures.R` of patch 0001 |
| `harness/run-cases.R` | library, gsDesign source, output | `06-fixture-coverage-*.rds`: the fixture cases reach all 32 calls |
| `07-fixture-sensitivity.R` | library (base), fixtures, output | `07-fixture-sensitivity.rds` |
| `10-timing.R` | library, fixtures, label, output | `10-timing/<R>-<build>-<round>.rds` |
| `11-tolerance-accuracy.R` | library (p4), output | `11-tolerance-accuracy.rds` |
| `12-devel-no-convergence-check.R` | output; run with R-devel | `12-devel-no-convergence-check.rds` |
| `13-acceptance-rules.R` | trace with `replay-rules.R` (base, R 4.6.2), output | `13-acceptance-rules.rds` |
| `14-call-overhead.R` | library (p5), output | `14-call-overhead-*.rds` |
| `15-last-point.R` | trace (base, R-devel), output | `15-last-point-devel.rds` |

`harness/boost/boost_toms748.cpp` is built with `R CMD SHLIB` and the Boost
headers of the BH package; the command is in its header. `04-check-solvers.py`
needs NumPy and SciPy.

The traces themselves are not kept here (about 7 MB per run and 100 MB in
all). `harness/run-all-traced.sh` reproduces one in a few minutes on ten
cores.
