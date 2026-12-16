## Summary

I recommend merging this with the small changes below, and keeping #394 open instead of closing it with this PR.

The check is correct and worth having on its own. I built master (d3b119ce) and the head of this PR (cfcbb53b) with R 4.6.2 and with R-devel r91092, ran all tests (the 172 test files of this PR pass with both R versions), and called eight functions with 13 values of `tol`.

| `tol` | master, R 4.6.2 | master, R-devel | this PR, both |
|---|---|---|---|
| `0`, `-1`, `-1e-300` | error | value | error |
| `c(1e-6, 1e-5)` | value from the first element | error | error |
| `TRUE`, `"1e-6"` | value | value | error |
| `NA`, `NaN`, `Inf`, `-Inf`, `NULL`, `numeric(0)` | error | error | error |

The rows describe `nSurv()` and `tEventsIA()`; `gsSurvPower()` differs only in rejecting the vector on R 4.6.2 too. Two details go beyond the negative tolerance that motivated the PR:

- `tol = TRUE` is a tolerance of 1 on every R version today. `nSurv(T = NULL, tol = TRUE)$T` is 173.80 instead of 173.58, and `tEventsIA()` returns 10.84 instead of 10.69.
- A negative tolerance on R-devel is slow as well as unchecked. Without the convergence check the search of R-devel turns into a bisection that runs until the function is exactly zero or `maxiter` is reached: `gsSurvPower(tol = -1)` takes 0.09 s instead of a few milliseconds.

On whether to keep this PR or to wait for a more comprehensive approach: keep it. I am proposing in #394 that the package own its root finder ([research report and patches](https://github.com/nanxstats/gsdesign-uniroot)), and the two are complementary.

- Only the entry point can reject a bad `tol` before any work is done and when no search runs. `gsSurv(k = 1, tol = -1)` never reaches a root search, so a check inside the root finder cannot see it. It returns a design on master and stops with this PR.
- Only a shared root finder gives the same behavior at all 32 call sites on every R version. The other changes in `uniroot()` (one evaluation fewer per search, `f.root` taken from C, the new `eps` argument) are not about tolerances and are not addressed here, nor do they need to be: I compared all 26,235 searches made by the tests, examples and vignettes between the old and the new behavior of `uniroot()`, and every root, function value and printed output is identical.

I also ran the probe with this PR and the patches together: every invalid tolerance is an error in all eight calls, with the same message on both R versions.

## Suggested changes

1. **Close the same gap in `gsDesign()` and `gsSurvCalendar()`.** `gsDErrorCheck()` lets `tol = numeric(0)` through. The error then comes from inside `uniroot()`, with a message that depends on the R version: "invalid 'tol' value" on R 4.6.2 and "length(tol) == 1 is not TRUE" on R-devel. `tol = NA` stops with "missing value where TRUE/FALSE needed". One line in `gsDErrorCheck()` reuses the validator and two lines extend the test. All 172 test files pass with the change on R 4.6.2, and the changed test passes on R-devel.

2. **Format the new test file with Air.** `air format --check tests/` reports `tests/testit/test-gsSurv-tol.R` and no other file. The diff below includes the formatted file.

3. **Say in NEWS what stops working on current R.** The entry mentions only negative tolerances in newer versions of R. On R 4.6 the PR also turns inputs that used to return a value into errors: `tol = TRUE`, `tol = "1e-6"`, and a vector. Suggested entry, which also covers change 1:

   ```md
   - `nSurv()`, `gsSurv()`, `gsSurvPower()`, `tEventsIA()`, `gsDesign()`, and
     `gsSurvCalendar()` now require a single positive, finite numeric `tol`
     and report anything else with the same error on every version of R.
     Zero and negative tolerances, which `uniroot()` accepts from R 4.7.0,
     where a negative one switches off its convergence check, remain errors.
     Logical and character tolerances, which were converted, and vectors,
     which were cut to their first element, are now errors too (#394).
   ```

4. **Write "Part of #394" instead of "Closes #394"** in the description, so that the issue stays open for the root finder.

<details>
<summary>Toggle to expand: diff for changes 1 and 2, against the head of this PR</summary>

```diff
diff --git a/R/gsDesign.R b/R/gsDesign.R
index 5599bc71..06593af6 100644
--- a/R/gsDesign.R
+++ b/R/gsDesign.R
@@ -2250,6 +2250,7 @@ gsDErrorCheck <- function(x) {
     }
   }
   # check input values for tol, r
+  .followUpCheckVector(x$tol, "tol", scalar = TRUE)
   checkScalar(x$tol, "numeric", c(0, 0.1), c(FALSE, TRUE))
   checkScalar(x$r, "integer", c(1, 80))
 
diff --git a/tests/testit/test-gsSurv-tol.R b/tests/testit/test-gsSurv-tol.R
index 01b95111..6cf23196 100644
--- a/tests/testit/test-gsSurv-tol.R
+++ b/tests/testit/test-gsSurv-tol.R
@@ -1,8 +1,18 @@
 assert("survival calculations require a positive finite numeric tolerance", {
   design <- gsSurv(k = 2, test.type = 1)
   invalid <- list(
-    -1, 0, Inf, -Inf, NA_real_, NaN, NULL, numeric(0),
-    c(1e-6, 1e-5), matrix(1e-6), TRUE, "1e-6"
+    -1,
+    0,
+    Inf,
+    -Inf,
+    NA_real_,
+    NaN,
+    NULL,
+    numeric(0),
+    c(1e-6, 1e-5),
+    matrix(1e-6),
+    TRUE,
+    "1e-6"
   )
   msg <- "tol must contain finite, positive numeric values"
   for (tol in invalid) {
@@ -10,6 +20,8 @@ assert("survival calculations require a positive finite numeric tolerance", {
     (has_error(gsSurv(k = 1, tol = tol), msg))
     (has_error(gsSurvPower(design, targetEvents = design$n.I, tol = tol), msg))
     (has_error(tEventsIA(design, tol = tol), msg))
+    (has_error(gsDesign(tol = tol), msg))
+    (has_error(gsSurvCalendar(calendarTime = c(12, 24, 36), tol = tol), msg))
   }
 })
 
```

</details>

## Notes that need no change

- Rejecting `tol = 0` is the right call. R-devel accepts it and then converges to machine precision, R 4.6.2 does not accept it, so rejecting it keeps one behavior on all versions.
- `.followUpCheckVector()` now serves functions that have nothing to do with follow-up. A neutral name and a home in `gsUtilities.R` would fit better, in a later change.
- The help text says that the tolerance is "passed to `uniroot()`". That sentence goes stale if the package gets its own root finder. The patch series for #394 rewords it as the absolute tolerance of the root search, and includes a copy rebased on this PR.
- The checks inside the `for` loop do run: testit evaluates statements in parentheses inside control flow, and `has_error()` matches its second argument against the message.

## Supporting files

`pr-395-support.zip` holds the script behind the table, its four outputs as CSV, and the diff.

<details>
<summary>Toggle to expand: how to reproduce</summary>

From the root of a gsDesign checkout, at master and then at the head of this PR:

```sh
Rscript tolerance-probe.R tolerance-probe.csv
```

With R-devel, where `pkgload::load_all()` could not load the compiled code when I ran this, install the checkout into a library and pass the library as a second argument:

```sh
mkdir lib
R CMD INSTALL --library=lib .
Rscript tolerance-probe.R tolerance-probe.csv lib
```

Outcomes for each call (rows) and tolerance (columns). In each cell the first pair is master and the second pair this PR; within a pair the first letter is R 4.6.2 and the second R-devel r91092; `v` is a value and `E` an error.

```
                 call  1e-8     0    -1 -1e-300 c(1e-6, 1e-5) NA_real_   NaN   Inf  -Inf "1e-6"  TRUE  NULL numeric(0)
      nSurv(T = NULL) vv vv Ev EE Ev EE   Ev EE         vE EE    EE EE EE EE EE EE EE EE  vv EE vv EE EE EE      EE EE
 nSurv(minfup = NULL) vv vv Ev EE Ev EE   Ev EE         vE EE    EE EE EE EE EE EE EE EE  vv EE vv EE EE EE      EE EE
        gsSurv(k = 2) vv vv EE EE EE EE   EE EE         EE EE    EE EE EE EE EE EE EE EE  EE EE EE EE EE EE      EE EE
        gsSurv(k = 1) vv vv vv EE vv EE   vv EE         vv EE    vv EE vv EE vv EE vv EE  vv EE vv EE vv EE      vv EE
        gsSurvPower() vv vv Ev EE Ev EE   Ev EE         EE EE    EE EE EE EE EE EE EE EE  vv EE vv EE EE EE      EE EE
          tEventsIA() vv vv Ev EE Ev EE   Ev EE         vE EE    EE EE EE EE EE EE EE EE  vv EE vv EE EE EE      EE EE
           gsDesign() vv vv EE EE EE EE   EE EE         EE EE    EE EE EE EE EE EE EE EE  EE EE EE EE EE EE      EE EE
     gsSurvCalendar() vv vv EE EE EE EE   EE EE         EE EE    EE EE EE EE EE EE EE EE  EE EE EE EE EE EE      EE EE
```

</details>
