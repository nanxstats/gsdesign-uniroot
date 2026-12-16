# zeroin: formal checks for the root search of gsDesign

Lean 4 + Mathlib proofs about `zeroin`, the root search of `uniroot()` in R
through 4.6, which `gs_zeroin()` in gsDesign follows line by line
(see `Zeroin/Basic.lean`). The loop is modeled over the real numbers, so
rounding is not part of the model.

- The function changes sign between `b` and `c` at the top of every
  iteration, and the last step is no longer than the bracket.
- No step is longer than half the bracket.
- Given the rule that compares an interpolation step with half of the last
  step, the "three quarters" rule of the acceptance test holds exactly when
  the step points from `b` towards `c`. Replacing it by that sign test leaves
  every iterate unchanged.
- When the loop stops, a root of a continuous function lies within
  `4 * EPSILON * |root| + tol` of the returned point.
- The proposed steps are those of the secant method and of inverse quadratic
  interpolation.

Build with `lake build` (Mathlib cache: `lake exe cache get`).
