import Mathlib.Tactic
import Mathlib.Topology.Order.IntermediateValue

/-!
Formal checks for `zeroin`, the root search of `uniroot()` in R through 4.6
(`R_zeroin2()` in `src/library/stats/src/zeroin.c`), which `gs_zeroin()` in
gsDesign follows line by line.

One iteration of the loop, in the notation of the C code:

    prev_step = b - a;
    if (fabs(fc) < fabs(fb)) { a = b; b = c; c = a; fa = fb; fb = fc; fc = fa; }
    tol_act = 2 * EPSILON * fabs(b) + tol / 2;
    new_step = (c - b) / 2;
    if (fabs(new_step) <= tol_act || fb == 0) return b;
    if (fabs(prev_step) >= tol_act && fabs(fa) > fabs(fb)) {
      cb = c - b;
      ... p, q from linear or inverse quadratic interpolation, with p >= 0 ...
      if (p < 0.75 * cb * q - fabs(tol_act * q) / 2      // rule A
          && p < fabs(prev_step * q / 2))                // rule B
        new_step = p / q;
    }
    if (fabs(new_step) < tol_act) new_step = new_step > 0 ? tol_act : -tol_act;
    a = b; fa = fb;
    b += new_step; fb = f(b);
    if ((fb > 0 && fc > 0) || (fb < 0 && fc < 0)) { c = a; fc = fa; }

The loop is modeled over the real numbers, so rounding is not part of the
model. Neither are the early return when the function is zero at an end
point of the interval and the limit on the number of iterations: the
theorems are about the iterations that the loop reaches. The interpolation
is any function that proposes `p >= 0` and `q`; `interpolate` is the one in
the C code. We prove:

* the function changes sign between `b` and `c` at the top of every
  iteration, and the last step is no longer than the bracket,
  `|b - a| ≤ |c - b|` (`inv_next`, `inv_iterate`);
* no step is longer than half the bracket (`abs_newStep_le`);
* given rule B, rule A holds exactly when the step points from `b` towards
  `c` (`ruleA_iff_inward`), so replacing rule A by that sign test leaves
  every iterate unchanged (`iterate_next'_eq`);
* when the loop stops, a root of a continuous function lies within
  `4 * EPSILON * |b| + tol` of the returned point (`exists_root_of_done`);
* the step proposed from two points is the secant step, and the step
  proposed from three points is the inverse quadratic interpolation step
  (`secant_step`, `inverse_quadratic_step`).
-/

namespace Zeroin

attribute [local instance] Classical.propDecidable

/-! ### The acceptance test for an interpolation step -/

/-- Rule A, the "three quarters" rule: `p < 0.75 * cb * q - fabs(tol_act * q) / 2`. -/
def RuleA (p q cb t : ℝ) : Prop := p < 0.75 * cb * q - |t * q| / 2

/-- Rule B, half of the last step: `p < fabs(prev_step * q / 2)`. -/
def RuleB (p q prev : ℝ) : Prop := p < |prev * q / 2|

/-- Rule A requires the step `p / q` to point from `b` towards `c`. -/
theorem inward_of_ruleA {p q cb t : ℝ} (hp : 0 ≤ p) (hA : RuleA p q cb t) : 0 < cb * q := by
  unfold RuleA at hA
  have h1 : (0.75 : ℝ) * cb * q = 0.75 * (cb * q) := by ring
  have h2 := abs_nonneg (t * q)
  rw [h1] at hA
  linarith

/-- If the last step is no longer than the bracket and the search has not
stopped, a step that passes rule B and points towards `c` passes rule A. -/
theorem ruleA_of_ruleB {p q cb prev t : ℝ} (ht : 0 ≤ t) (hterm : t < |cb| / 2)
    (hprev : |prev| ≤ |cb|) (hdir : 0 < cb * q) (hB : RuleB p q prev) : RuleA p q cb t := by
  unfold RuleA
  unfold RuleB at hB
  have hq : 0 < |q| := by
    rcases eq_or_ne q 0 with h | h
    · simp [h] at hdir
    · exact abs_pos.mpr h
  have h1 : |prev * q / 2| = |prev| * |q| / 2 := by
    rw [abs_div, abs_mul]
    norm_num
  have h2 : |t * q| = t * |q| := by rw [abs_mul, abs_of_nonneg ht]
  have h3 : (0.75 : ℝ) * cb * q = 0.75 * (|cb| * |q|) := by
    rw [← abs_mul, abs_of_pos hdir]
    ring
  have h4 : |prev| * |q| ≤ |cb| * |q| := mul_le_mul_of_nonneg_right hprev hq.le
  have h5 : t * |q| < |cb| / 2 * |q| := mul_lt_mul_of_pos_right hterm hq
  rw [h1] at hB
  rw [h2, h3]
  linarith

/-- Given rule B, rule A is the test that the step points towards `c`. -/
theorem ruleA_iff_inward {p q cb prev t : ℝ} (hp : 0 ≤ p) (ht : 0 ≤ t) (hterm : t < |cb| / 2)
    (hprev : |prev| ≤ |cb|) (hB : RuleB p q prev) : RuleA p q cb t ↔ 0 < cb * q :=
  ⟨inward_of_ruleA hp, fun h => ruleA_of_ruleB ht hterm hprev h hB⟩

/-- A step that passes rule B is shorter than half of the last step. -/
theorem abs_div_lt_of_ruleB {p q prev : ℝ} (hp : 0 ≤ p) (hB : RuleB p q prev) :
    |p / q| < |prev| / 2 := by
  unfold RuleB at hB
  have h1 : |prev * q / 2| = |prev| * |q| / 2 := by
    rw [abs_div, abs_mul]
    norm_num
  rw [h1] at hB
  have hq : 0 < |q| := by
    rcases eq_or_ne q 0 with h | h
    · subst h
      simp at hB
      linarith
    · exact abs_pos.mpr h
  rw [abs_div, abs_of_nonneg hp, div_lt_iff₀ hq]
  linarith

/-! ### The state of the loop -/

/-- The variables at the top of an iteration: `b` is the last approximation,
`a` the one before it, and `c` a point where the function has the sign
opposite to that at `b`; `fa`, `fb` and `fc` are the function values. -/
structure State where
  a : ℝ
  b : ℝ
  c : ℝ
  fa : ℝ
  fb : ℝ
  fc : ℝ

/-- The tolerance at the point `b`. -/
noncomputable def tolAct (ε tol b : ℝ) : ℝ := 2 * ε * |b| + tol / 2

/-- Swap the data so that `b` is the best approximation. -/
noncomputable def State.swap (s : State) : State :=
  if |s.fc| < |s.fb| then ⟨s.b, s.c, s.b, s.fb, s.fc, s.fb⟩ else s

theorem State.abs_swap (s : State) : |s.swap.c - s.swap.b| = |s.c - s.b| := by
  unfold State.swap
  split_ifs
  · exact abs_sub_comm _ _
  · rfl

/-- After the swap, `b` is the end of the bracket with the smaller function
value in absolute terms. -/
theorem State.abs_swap_fb_le (s : State) : |s.swap.fb| ≤ |s.swap.fc| := by
  unfold State.swap
  split_ifs with h
  · exact h.le
  · exact not_lt.mp h

/-- The step chosen before the minimal step is enforced: the interpolation
step if it is tried and accepted, half the bracket otherwise. `prev` is the
last step, `b - a` before the swap, and `s` the state after the swap. -/
noncomputable def rawStep (propose : State → ℝ × ℝ) (ε tol prev : ℝ) (s : State) : ℝ :=
  if (tolAct ε tol s.b ≤ |prev| ∧ |s.fb| < |s.fa|) ∧
      RuleA (propose s).1 (propose s).2 (s.c - s.b) (tolAct ε tol s.b) ∧
      RuleB (propose s).1 (propose s).2 prev
  then (propose s).1 / (propose s).2 else (s.c - s.b) / 2

/-- A step is at least the tolerance long. -/
noncomputable def forceStep (t step : ℝ) : ℝ :=
  if |step| < t then (if 0 < step then t else -t) else step

/-- The step taken from `b`. -/
noncomputable def newStep (propose : State → ℝ × ℝ) (ε tol prev : ℝ) (s : State) : ℝ :=
  forceStep (tolAct ε tol s.b) (rawStep propose ε tol prev s)

/-- The loop stops: the bracket is narrow enough, or the function is zero at `b`. -/
def Done (ε tol : ℝ) (s : State) : Prop :=
  |(s.swap.c - s.swap.b) / 2| ≤ tolAct ε tol s.swap.b ∨ s.swap.fb = 0

/-- One iteration that does not stop. -/
noncomputable def next (f : ℝ → ℝ) (propose : State → ℝ × ℝ) (ε tol : ℝ) (s : State) : State :=
  if (0 < f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap) ∧ 0 < s.swap.fc) ∨
      (f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap) < 0 ∧ s.swap.fc < 0)
  then
    ⟨s.swap.b, s.swap.b + newStep propose ε tol (s.b - s.a) s.swap, s.swap.b,
      s.swap.fb, f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap), s.swap.fb⟩
  else
    ⟨s.swap.b, s.swap.b + newStep propose ε tol (s.b - s.a) s.swap, s.swap.c,
      s.swap.fb, f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap), s.swap.fc⟩

/-- The state before the first iteration: `c = a`. -/
def init (f : ℝ → ℝ) (a b : ℝ) : State := ⟨a, b, a, f a, f b, f a⟩

/-! ### Invariants -/

/-- What holds at the top of every iteration: the stored values are those of
the function, the function changes sign between `b` and `c`, and the last
step is no longer than the bracket. -/
structure Inv (f : ℝ → ℝ) (s : State) : Prop where
  fa : s.fa = f s.a
  fb : s.fb = f s.b
  fc : s.fc = f s.c
  sign : s.fb * s.fc ≤ 0
  last : |s.b - s.a| ≤ |s.c - s.b|

theorem inv_init {f : ℝ → ℝ} {a b : ℝ} (h : f a * f b ≤ 0) : Inv f (init f a b) where
  fa := rfl
  fb := rfl
  fc := rfl
  sign := by
    change f b * f a ≤ 0
    linarith [mul_comm (f a) (f b)]
  last := (abs_sub_comm b a).le

theorem Inv.swap_fb {f : ℝ → ℝ} {s : State} (h : Inv f s) : s.swap.fb = f s.swap.b := by
  unfold State.swap
  split_ifs
  · exact h.fc
  · exact h.fb

theorem Inv.swap_fc {f : ℝ → ℝ} {s : State} (h : Inv f s) : s.swap.fc = f s.swap.c := by
  unfold State.swap
  split_ifs
  · exact h.fb
  · exact h.fc

theorem Inv.swap_sign {f : ℝ → ℝ} {s : State} (h : Inv f s) : s.swap.fb * s.swap.fc ≤ 0 := by
  unfold State.swap
  split_ifs
  · change s.fc * s.fb ≤ 0
    linarith [h.sign, mul_comm s.fb s.fc]
  · exact h.sign

theorem abs_forceStep_le {t step w : ℝ} (ht : t ≤ w) (hs : |step| ≤ w) :
    |forceStep t step| ≤ w := by
  unfold forceStep
  split_ifs with h1 h2
  · have h0 : 0 ≤ t := (abs_nonneg step).trans h1.le
    rw [abs_of_nonneg h0]
    exact ht
  · have h0 : 0 ≤ t := (abs_nonneg step).trans h1.le
    rw [abs_neg, abs_of_nonneg h0]
    exact ht
  · exact hs

theorem abs_rawStep_le {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol prev : ℝ} {s : State} (hprev : |prev| ≤ |s.c - s.b|) :
    |rawStep propose ε tol prev s| ≤ |s.c - s.b| / 2 := by
  unfold rawStep
  split_ifs with h
  · have := abs_div_lt_of_ruleB (hpos s) h.2.2
    linarith
  · rw [abs_div]
    norm_num

/-- No step is longer than half the bracket: an accepted interpolation step
is shorter than half of the last step, which is no longer than the bracket. -/
theorem abs_newStep_le {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol prev : ℝ} {s : State} (hterm : tolAct ε tol s.b < |(s.c - s.b) / 2|)
    (hprev : |prev| ≤ |s.c - s.b|) :
    |newStep propose ε tol prev s| ≤ |s.c - s.b| / 2 := by
  have hhalf : |(s.c - s.b) / 2| = |s.c - s.b| / 2 := by
    rw [abs_div]
    norm_num
  rw [hhalf] at hterm
  exact abs_forceStep_le hterm.le (abs_rawStep_le hpos hprev)

/-- An iteration that does not stop preserves the invariants. -/
theorem inv_next {f : ℝ → ℝ} {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol : ℝ} {s : State} (h : Inv f s) (hd : ¬ Done ε tol s) :
    Inv f (next f propose ε tol s) := by
  have hterm : tolAct ε tol s.swap.b < |(s.swap.c - s.swap.b) / 2| := by
    unfold Done at hd
    push Not at hd
    exact hd.1
  have hprev : |s.b - s.a| ≤ |s.swap.c - s.swap.b| := by
    rw [State.abs_swap]
    exact h.last
  have hstep := abs_newStep_le (ε := ε) (tol := tol) hpos hterm hprev
  have hsign := h.swap_sign
  unfold next
  split_ifs with hs
  · refine ⟨h.swap_fb, rfl, h.swap_fb, ?_, ?_⟩
    · change f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap) * s.swap.fb ≤ 0
      rcases hs with ⟨h1, h2⟩ | ⟨h1, h2⟩
      · have h3 : s.swap.fb ≤ 0 := by
          by_contra hc
          push Not at hc
          linarith [mul_pos hc h2]
        linarith [mul_nonneg h1.le (neg_nonneg.mpr h3)]
      · have h3 : 0 ≤ s.swap.fb := by
          by_contra hc
          push Not at hc
          linarith [mul_pos_of_neg_of_neg hc h2]
        linarith [mul_nonneg (neg_nonneg.mpr h1.le) h3]
    · change |s.swap.b + newStep propose ε tol (s.b - s.a) s.swap - s.swap.b| ≤
        |s.swap.b - (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap)|
      rw [abs_sub_comm]
  · refine ⟨h.swap_fb, rfl, h.swap_fc, ?_, ?_⟩
    · change f (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap) * s.swap.fc ≤ 0
      exact not_lt.mp fun hc => hs (mul_pos_iff.mp hc)
    · change |s.swap.b + newStep propose ε tol (s.b - s.a) s.swap - s.swap.b| ≤
        |s.swap.c - (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap)|
      have e1 : s.swap.b + newStep propose ε tol (s.b - s.a) s.swap - s.swap.b =
          newStep propose ε tol (s.b - s.a) s.swap := by ring
      have e2 : s.swap.c - (s.swap.b + newStep propose ε tol (s.b - s.a) s.swap) =
          (s.swap.c - s.swap.b) - newStep propose ε tol (s.b - s.a) s.swap := by ring
      rw [e1, e2]
      have := abs_sub_abs_le_abs_sub (s.swap.c - s.swap.b)
        (newStep propose ε tol (s.b - s.a) s.swap)
      linarith

/-- The invariants hold at the top of every iteration the loop reaches. -/
theorem inv_iterate {f : ℝ → ℝ} {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol : ℝ} {s₀ : State} (h₀ : Inv f s₀) (n : ℕ)
    (hn : ∀ m < n, ¬ Done ε tol ((next f propose ε tol)^[m] s₀)) :
    Inv f ((next f propose ε tol)^[n] s₀) := by
  induction n with
  | zero => exact h₀
  | succ n ih =>
    rw [Function.iterate_succ_apply']
    exact inv_next hpos (ih fun m hm => hn m (Nat.lt_succ_of_lt hm)) (hn n (Nat.lt_succ_self n))

/-! ### Rule A is a sign test -/

/-- `rawStep` with rule A replaced by the test that the step points towards `c`. -/
noncomputable def rawStep' (propose : State → ℝ × ℝ) (ε tol prev : ℝ) (s : State) : ℝ :=
  if (tolAct ε tol s.b ≤ |prev| ∧ |s.fb| < |s.fa|) ∧
      0 < (s.c - s.b) * (propose s).2 ∧
      RuleB (propose s).1 (propose s).2 prev
  then (propose s).1 / (propose s).2 else (s.c - s.b) / 2

/-- `next` with rule A replaced by the sign test. -/
noncomputable def next' (f : ℝ → ℝ) (propose : State → ℝ × ℝ) (ε tol : ℝ) (s : State) : State :=
  if (0 < f (s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap)) ∧ 0 < s.swap.fc) ∨
      (f (s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap)) < 0 ∧ s.swap.fc < 0)
  then
    ⟨s.swap.b, s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap), s.swap.b,
      s.swap.fb, f (s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap)), s.swap.fb⟩
  else
    ⟨s.swap.b, s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap), s.swap.c,
      s.swap.fb, f (s.swap.b + forceStep (tolAct ε tol s.swap.b)
        (rawStep' propose ε tol (s.b - s.a) s.swap)), s.swap.fc⟩

theorem rawStep'_eq {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol prev : ℝ} {s : State} (ht : 0 ≤ tolAct ε tol s.b)
    (hterm : tolAct ε tol s.b < |(s.c - s.b) / 2|) (hprev : |prev| ≤ |s.c - s.b|) :
    rawStep' propose ε tol prev s = rawStep propose ε tol prev s := by
  have hhalf : |(s.c - s.b) / 2| = |s.c - s.b| / 2 := by
    rw [abs_div]
    norm_num
  rw [hhalf] at hterm
  unfold rawStep rawStep'
  by_cases hB : RuleB (propose s).1 (propose s).2 prev
  · simp only [ruleA_iff_inward (hpos s) ht hterm hprev hB]
  · simp only [hB, and_false]

theorem tolAct_nonneg {ε tol : ℝ} (hε : 0 ≤ ε) (htol : 0 ≤ tol) (b : ℝ) :
    0 ≤ tolAct ε tol b := by
  unfold tolAct
  have := mul_nonneg (mul_nonneg (by norm_num : (0 : ℝ) ≤ 2) hε) (abs_nonneg b)
  linarith

/-- On a state the loop reaches, the iteration with the sign test in place
of rule A gives the same state. -/
theorem next'_eq {f : ℝ → ℝ} {propose : State → ℝ × ℝ} (hpos : ∀ s, 0 ≤ (propose s).1)
    {ε tol : ℝ} (hε : 0 ≤ ε) (htol : 0 ≤ tol) {s : State} (h : Inv f s)
    (hd : ¬ Done ε tol s) : next' f propose ε tol s = next f propose ε tol s := by
  have hterm : tolAct ε tol s.swap.b < |(s.swap.c - s.swap.b) / 2| := by
    unfold Done at hd
    push Not at hd
    exact hd.1
  have hprev : |s.b - s.a| ≤ |s.swap.c - s.swap.b| := by
    rw [State.abs_swap]
    exact h.last
  unfold next' next newStep
  rw [rawStep'_eq hpos (tolAct_nonneg hε htol _) hterm hprev]

/-- Replacing rule A by the sign test leaves every iterate unchanged. -/
theorem iterate_next'_eq {f : ℝ → ℝ} {propose : State → ℝ × ℝ}
    (hpos : ∀ s, 0 ≤ (propose s).1) {ε tol : ℝ} (hε : 0 ≤ ε) (htol : 0 ≤ tol)
    {s₀ : State} (h₀ : Inv f s₀) (n : ℕ)
    (hn : ∀ m < n, ¬ Done ε tol ((next f propose ε tol)^[m] s₀)) :
    (next' f propose ε tol)^[n] s₀ = (next f propose ε tol)^[n] s₀ := by
  induction n with
  | zero => rfl
  | succ n ih =>
    have hm : ∀ m < n, ¬ Done ε tol ((next f propose ε tol)^[m] s₀) :=
      fun m hm => hn m (Nat.lt_succ_of_lt hm)
    rw [Function.iterate_succ_apply', Function.iterate_succ_apply', ih hm]
    exact next'_eq hpos hε htol (inv_iterate hpos h₀ n hm) (hn n (Nat.lt_succ_self n))

/-! ### The result -/

/-- When the loop stops, a root of a continuous function lies between `b`
and `c`, within `4 * EPSILON * |b| + tol` of the returned point `b`. -/
theorem exists_root_of_done {f : ℝ → ℝ} {ε tol : ℝ} {s : State} (hε : 0 ≤ ε) (htol : 0 ≤ tol)
    (h : Inv f s) (hd : Done ε tol s) (hf : ContinuousOn f (Set.uIcc s.swap.b s.swap.c)) :
    ∃ x ∈ Set.uIcc s.swap.b s.swap.c, f x = 0 ∧ |x - s.swap.b| ≤ 4 * ε * |s.swap.b| + tol := by
  rcases hd with hw | h0
  · have hmem : (0 : ℝ) ∈ Set.uIcc (f s.swap.b) (f s.swap.c) := by
      rw [← h.swap_fb, ← h.swap_fc]
      rcases mul_nonpos_iff.mp h.swap_sign with ⟨h1, h2⟩ | ⟨h1, h2⟩
      · exact Set.mem_uIcc.mpr (Or.inr ⟨h2, h1⟩)
      · exact Set.mem_uIcc.mpr (Or.inl ⟨h1, h2⟩)
    obtain ⟨x, hx, hfx⟩ := intermediate_value_uIcc hf hmem
    refine ⟨x, hx, hfx, ?_⟩
    have h1 : |x - s.swap.b| ≤ |s.swap.c - s.swap.b| := Set.abs_sub_left_of_mem_uIcc hx
    have h2 : |(s.swap.c - s.swap.b) / 2| = |s.swap.c - s.swap.b| / 2 := by
      rw [abs_div]
      norm_num
    unfold tolAct at hw
    rw [h2] at hw
    linarith
  · refine ⟨s.swap.b, Set.left_mem_uIcc, ?_, ?_⟩
    · rw [← h.swap_fb]
      exact h0
    · have := tolAct_nonneg hε htol s.swap.b
      unfold tolAct at this
      rw [sub_self, abs_zero]
      linarith

/-! ### The interpolation of the C code -/

/-- `p` and `q` before the signs are settled: linear interpolation if only
two distinct points are known, inverse quadratic interpolation otherwise. -/
noncomputable def interpolateRaw (s : State) : ℝ × ℝ :=
  if s.a = s.c then
    ((s.c - s.b) * (s.fb / s.fa), 1 - s.fb / s.fa)
  else
    (s.fb / s.fa * ((s.c - s.b) * (s.fa / s.fc) * (s.fa / s.fc - s.fb / s.fc) -
        (s.b - s.a) * (s.fb / s.fc - 1)),
      (s.fa / s.fc - 1) * (s.fb / s.fc - 1) * (s.fb / s.fa - 1))

/-- `if (p > 0) q = -q; else p = -p;` -/
noncomputable def normalize (pq : ℝ × ℝ) : ℝ × ℝ :=
  if 0 < pq.1 then (pq.1, -pq.2) else (-pq.1, pq.2)

/-- The interpolation of the C code. -/
noncomputable def interpolate (s : State) : ℝ × ℝ := normalize (interpolateRaw s)

theorem normalize_fst_nonneg (pq : ℝ × ℝ) : 0 ≤ (normalize pq).1 := by
  unfold normalize
  split_ifs with h
  · exact h.le
  · change 0 ≤ -pq.1
    linarith [not_lt.mp h]

theorem interpolate_fst_nonneg (s : State) : 0 ≤ (interpolate s).1 :=
  normalize_fst_nonneg _

/-- Settling the signs changes the sign of the quotient. -/
theorem normalize_div (pq : ℝ × ℝ) : (normalize pq).1 / (normalize pq).2 = -(pq.1 / pq.2) := by
  unfold normalize
  split_ifs
  · change pq.1 / -pq.2 = -(pq.1 / pq.2)
    rw [div_neg]
  · change -pq.1 / pq.2 = -(pq.1 / pq.2)
    rw [neg_div]

/-- With two distinct points the proposed point is that of the secant
method. -/
theorem secant_step {s : State} (hac : s.a = s.c) (hfa : s.fa ≠ 0) (hne : s.fa ≠ s.fb) :
    s.b + (interpolate s).1 / (interpolate s).2 =
      s.b - s.fb * (s.b - s.a) / (s.fb - s.fa) := by
  have h1 : s.fa - s.fb ≠ 0 := sub_ne_zero.mpr hne
  have h2 : s.fb - s.fa ≠ 0 := sub_ne_zero.mpr (Ne.symm hne)
  unfold interpolate
  rw [normalize_div]
  unfold interpolateRaw
  rw [if_pos hac, ← hac]
  change s.b + -((s.a - s.b) * (s.fb / s.fa) / (1 - s.fb / s.fa)) =
    s.b - s.fb * (s.b - s.a) / (s.fb - s.fa)
  have h3 : 1 - s.fb / s.fa ≠ 0 := by
    rw [sub_ne_zero]
    intro h
    exact hne (by field_simp at h; linarith)
  field_simp
  ring

/-- With three distinct points the proposed point is the value at zero of
the quadratic in `y` that passes through `(fa, a)`, `(fb, b)` and `(fc, c)`:
inverse quadratic interpolation. -/
theorem inverse_quadratic_step {s : State} (hac : s.a ≠ s.c) (hfa : s.fa ≠ 0) (hfc : s.fc ≠ 0)
    (hab : s.fa ≠ s.fb) (hbc : s.fb ≠ s.fc) (hca : s.fc ≠ s.fa) :
    s.b + (interpolate s).1 / (interpolate s).2 =
      s.a * s.fb * s.fc / ((s.fa - s.fb) * (s.fa - s.fc)) +
      s.b * s.fa * s.fc / ((s.fb - s.fa) * (s.fb - s.fc)) +
      s.c * s.fa * s.fb / ((s.fc - s.fa) * (s.fc - s.fb)) := by
  have h1 : s.fa - s.fb ≠ 0 := sub_ne_zero.mpr hab
  have h2 : s.fb - s.fa ≠ 0 := sub_ne_zero.mpr (Ne.symm hab)
  have h3 : s.fb - s.fc ≠ 0 := sub_ne_zero.mpr hbc
  have h4 : s.fc - s.fb ≠ 0 := sub_ne_zero.mpr (Ne.symm hbc)
  have h5 : s.fc - s.fa ≠ 0 := sub_ne_zero.mpr hca
  have h6 : s.fa - s.fc ≠ 0 := sub_ne_zero.mpr (Ne.symm hca)
  have h7 : s.fa / s.fc - 1 ≠ 0 := by
    rw [sub_ne_zero]
    intro h
    exact hca (by field_simp at h; linarith)
  have h8 : s.fb / s.fc - 1 ≠ 0 := by
    rw [sub_ne_zero]
    intro h
    exact hbc (by field_simp at h; linarith)
  have h9 : s.fb / s.fa - 1 ≠ 0 := by
    rw [sub_ne_zero]
    intro h
    exact hab (by field_simp at h; linarith)
  unfold interpolate
  rw [normalize_div]
  unfold interpolateRaw
  rw [if_neg hac]
  change s.b + -(s.fb / s.fa * ((s.c - s.b) * (s.fa / s.fc) * (s.fa / s.fc - s.fb / s.fc) -
        (s.b - s.a) * (s.fb / s.fc - 1)) /
      ((s.fa / s.fc - 1) * (s.fb / s.fc - 1) * (s.fb / s.fa - 1))) = _
  field_simp
  ring

/-! ### The search of `uniroot()` -/

/-- The invariants hold throughout the search of `uniroot()` when the
function values at the end points are not of the same sign. -/
theorem zeroin_inv {f : ℝ → ℝ} {a b ε tol : ℝ} (h : f a * f b ≤ 0) (n : ℕ)
    (hn : ∀ m < n, ¬ Done ε tol ((next f interpolate ε tol)^[m] (init f a b))) :
    Inv f ((next f interpolate ε tol)^[n] (init f a b)) :=
  inv_iterate interpolate_fst_nonneg (inv_init h) n hn

/-- In the search of `uniroot()`, replacing rule A by the sign test leaves
every iterate unchanged. -/
theorem zeroin_ruleA_redundant {f : ℝ → ℝ} {a b ε tol : ℝ} (hε : 0 ≤ ε) (htol : 0 ≤ tol)
    (h : f a * f b ≤ 0) (n : ℕ)
    (hn : ∀ m < n, ¬ Done ε tol ((next f interpolate ε tol)^[m] (init f a b))) :
    (next' f interpolate ε tol)^[n] (init f a b) =
      (next f interpolate ε tol)^[n] (init f a b) :=
  iterate_next'_eq interpolate_fst_nonneg hε htol (inv_init h) n hn

/-- When the search of `uniroot()` stops after `n` iterations, a root of a
continuous function lies within `4 * EPSILON * |root| + tol` of the returned
point. -/
theorem zeroin_root {f : ℝ → ℝ} {a b ε tol : ℝ} (hε : 0 ≤ ε) (htol : 0 ≤ tol)
    (h : f a * f b ≤ 0) (hf : Continuous f) (n : ℕ)
    (hn : ∀ m < n, ¬ Done ε tol ((next f interpolate ε tol)^[m] (init f a b)))
    (hd : Done ε tol ((next f interpolate ε tol)^[n] (init f a b))) :
    ∃ x, f x = 0 ∧
      |x - ((next f interpolate ε tol)^[n] (init f a b)).swap.b| ≤
        4 * ε * |((next f interpolate ε tol)^[n] (init f a b)).swap.b| + tol := by
  obtain ⟨x, -, hx, hle⟩ :=
    exists_root_of_done hε htol (zeroin_inv h n hn) hd hf.continuousOn
  exact ⟨x, hx, hle⟩

end Zeroin
