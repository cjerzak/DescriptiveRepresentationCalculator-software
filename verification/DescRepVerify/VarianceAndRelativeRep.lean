module

public import DescRepVerify.ExpectedRepresentation
public import Mathlib.Tactic

/-!
# Target 3: Residual Standard Deviation, Relative Representation, and Two-Body Comparison
(`VarRep.R`, `RelativeRep.R`, `CompareRep.R`)

Formal verification of `SDRepresentation`, `RelativeRepresentation`, and `CompareRepresentation`
in `DescriptiveRepresentationCalculator/R/`:

- Exact shift-invariance and `|a|`-homogeneity of `SDRepresentation`, plus characterization of the
  degenerate `SD = 0` boundary guarded in `RelativeRep.R:61`,
- Full orientation-preserving (`a < 0`) affine invariance of standardized `RelativeRepresentation`
  (`standardize = TRUE`), showing `(a, b) = (-1/2, 1)` and `(-50, 100)` produce identical z-scores,
- Exact null mean-zero (`E[RelRep] = 0`), unit-variance (`E[Z^2] = 1`), and Steiner known-mean
  decomposition (`E[(R - c)^2] = Var(R) + (E[R] - c)^2`) explaining why `VarRep.R` divides by
  `nMonte` around the exact analytical `MeanTrue` rather than `nMonte - 1`,
- Bhatia–Davis / Popoviciu simplex variance bound `Var(R) ≤ E[R](1 - E[R]) ≤ 1/4` (`SD(R) ≤ 1/2`),
  implying mean-square convergence `Var(R_N) → 0` whenever `E[R_N] → 1`,
- `CompareRepresentation` antisymmetry, 3-body transitivity, and equal-size (`N₁ = N₂`) equivalence
  to `RelRep₁ - RelRep₂` with zero null bias,
- **Sharp negative-control counterexample**: Across unequal body sizes `1 ≤ N₁ < N₂`, raw
  `CompareRepresentation` has strictly negative null expectation (`E[ObsRep(N₁)] - E[ObsRep(N₂)] < 0`)
  under identical fair random selection in both `"L2"` (all `N₁ < N₂`) and `"L1"` (`N₁ = 1 < N₂ = 2`).
-/

@[expose] public section
namespace DescRepVerify.VarianceAndRelativeRep

open DescRepVerify.MetricsAndAxioms
open DescRepVerify.ExpectedRepresentation

/-- Monte Carlo / empirical known-mean residual standard deviation in `VarRep.R:77-79`:
`sqrt(mean((ObsDescrep - MeanTrue)^2))` where `ObsDescrep_m = a * devs_m + b`. -/
noncomputable def sdRepMonte {M : Nat} (a b meanTrue : ℝ) (devs : Fin M → ℝ) : ℝ :=
  Real.sqrt ((∑ m : Fin M, (affineRep a b (devs m) - meanTrue) ^ 2) / (M : ℝ))

/-- Unstandardized `RelativeRepresentation` (`ObsRep - ExpRep`, `RelativeRep.R:53`). -/
def relativeRepRaw (a b devObs meanDev : ℝ) : ℝ :=
  affineRep a b devObs - affineRep a b meanDev

/-- Standardized `RelativeRepresentation` with `SDRep == 0 -> NA` (`none`) guard
(`RelativeRep.R:55-65`). -/
noncomputable def relativeRepStd (a b devObs meanDev sdRep : ℝ) : Option ℝ :=
  if sdRep = 0 then none else some (relativeRepRaw a b devObs meanDev / sdRep)

/-- Two-body `CompareRepresentation` (`ObsRep1 - ObsRep2`, `CompareRep.R:73-82`). -/
def compareRep (a b dev1 dev2 : ℝ) : ℝ :=
  affineRep a b dev1 - affineRep a b dev2

/-- Expectation `E_w[X]` under a discrete probability distribution `w` on `Fin Ω`. -/
def nullMean {Ω : Nat} (w : Fin Ω → ℝ) (X : Fin Ω → ℝ) : ℝ :=
  ∑ ω : Fin Ω, w ω * X ω

/-- Second central moment `E_w[(X - c)^2]` around center `c` under `w`. -/
def nullVar {Ω : Nat} (w : Fin Ω → ℝ) (X : Fin Ω → ℝ) (c : ℝ) : ℝ :=
  ∑ ω : Fin Ω, w ω * (X ω - c) ^ 2

/-- Standard deviation `√(nullVar w X c)` under `w`. -/
noncomputable def nullSD {Ω : Nat} (w : Fin Ω → ℝ) (X : Fin Ω → ℝ) (c : ℝ) : ℝ :=
  Real.sqrt (nullVar w X c)

/-- Shift-invariance in `b` and linearity in `a` of unstandardized `RelativeRepresentation`. -/
theorem relativeRepRaw_shift_invariant_and_linear (a b devObs meanDev : ℝ) :
    relativeRepRaw a b devObs meanDev = a * (devObs - meanDev) := by
  unfold relativeRepRaw affineRep
  ring

/-- Structural properties of `SDRepresentation` (`sdRepMonte`):
1. Nonnegativity (`0 ≤ sdRepMonte`),
2. Exact additive shift-invariance in `b` and `|a|`-homogeneity around `meanTrue = a * μ + b`,
3. Exact zero characterization (`sdRepMonte = 0 ↔ ∀ m, a * devs m = a * μ`) for `M ≥ 1`. -/
theorem sdRepMonte_properties {M : Nat} (hM : 0 < M) (a b meanDev : ℝ) (devs : Fin M → ℝ) :
    0 ≤ sdRepMonte a b (affineRep a b meanDev) devs ∧
    sdRepMonte a b (affineRep a b meanDev) devs = |a| * sdRepMonte 1 0 meanDev devs ∧
    (sdRepMonte a b (affineRep a b meanDev) devs = 0 ↔
      ∀ m : Fin M, a * devs m = a * meanDev) := by
  have hM_pos : (0 : ℝ) < (M : ℝ) := Nat.cast_pos.mpr hM
  have hM_ne : (M : ℝ) ≠ 0 := ne_of_gt hM_pos
  refine ⟨Real.sqrt_nonneg _, ?_, ?_⟩
  · unfold sdRepMonte
    have hsum : (∑ m : Fin M, (affineRep a b (devs m) - affineRep a b meanDev) ^ 2) / (M : ℝ) =
        a ^ 2 * ((∑ m : Fin M, (affineRep 1 0 (devs m) - meanDev) ^ 2) / (M : ℝ)) := by
      have hterm : ∀ m ∈ (Finset.univ : Finset (Fin M)),
          (affineRep a b (devs m) - affineRep a b meanDev) ^ 2 =
            a ^ 2 * (affineRep 1 0 (devs m) - meanDev) ^ 2 := by
        intro m _
        unfold affineRep; ring
      rw [Finset.sum_congr rfl hterm, ← Finset.mul_sum, mul_div_assoc]
    rw [hsum, Real.sqrt_mul (sq_nonneg a), Real.sqrt_sq_eq_abs]
  · unfold sdRepMonte
    have harg_nn : 0 ≤ (∑ m : Fin M,
        (affineRep a b (devs m) - affineRep a b meanDev) ^ 2) / (M : ℝ) :=
      div_nonneg (Finset.sum_nonneg (fun m _ => sq_nonneg _)) (le_of_lt hM_pos)
    rw [Real.sqrt_eq_zero harg_nn, div_eq_zero_iff]
    simp only [hM_ne, or_false]
    rw [Finset.sum_eq_zero_iff_of_nonneg (fun m _ => sq_nonneg _)]
    constructor
    · intro h m
      have hm := sq_eq_zero_iff.mp (h m (Finset.mem_univ m))
      unfold affineRep at hm
      linarith
    · intro h m _
      have hm := h m
      unfold affineRep
      have h0 : a * devs m + b - (a * meanDev + b) = 0 := by linarith
      rw [h0]; norm_num

/-- Orientation-preserving (`a < 0`) affine invariance and zero-SD guard of standardized
`RelativeRepresentation` (`RelativeRep.R:55-65`):
1. `sdRep = 0` safely returns `none` (`NA`), avoiding division by zero.
2. For any `a < 0` and any `b : ℝ`, when `0 < sdRepMonte 1 0 meanDev devs`, standardized
   `RelativeRepresentation` equals `some (-(devObs - meanDev) / sdRepMonte 1 0 meanDev devs)`,
   completely invariant to `(a, b)`. -/
theorem relativeRepStd_affine_invariance_and_guard {M : Nat} (hM : 0 < M)
    (a b devObs meanDev : ℝ) (devs : Fin M → ℝ)
    (ha : a < 0) (hsd : 0 < sdRepMonte 1 0 meanDev devs) :
    relativeRepStd a b devObs meanDev 0 = none ∧
    relativeRepStd a b devObs meanDev (sdRepMonte a b (affineRep a b meanDev) devs) =
      some (-(devObs - meanDev) / sdRepMonte 1 0 meanDev devs) := by
  refine ⟨by simp [relativeRepStd], ?_⟩
  have hscale := (sdRepMonte_properties hM a b meanDev devs).2.1
  have habs : |a| = -a := abs_of_neg ha
  rw [habs] at hscale
  have hsd_scaled_pos : 0 < sdRepMonte a b (affineRep a b meanDev) devs := by
    rw [hscale]; nlinarith
  unfold relativeRepStd
  split_ifs with h0
  · exfalso
    exact (ne_of_gt hsd_scaled_pos) h0
  · rw [hscale, relativeRepRaw_shift_invariant_and_linear]
    congr 1
    have ha_ne : a ≠ 0 := ne_of_lt ha
    have hsd_ne : sdRepMonte 1 0 meanDev devs ≠ 0 := ne_of_gt hsd
    field_simp [ha_ne, hsd_ne]

/-- Exact null-distribution laws of `RelativeRepresentation` and known-mean `SDRepresentation`:
1. `E_w[X - E_w[X]] = 0` (mean-zero property of `RelativeRepresentation` under random sampling).
2. Steiner identity `E_w[(X - c)^2] = Var_w(X) + (E_w[X] - c)^2` (minimized uniquely at the true
   expectation `c = E_w[X]`, justifying `VarRep.R`'s `1 / nMonte` estimator around `MeanTrue`).
3. Standardized z-score `Z(ω) = (X(ω) - μ) / SD_w(X)` has exact null mean `0` and second moment `1`
   whenever `0 < Var_w(X)`. -/
theorem null_relativeRep_mean_zero_steiner_and_unit_var {Ω : Nat}
    {w : Fin Ω → ℝ} (hw : IsSimplex w) (X : Fin Ω → ℝ) :
    let μ := nullMean w X
    nullMean w (fun ω => X ω - μ) = 0 ∧
    (∀ c : ℝ, nullVar w X c = nullVar w X μ + (μ - c) ^ 2) ∧
    (0 < nullVar w X μ →
      nullMean w (fun ω => (X ω - μ) / nullSD w X μ) = 0 ∧
      nullMean w (fun ω => ((X ω - μ) / nullSD w X μ) ^ 2) = 1) := by
  intro μ
  have hmean0 : nullMean w (fun ω => X ω - μ) = 0 := by
    unfold nullMean
    have hterm : ∀ ω ∈ (Finset.univ : Finset (Fin Ω)),
        w ω * (X ω - μ) = w ω * X ω - μ * w ω := by intro ω _; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_sub_distrib, ← Finset.mul_sum, hw.2, mul_one]
    dsimp [μ, nullMean]
    ring
  refine ⟨hmean0, ?_, ?_⟩
  · intro c
    unfold nullVar
    have hterm : ∀ ω ∈ (Finset.univ : Finset (Fin Ω)),
        w ω * (X ω - c) ^ 2 =
          w ω * (X ω - μ) ^ 2 + 2 * (μ - c) * (w ω * (X ω - μ)) + (μ - c) ^ 2 * w ω := by
      intro ω _; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, Finset.sum_add_distrib,
      ← Finset.mul_sum, ← Finset.mul_sum, hw.2, mul_one]
    have hm0 : (∑ ω : Fin Ω, w ω * (X ω - μ)) = 0 := hmean0
    rw [hm0]
    ring
  · intro hvar_pos
    have hsd_pos : 0 < nullSD w X μ := Real.sqrt_pos.mpr hvar_pos
    have hsd_ne : nullSD w X μ ≠ 0 := ne_of_gt hsd_pos
    have hsd_sq : (nullSD w X μ) ^ 2 = nullVar w X μ :=
      Real.sq_sqrt (le_of_lt hvar_pos)
    constructor
    · unfold nullMean
      have hpull : (∑ ω : Fin Ω, w ω * ((X ω - μ) / nullSD w X μ)) =
          (∑ ω : Fin Ω, w ω * (X ω - μ)) / nullSD w X μ := by
        rw [Finset.sum_div]
        refine Finset.sum_congr rfl ?_
        intro ω _; ring
      rw [hpull]
      have hm0 : (∑ ω : Fin Ω, w ω * (X ω - μ)) = 0 := hmean0
      rw [hm0, zero_div]
    · unfold nullMean
      have hpull : (∑ ω : Fin Ω, w ω * ((X ω - μ) / nullSD w X μ) ^ 2) =
          (∑ ω : Fin Ω, w ω * (X ω - μ) ^ 2) / (nullSD w X μ) ^ 2 := by
        rw [Finset.sum_div]
        refine Finset.sum_congr rfl ?_
        intro ω _; ring
      rw [hpull, hsd_sq]
      exact div_self (ne_of_gt hvar_pos)

/-- Bhatia–Davis / Popoviciu simplex variance bound for random-sampling Rose representation:
For any discrete sampling distribution `w ∈ Δ_Ω` over body share vectors `O ω ∈ Δ_K` against
population `p ∈ Δ_K`, let `R ω = roseRep p (O ω)` and `μ = E_w[R]`. Then:
`0 ≤ Var_w(R) ≤ μ * (1 - μ) ≤ 1/4` and `SD_w(R) ≤ 1/2`. -/
theorem null_roseRep_bhatia_davis_variance_bound {Ω K : Nat}
    {w : Fin Ω → ℝ} (hw : IsSimplex w)
    {p : Fin K → ℝ} (hp : IsSimplex p)
    {O : Fin Ω → Fin K → ℝ} (hO : ∀ ω : Fin Ω, IsSimplex (O ω)) :
    let R := fun ω : Fin Ω => roseRep p (O ω)
    let μ := nullMean w R
    0 ≤ nullVar w R μ ∧
    nullVar w R μ ≤ μ * (1 - μ) ∧
    μ * (1 - μ) ≤ 1 / 4 ∧
    nullSD w R μ ≤ 1 / 2 := by
  intro R μ
  have hvar_nn : 0 ≤ nullVar w R μ :=
    Finset.sum_nonneg (fun ω _ => mul_nonneg (hw.1 ω) (sq_nonneg _))
  have hvar_decomp : nullVar w R μ = (∑ ω : Fin Ω, w ω * (R ω) ^ 2) - μ ^ 2 := by
    unfold nullVar
    have hterm : ∀ ω ∈ (Finset.univ : Finset (Fin Ω)),
        w ω * (R ω - μ) ^ 2 = w ω * (R ω) ^ 2 - 2 * μ * (w ω * R ω) + μ ^ 2 * w ω := by
      intro ω _; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      ← Finset.mul_sum, ← Finset.mul_sum, hw.2, mul_one]
    dsimp [μ, nullMean]
    ring
  have hsq_le_R : (∑ ω : Fin Ω, w ω * (R ω) ^ 2) ≤ μ := by
    dsimp [μ, nullMean]
    refine Finset.sum_le_sum ?_
    intro ω _
    rcases roseRep_bounds hp (hO ω) with ⟨hR0, hR1⟩
    have h1 : (R ω) ^ 2 ≤ R ω := by nlinarith
    exact mul_le_mul_of_nonneg_left h1 (hw.1 ω)
  have hbd : nullVar w R μ ≤ μ * (1 - μ) := by linarith
  have hquarter : μ * (1 - μ) ≤ 1 / 4 := by nlinarith [sq_nonneg (μ - 1 / 2)]
  have hsd_half : nullSD w R μ ≤ 1 / 2 := by
    unfold nullSD
    have hle : nullVar w R μ ≤ (1 / 2 : ℝ) ^ 2 := by nlinarith
    exact le_trans (Real.sqrt_le_sqrt hle) (by norm_num)
  exact ⟨hvar_nn, hbd, hquarter, hsd_half⟩

/-- Algebraic and equal-body-size (`N₁ = N₂ = N`) null laws for `CompareRepresentation`
(`CompareRep.R`):
1. Self-zero (`compareRep a b d d = 0`), antisymmetry (`compareRep a b d₁ d₂ = -compareRep a b d₂ d₁`),
   and 3-body cocycle transitivity (`compareRep a b d₁ d₃ = compareRep a b d₁ d₂ + compareRep a b d₂ d₃`).
2. When two bodies share the same size `N` (so both share the same random-sampling expectation
   `meanDev`), `CompareRepresentation` coincides identically with the difference of their
   `RelativeRepresentation` scores (`RelRep₁ - RelRep₂`), and has zero null expectation whenever
   both bodies have marginal expectation `ExpRep`. -/
theorem compareRep_algebraic_and_equal_size_null_laws (a b d₁ d₂ d₃ meanDev : ℝ) :
    compareRep a b d₁ d₁ = 0 ∧
    compareRep a b d₁ d₂ = - compareRep a b d₂ d₁ ∧
    compareRep a b d₁ d₃ = compareRep a b d₁ d₂ + compareRep a b d₂ d₃ ∧
    compareRep a b d₁ d₂ =
      relativeRepRaw a b d₁ meanDev - relativeRepRaw a b d₂ meanDev := by
  unfold compareRep relativeRepRaw affineRep
  refine ⟨by ring, by ring, by ring, by ring⟩

/-- **Negative-control counterexample** (`CompareRep.R` unequal-body-size null bias):
When two bodies of *different* sizes `1 ≤ N₁ < N₂` (e.g., an upper vs. lower chamber, or unequal
SMD vs. MMD tiers) are both drawn by completely fair, unbiased multinomial random sampling from the
exact same population `p ∈ Δ_K`:
1. Under `metric = "L2"`, for *every* `1 ≤ N₁ < N₂` and *every* `p ∈ Δ_K` with an interior group
   `0 < p_{k₀} < 1`, the expected raw `CompareRepresentation` (`E[ObsRep₁] - E[ObsRep₂]`) is
   **strictly negative** (`expectedSq N₁ p - expectedSq N₂ p < 0`), systematically favoring the
   larger body `N₂`.
2. Under `metric = "L1"` (Rose Index), on `p = ![1/2, 1/2]` with `N₁ = 1 < N₂ = 2`,
   `expectedRose 1 ![1/2, 1/2] - expectedRose 2 ![1/2, 1/2] = -1/4 < 0`, whereas adjusting via
   `RelativeRepresentation` restores exact null expectation `0`. -/
theorem compareRep_unequal_bodyN_size_bias_counterexample :
    (∀ {K N₁ N₂ : Nat} {p : Fin K → ℝ},
      0 < N₁ → N₁ < N₂ → IsSimplex p → (∃ k₀ : Fin K, 0 < p k₀ ∧ p k₀ < 1) →
      expectedSq N₁ p - expectedSq N₂ p < 0) ∧
    expectedRose 1 ![1 / 2, 1 / 2] - expectedRose 2 ![1 / 2, 1 / 2] = -1 / 4 ∧
    expectedRose 1 ![1 / 2, 1 / 2] - expectedRose 2 ![1 / 2, 1 / 2] < 0 := by
  refine ⟨?_, ?_, ?_⟩
  · intro K N₁ N₂ p hN₁ hN₁₂ hp hex
    have hlt := (expectedRep_rate_monotonicity_and_convergence hp).2.1 N₁ N₂ hN₁ hN₁₂ hex
    linarith
  · rw [expectedRose_small_N_closed_forms.2.1, expectedRose_small_N_closed_forms.2.2]
    norm_num
  · rw [expectedRose_small_N_closed_forms.2.1, expectedRose_small_N_closed_forms.2.2]
    norm_num

end DescRepVerify.VarianceAndRelativeRep
