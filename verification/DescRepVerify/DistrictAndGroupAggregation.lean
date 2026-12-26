module

public import DescRepVerify.VarianceAndRelativeRep
public import Mathlib.Tactic

/-!
# Target 4: District & Group Aggregation, Jensen Convexity, and Dirichlet District Models
(`DistrictRep.R`, `GroupRep.R`, and `inst_appendix_derivations.tex`)

Formal verification of `GroupRepresentation` (`GroupRep.R`), multi-district weighted aggregation,
and `ExpectedDistrictRepresentation` (`DistrictRep.R`, Propositions 1–4 and the finite-electorate
Dirichlet–multinomial approximation in `inst_appendix_derivations.tex`):

- Per-group `Shortfall` and `ShortfallRatio` (`GroupRep.R:89-95`): zero-sum balance on `Δ_K`,
  exact reconstruction of `roseRep` and `sqRep`, population-weighted `ShortfallRatio` neutrality,
  `ShortfallRatio = 1 ↔ o_k = 0` and `= 0 ↔ o_k = p_k`, and concrete rank-reversal witness between
  large-group `Shortfall` and small-group `ShortfallRatio`,
- Multi-district weighted aggregation convexity: national body representation is at least the
  weighted average of district representations under both `roseRep` (`L1` Jensen inequality) and
  `sqRep` (exact `L2` between-district variance gap identity),
- **Exact sign-alignment characterization**: national `roseRep` equals the weighted average of
  district `roseRep`s (`w_d > 0`) *if and only if* `(p_{d₁,k} - o_{d₁,k})(p_{d₂,k} - o_{d₂,k}) ≥ 0`
  for all groups `k` and district pairs `(d₁, d₂)` (no cross-district cancellation), plus concrete
  2-district SMD cancellation counterexample,
- `DistrictRep.R` Propositions 1–4 (`ExpectedDistrictRepresentation`):
  1. Proposition 1 moment reduction `A - B + C = α_k(α₀ - α_k) / (D α₀ (α₀ + 1))` and exact bridge
     `expectedDistrictRandom p α₀ D = 1 - (α₀ / (α₀ + 1)) * (1 - closedFormExpectedSq D p)` linking
     `α₀ → ∞` to single-body `ExpectedRepresentation(..., BodyN = D, metric = "L2")` and `α₀ → 0⁺` to `1`,
  2. Proposition 2 `O(1/D)` convergence to `1` as `D → ∞` under random sampling,
  3. Propositions 3 & 4 exact `1/D` finite-to-asymptotic affinity decomposition for general `K`,
     and symmetric-group `π = p` proportionality `= 1`,
  4. **Sharp negative-control counterexample**: under affinity voting, whenever plurality
     probabilities mismatch population shares (`π ≠ p`), the `D → ∞` limit is strictly `< 1`,
  5. Finite-electorate Dirichlet–multinomial bridge (`n = 1` degenerate zero vs. `O(1/(Dn))`
     convergence to Proposition 1 as electorate size `n → ∞`).
-/

@[expose] public section
namespace DescRepVerify.DistrictAndGroupAggregation

open DescRepVerify.MetricsAndAxioms
open DescRepVerify.ExpectedRepresentation
open DescRepVerify.VarianceAndRelativeRep

/-! ## Part 1: Per-Group Diagnostics (`GroupRep.R`) -/

/-- Per-group representational shortfall `PopShare_k - BodyShare_k` (`GroupRep.R:89`). -/
def shortfall {K : Nat} (p o : Fin K → ℝ) (k : Fin K) : ℝ :=
  p k - o k

/-- Relative shortfall `Shortfall_k / PopShare_k` (`GroupRep.R:94`). -/
noncomputable def shortfallRatio {K : Nat} (p o : Fin K → ℝ) (k : Fin K) : ℝ :=
  shortfall p o k / p k

/-- Exact diagnostic decompositions of `GroupRepresentation`:
on `Δ_K`, group shortfalls sum to `0` and reconstruct `roseRep`, `1 - roseRep`, and `sqRep`. -/
theorem groupShortfall_zero_sum_and_reconstruction {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    (∑ k : Fin K, shortfall p o k) = 0 ∧
    roseRep p o = 1 - (1 / 2 : ℝ) * (∑ k : Fin K, |shortfall p o k|) ∧
    1 - roseRep p o = (∑ k : Fin K, max (shortfall p o k) 0) ∧
    sqRep p o = 1 - (1 / 2 : ℝ) * (∑ k : Fin K, (shortfall p o k) ^ 2) := by
  refine ⟨?_, ?_, ?_, ?_⟩
  · unfold shortfall
    rw [Finset.sum_sub_distrib, hp.2, ho.2, sub_self]
  · unfold roseRep affineRep l1Dev shortfall
    ring
  · simpa [shortfall] using (roseRep_seat_shift_identity hp ho).1
  · unfold sqRep affineRep l2Dev shortfall
    ring

/-- Exact characterizations and population-weighted neutrality of `ShortfallRatio` (`GroupRep.R:25-29`):
for `p, o ∈ Δ_K` and `0 < p_k`:
1. `shortfallRatio p o k ≤ 1`,
2. `shortfallRatio p o k = 1 ↔ o k = 0` (group entirely absent from body),
3. `shortfallRatio p o k = 0 ↔ o k = p k` (proportional group representation),
4. When `∀ j, 0 < p j`, `∑_j p_j * shortfallRatio p o j = 0`. -/
theorem groupShortfallRatio_laws {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) (k : Fin K) (hpk : 0 < p k) :
    shortfallRatio p o k ≤ 1 ∧
    (shortfallRatio p o k = 1 ↔ o k = 0) ∧
    (shortfallRatio p o k = 0 ↔ o k = p k) ∧
    ((∀ j : Fin K, 0 < p j) → (∑ j : Fin K, p j * shortfallRatio p o j) = 0) := by
  have hpk_ne : p k ≠ 0 := ne_of_gt hpk
  have hok_nn : 0 ≤ o k := ho.1 k
  refine ⟨?_, ?_, ?_, ?_⟩
  · unfold shortfallRatio shortfall
    rw [div_le_one hpk]
    linarith
  · unfold shortfallRatio shortfall
    rw [div_eq_one_iff_eq hpk_ne]
    constructor <;> intro h <;> linarith
  · unfold shortfallRatio shortfall
    rw [div_eq_zero_iff]
    simp only [hpk_ne, or_false]
    constructor <;> intro h <;> linarith
  · intro hall
    have hcongr : ∀ j ∈ (Finset.univ : Finset (Fin K)),
        p j * shortfallRatio p o j = shortfall p o j := by
      intro j _
      unfold shortfallRatio
      exact mul_div_cancel₀ _ (ne_of_gt (hall j))
    rw [Finset.sum_congr rfl hcongr]
    exact (groupShortfall_zero_sum_and_reconstruction hp ho).1

/-- Concrete rank-reversal witness (`GroupRep.R:7-9` & `inst.tex:1126`):
A large minority (`p₀ = 2/5, o₀ = 1/5`) and a small minority (`p₁ = 1/20, o₁ = 1/100`) exhibit
`shortfall p o 1 < shortfall p o 0` (`0.04 < 0.20`), yet `shortfallRatio p o 0 < shortfallRatio p o 1`
(`0.50 < 0.80`). -/
theorem groupShortfall_vs_ratio_rank_reversal_witness :
    let p : Fin 3 → ℝ := ![2 / 5, 1 / 20, 11 / 20]
    let o : Fin 3 → ℝ := ![1 / 5, 1 / 100, 79 / 100]
    IsSimplex p ∧ IsSimplex o ∧
    shortfall p o 1 < shortfall p o 0 ∧
    shortfallRatio p o 0 < shortfallRatio p o 1 := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_⟩
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_three]; norm_num
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_three]; norm_num
  · unfold shortfall; norm_num
  · unfold shortfallRatio shortfall; norm_num

/-! ## Part 2: Multi-District Weighted Aggregation Convexity & Cancellation -/

/-- Weighted national aggregate share vector `aggShare w x k = ∑_{d=1}^D w_d x_{d,k}`. -/
def aggShare {D K : Nat} (w : Fin D → ℝ) (x : Fin D → Fin K → ℝ) : Fin K → ℝ :=
  fun k => ∑ d : Fin D, w d * x d k

/-- Convex combinations of district share vectors remain on the simplex `Δ_K`. -/
theorem aggShare_isSimplex {D K : Nat} {w : Fin D → ℝ} {x : Fin D → Fin K → ℝ}
    (hw : IsSimplex w) (hx : ∀ d : Fin D, IsSimplex (x d)) :
    IsSimplex (aggShare w x) := by
  constructor
  · intro k
    unfold aggShare
    exact Finset.sum_nonneg (fun d _ => mul_nonneg (hw.1 d) ((hx d).1 k))
  · unfold aggShare
    rw [Finset.sum_comm]
    have hinner : ∀ d ∈ (Finset.univ : Finset (Fin D)),
        (∑ k : Fin K, w d * x d k) = w d := by
      intro d _
      rw [← Finset.mul_sum, (hx d).2, mul_one]
    rw [Finset.sum_congr rfl hinner, hw.2]

/-- **Multi-District Jensen Inequality for `roseRep` (`L1`)**:
Aggregate national Rose representation is always at least the district-weight average of
district-level Rose representations. -/
theorem national_roseRep_ge_weighted_district_roseRep {D K : Nat}
    {w : Fin D → ℝ} (hw : IsSimplex w)
    (pDist oDist : Fin D → Fin K → ℝ) :
    (∑ d : Fin D, w d * roseRep (pDist d) (oDist d)) ≤
      roseRep (aggShare w pDist) (aggShare w oDist) := by
  have hdev_le : l1Dev (aggShare w pDist) (aggShare w oDist) ≤
      ∑ d : Fin D, w d * l1Dev (pDist d) (oDist d) := by
    unfold l1Dev aggShare
    have hswap : (∑ d : Fin D, w d * ∑ k : Fin K, |pDist d k - oDist d k|) =
        ∑ k : Fin K, ∑ d : Fin D, w d * |pDist d k - oDist d k| := by
      simp_rw [Finset.mul_sum]
      exact Finset.sum_comm
    rw [hswap]
    refine Finset.sum_le_sum ?_
    intro k _
    have hsub : (∑ d : Fin D, w d * pDist d k) - (∑ d : Fin D, w d * oDist d k) =
        ∑ d : Fin D, w d * (pDist d k - oDist d k) := by
      rw [← Finset.sum_sub_distrib]
      refine Finset.sum_congr rfl ?_
      intro d _; ring
    rw [hsub]
    calc
      |∑ d : Fin D, w d * (pDist d k - oDist d k)|
          ≤ ∑ d : Fin D, |w d * (pDist d k - oDist d k)| := Finset.abs_sum_le_sum_abs _ _
      _ = ∑ d : Fin D, w d * |pDist d k - oDist d k| := by
            refine Finset.sum_congr rfl ?_
            intro d _
            rw [abs_mul, abs_of_nonneg (hw.1 d)]
  have hlin : (∑ d : Fin D, w d * roseRep (pDist d) (oDist d)) =
      1 - (1 / 2 : ℝ) * (∑ d : Fin D, w d * l1Dev (pDist d) (oDist d)) := by
    unfold roseRep affineRep
    have hterm : ∀ d ∈ (Finset.univ : Finset (Fin D)),
        w d * ((-1 / 2 : ℝ) * l1Dev (pDist d) (oDist d) + 1) =
          w d - (1 / 2 : ℝ) * (w d * l1Dev (pDist d) (oDist d)) := by
      intro d _; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_sub_distrib, ← Finset.mul_sum, hw.2]
  rw [hlin]
  unfold roseRep affineRep
  linarith

/-- **Exact Multi-District `L2` Variance-Gap Identity & Jensen Inequality for `sqRep`**:
National `sqRep` exceeds weighted district `sqRep` by `(1/2)` times the between-district variance
of group shortfalls. -/
theorem national_sqRep_exact_variance_gap_and_jensen {D K : Nat}
    {w : Fin D → ℝ} (hw : IsSimplex w)
    (pDist oDist : Fin D → Fin K → ℝ) :
    sqRep (aggShare w pDist) (aggShare w oDist) -
        (∑ d : Fin D, w d * sqRep (pDist d) (oDist d)) =
      (1 / 2 : ℝ) * ∑ k : Fin K, ∑ d : Fin D,
        w d * ((pDist d k - oDist d k) - (aggShare w pDist k - aggShare w oDist k)) ^ 2 ∧
    (∑ d : Fin D, w d * sqRep (pDist d) (oDist d)) ≤
      sqRep (aggShare w pDist) (aggShare w oDist) := by
  have hgap : sqRep (aggShare w pDist) (aggShare w oDist) -
      (∑ d : Fin D, w d * sqRep (pDist d) (oDist d)) =
      (1 / 2 : ℝ) * ∑ k : Fin K, ∑ d : Fin D,
        w d * ((pDist d k - oDist d k) - (aggShare w pDist k - aggShare w oDist k)) ^ 2 := by
    have hinner : ∀ k : Fin K,
        (∑ d : Fin D,
          w d * ((pDist d k - oDist d k) - (aggShare w pDist k - aggShare w oDist k)) ^ 2) =
        (∑ d : Fin D, w d * (pDist d k - oDist d k) ^ 2) -
          (aggShare w pDist k - aggShare w oDist k) ^ 2 := by
      intro k
      set μk := aggShare w pDist k - aggShare w oDist k
      have hμk : (∑ d : Fin D, w d * (pDist d k - oDist d k)) = μk := by
        dsimp [μk, aggShare]
        rw [← Finset.sum_sub_distrib]
        refine Finset.sum_congr rfl ?_
        intro d _; ring
      have hterm : ∀ d ∈ (Finset.univ : Finset (Fin D)),
          w d * ((pDist d k - oDist d k) - μk) ^ 2 =
            w d * (pDist d k - oDist d k) ^ 2 -
              2 * μk * (w d * (pDist d k - oDist d k)) + μk ^ 2 * w d := by
        intro d _; ring
      rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, Finset.sum_sub_distrib,
        ← Finset.mul_sum, ← Finset.mul_sum, hμk, hw.2, mul_one]
      ring
    simp_rw [hinner]
    rw [Finset.sum_sub_distrib]
    have hswap : (∑ k : Fin K, ∑ d : Fin D, w d * (pDist d k - oDist d k) ^ 2) =
        ∑ d : Fin D, w d * l2Dev (pDist d) (oDist d) := by
      unfold l2Dev
      simp_rw [Finset.mul_sum]
      exact Finset.sum_comm
    have hlin : (∑ d : Fin D, w d * sqRep (pDist d) (oDist d)) =
        1 - (1 / 2 : ℝ) * (∑ d : Fin D, w d * l2Dev (pDist d) (oDist d)) := by
      unfold sqRep affineRep
      have hterm : ∀ d ∈ (Finset.univ : Finset (Fin D)),
          w d * ((-1 / 2 : ℝ) * l2Dev (pDist d) (oDist d) + 1) =
            w d - (1 / 2 : ℝ) * (w d * l2Dev (pDist d) (oDist d)) := by
        intro d _; ring
      rw [Finset.sum_congr rfl hterm, Finset.sum_sub_distrib, ← Finset.mul_sum, hw.2]
    rw [hswap, hlin]
    unfold sqRep affineRep l2Dev
    ring
  refine ⟨hgap, ?_⟩
  have hnn : 0 ≤ (1 / 2 : ℝ) * ∑ k : Fin K, ∑ d : Fin D,
      w d * ((pDist d k - oDist d k) - (aggShare w pDist k - aggShare w oDist k)) ^ 2 :=
    mul_nonneg (by norm_num)
      (Finset.sum_nonneg (fun k _ =>
        Finset.sum_nonneg (fun d _ => mul_nonneg (hw.1 d) (sq_nonneg _))))
  linarith

/-- **Exact Sign-Alignment Equality Characterization for Multi-District Rose Aggregation**:
With strictly positive district weights `w_d > 0` (`∑ w_d = 1`), aggregate national `roseRep`
equals the weighted average of district `roseRep`s **if and only if** no group experiences
opposing over- and under-representation signs across any two districts `d₁, d₂`. -/
theorem national_roseRep_eq_weighted_iff_no_sign_cancellation {D K : Nat}
    {w : Fin D → ℝ} (hw : IsSimplex w) (hw_pos : ∀ d : Fin D, 0 < w d)
    (pDist oDist : Fin D → Fin K → ℝ) :
    roseRep (aggShare w pDist) (aggShare w oDist) =
        (∑ d : Fin D, w d * roseRep (pDist d) (oDist d)) ↔
      ∀ (k : Fin K) (d₁ d₂ : Fin D),
        0 ≤ (pDist d₁ k - oDist d₁ k) * (pDist d₂ k - oDist d₂ k) := by
  have hlin : (∑ d : Fin D, w d * roseRep (pDist d) (oDist d)) =
      1 - (1 / 2 : ℝ) * (∑ k : Fin K, ∑ d : Fin D, w d * |pDist d k - oDist d k|) := by
    unfold roseRep affineRep l1Dev
    have hterm : ∀ d ∈ (Finset.univ : Finset (Fin D)),
        w d * ((-1 / 2 : ℝ) * (∑ k : Fin K, |pDist d k - oDist d k|) + 1) =
          w d - (1 / 2 : ℝ) * (∑ k : Fin K, w d * |pDist d k - oDist d k|) := by
      intro d _; rw [← Finset.mul_sum]; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_sub_distrib, ← Finset.mul_sum, hw.2, Finset.sum_comm]
  have hagg : ∀ k : Fin K,
      aggShare w pDist k - aggShare w oDist k = ∑ d : Fin D, w d * (pDist d k - oDist d k) := by
    intro k
    unfold aggShare
    rw [← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl ?_
    intro d _; ring
  have htri_k : ∀ k : Fin K,
      |∑ d : Fin D, w d * (pDist d k - oDist d k)| ≤
        ∑ d : Fin D, w d * |pDist d k - oDist d k| := by
    intro k
    calc
      |∑ d : Fin D, w d * (pDist d k - oDist d k)|
          ≤ ∑ d : Fin D, |w d * (pDist d k - oDist d k)| := Finset.abs_sum_le_sum_abs _ _
      _ = ∑ d : Fin D, w d * |pDist d k - oDist d k| := by
            refine Finset.sum_congr rfl ?_
            intro d _; rw [abs_mul, abs_of_nonneg (hw.1 d)]
  have hmain_equiv :
      (roseRep (aggShare w pDist) (aggShare w oDist) =
        ∑ d : Fin D, w d * roseRep (pDist d) (oDist d)) ↔
      (∀ k : Fin K,
        |∑ d : Fin D, w d * (pDist d k - oDist d k)| =
          ∑ d : Fin D, w d * |pDist d k - oDist d k|) := by
    rw [hlin]
    unfold roseRep affineRep l1Dev
    simp_rw [hagg]
    have hlin2 : ((-1 / 2 : ℝ) * (∑ k : Fin K, |∑ d : Fin D, w d * (pDist d k - oDist d k)|) + 1 =
        1 - (1 / 2 : ℝ) * (∑ k : Fin K, ∑ d : Fin D, w d * |pDist d k - oDist d k|)) ↔
        (∑ k : Fin K, |∑ d : Fin D, w d * (pDist d k - oDist d k)|) =
          (∑ k : Fin K, ∑ d : Fin D, w d * |pDist d k - oDist d k|) := by
      constructor <;> intro h <;> linarith
    rw [hlin2, Finset.sum_eq_sum_iff_of_le (fun k _ => htri_k k)]
    simp
  rw [hmain_equiv]
  constructor
  · intro hall k d₁ d₂
    have hk := hall k
    let u : Fin D → ℝ := fun d => w d * (pDist d k - oDist d k)
    have hu_abs : ∀ d : Fin D, w d * |pDist d k - oDist d k| = |u d| := by
      intro d
      dsimp [u]
      rw [abs_mul, abs_of_pos (hw_pos d)]
    simp_rw [hu_abs] at hk
    have hsq : (|∑ d : Fin D, u d|) ^ 2 = (∑ d : Fin D, |u d|) ^ 2 := by rw [hk]
    rw [sq_abs] at hsq
    have hsq_lhs : (∑ d : Fin D, u d) ^ 2 = ∑ i : Fin D, ∑ j : Fin D, u i * u j := by
      rw [sq, Finset.sum_mul]
      refine Finset.sum_congr rfl ?_
      intro i _; rw [Finset.mul_sum]
    have hsq_rhs : (∑ d : Fin D, |u d|) ^ 2 = ∑ i : Fin D, ∑ j : Fin D, |u i * u j| := by
      rw [sq, Finset.sum_mul]
      refine Finset.sum_congr rfl ?_
      intro i _
      rw [Finset.mul_sum]
      refine Finset.sum_congr rfl ?_
      intro j _; rw [← abs_mul]
    rw [hsq_lhs, hsq_rhs] at hsq
    have hinner_le : ∀ i : Fin D,
        (∑ j : Fin D, u i * u j) ≤ ∑ j : Fin D, |u i * u j| :=
      fun i => Finset.sum_le_sum (fun j _ => le_abs_self _)
    have hi_eq := (Finset.sum_eq_sum_iff_of_le (fun i _ => hinner_le i)).mp hsq d₁ (Finset.mem_univ d₁)
    have hij_eq := (Finset.sum_eq_sum_iff_of_le
      (fun j _ => le_abs_self (u d₁ * u j))).mp hi_eq d₂ (Finset.mem_univ d₂)
    have hu_nn : 0 ≤ u d₁ * u d₂ := abs_eq_self.mp hij_eq.symm
    have hw12 : 0 < w d₁ * w d₂ := mul_pos (hw_pos d₁) (hw_pos d₂)
    have hfac : u d₁ * u d₂ = (w d₁ * w d₂) * ((pDist d₁ k - oDist d₁ k) * (pDist d₂ k - oDist d₂ k)) := by
      dsimp [u]; ring
    rw [hfac] at hu_nn
    exact nonneg_of_mul_nonneg_right hu_nn hw12
  · intro hsign k
    let u : Fin D → ℝ := fun d => w d * (pDist d k - oDist d k)
    have hu_abs : ∀ d : Fin D, w d * |pDist d k - oDist d k| = |u d| := by
      intro d
      dsimp [u]
      rw [abs_mul, abs_of_pos (hw_pos d)]
    simp_rw [hu_abs]
    change |∑ d : Fin D, u d| = ∑ d : Fin D, |u d|
    have hsq_eq : (|∑ d : Fin D, u d|) ^ 2 = (∑ d : Fin D, |u d|) ^ 2 := by
      rw [sq_abs, sq, sq, Finset.sum_mul, Finset.sum_mul]
      refine Finset.sum_congr rfl ?_
      intro d₁ _
      rw [Finset.mul_sum, Finset.mul_sum]
      refine Finset.sum_congr rfl ?_
      intro d₂ _
      rw [← abs_mul]
      have hu12_nn : 0 ≤ u d₁ * u d₂ := by
        have hfac : u d₁ * u d₂ =
            (w d₁ * w d₂) * ((pDist d₁ k - oDist d₁ k) * (pDist d₂ k - oDist d₂ k)) := by
          dsimp [u]; ring
        rw [hfac]
        exact mul_nonneg (le_of_lt (mul_pos (hw_pos d₁) (hw_pos d₂))) (hsign k d₁ d₂)
      exact (abs_of_nonneg hu12_nn).symm
    have hlhs_nn : 0 ≤ |∑ d : Fin D, u d| := abs_nonneg _
    have hrhs_nn : 0 ≤ ∑ d : Fin D, |u d| := Finset.sum_nonneg (fun d _ => abs_nonneg _)
    nlinarith

/-- **Negative-control counterexample** (Cross-district SMD cancellation gap):
In a 2-district equal-weight SMD polity (`w = ![1/2, 1/2]`, `p = ![1/2, 1/2]`) where District 0
elects Group 0 (`![1, 0]`) and District 1 elects Group 1 (`![0, 1]`), every single district has
low representation `roseRep = 1/2` (weighted district average `= 1/2`), yet opposing district
shortfalls cancel in the national chamber to yield exact proportionality `roseRep = 1 > 1/2`. -/
theorem cross_district_cancellation_strict_gap_counterexample :
    let w : Fin 2 → ℝ := ![1 / 2, 1 / 2]
    let pDist : Fin 2 → Fin 2 → ℝ := fun _ => ![1 / 2, 1 / 2]
    let oDist : Fin 2 → Fin 2 → ℝ := ![![1, 0], ![0, 1]]
    IsSimplex w ∧
    (∑ d : Fin 2, w d * roseRep (pDist d) (oDist d)) = 1 / 2 ∧
    roseRep (aggShare w pDist) (aggShare w oDist) = 1 ∧
    (∑ d : Fin 2, w d * roseRep (pDist d) (oDist d)) <
      roseRep (aggShare w pDist) (aggShare w oDist) := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_⟩
  · refine ⟨?_, ?_⟩
    · intro d; fin_cases d <;> norm_num
    · simp [Fin.sum_univ_two]; norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]
    norm_num
  · unfold roseRep affineRep l1Dev aggShare
    simp [Fin.sum_univ_two]
    norm_num
  · unfold roseRep affineRep l1Dev aggShare
    simp [Fin.sum_univ_two]
    norm_num

/-! ## Part 3: Dirichlet District Models (`DistrictRep.R` Propositions 1–4 & Finite-Electorate Bridge) -/

/-- Single-district Dirichlet second moment `E[P_{kd}^2] = α_k(α_k + 1) / (α₀(α₀ + 1))`
with `α_k = α₀ * p_k` (`inst_appendix_derivations.tex:105`). -/
noncomputable def dirichletSecondMoment (pk α₀ : ℝ) : ℝ :=
  (α₀ * pk) * (α₀ * pk + 1) / (α₀ * (α₀ + 1))

/-- Aggregate population second moment `A_k = E[P_k^2]` across `D` i.i.d. Dirichlet districts
(`inst_appendix_derivations.tex:112`). -/
noncomputable def districtMomentA (pk α₀ : ℝ) (D : Nat) : ℝ :=
  (1 / (D : ℝ) ^ 2) * ((D : ℝ) * dirichletSecondMoment pk α₀ + (D : ℝ) * ((D : ℝ) - 1) * pk ^ 2)

/-- Seat-share second moment `C_k = E[(G_k^SMD)^2]` under random district selection
(`inst_appendix_derivations.tex:149`). -/
noncomputable def districtRandomMomentC (pk : ℝ) (D : Nat) : ℝ :=
  (1 / (D : ℝ) ^ 2) * ((D : ℝ) * pk + (D : ℝ) * ((D : ℝ) - 1) * pk ^ 2)

/-- `ExpectedDistrictRepresentation(..., selectionRule = "random")` (`DistrictRep.R:146-147`). -/
noncomputable def expectedDistrictRandom {K : Nat} (p : Fin K → ℝ) (α₀ : ℝ) (D : Nat) : ℝ :=
  affineRep (-1 / 2) 1
    (∑ k : Fin K, (α₀ * p k) * (α₀ - α₀ * p k) / ((D : ℝ) * α₀ * (α₀ + 1)))

/-- `ExpectedDistrictRepresentation(..., selectionRule = "affinity")` for finite `D`
(`DistrictRep.R:182-186`). -/
noncomputable def expectedDistrictAffinityFinite {K : Nat}
    (p : Fin K → ℝ) (α₀ : ℝ) (π μ : Fin K → ℝ) (D : Nat) : ℝ :=
  let A := fun k : Fin K =>
    (p k) ^ 2 + (α₀ * p k) * (α₀ - α₀ * p k) / (α₀ ^ 2 * (α₀ + 1) * (D : ℝ))
  let B := fun k : Fin K =>
    2 * μ k / (D : ℝ) + 2 * ((D : ℝ) - 1) * p k * π k / (D : ℝ)
  let C := fun k : Fin K =>
    π k / (D : ℝ) + ((D : ℝ) - 1) * (π k) ^ 2 / (D : ℝ)
  affineRep (-1 / 2) 1 (∑ k : Fin K, (A k - B k + C k))

/-- `ExpectedDistrictRepresentation(..., nDistricts = Inf, selectionRule = "affinity")`
(`DistrictRep.R:178`). -/
noncomputable def expectedDistrictAffinityInf {K : Nat} (p π : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (∑ k : Fin K, (p k - π k) ^ 2)

/-- Finite-electorate (`n` voters per district) Dirichlet–multinomial expected squared deviation
under random district selection (`inst_appendix_derivations.tex:558`). -/
noncomputable def finiteElectorateRandomSqDev (pk α₀ : ℝ) (D n : Nat) : ℝ :=
  (1 / (D : ℝ)) * pk * (1 - pk) * (α₀ * ((n : ℝ) - 1)) / ((n : ℝ) * (α₀ + 1))

/-- **Propositions 1 & 2 (`DistrictRep.R` `selectionRule = "random"`) + Concentration Bridge**:
For `α₀ > 0` and `D ≥ 1`:
1. Raw i.i.d. district moments `A_k - 2 A_k + C_k` reduce identically to
   `α_k (α₀ - α_k) / (D α₀ (α₀ + 1))`.
2. Exact concentration bridge to single-body `ExpectedRepresentation(..., BodyN = D, metric = "L2")`:
   `expectedDistrictRandom p α₀ D = 1 - (α₀ / (α₀ + 1)) * (1 - expectedSq D p)`.
3. For `p ∈ Δ_K` with an interior group `0 < p_{k₀} < 1`,
   `expectedSq D p < expectedDistrictRandom p α₀ D ∧ expectedDistrictRandom p α₀ D < 1`.
4. Proposition 2 uniform `O(1/D)` convergence bound:
   `1 - 1 / (2 * D) ≤ expectedDistrictRandom p α₀ D ∧ expectedDistrictRandom p α₀ D ≤ 1`. -/
theorem districtRandom_prop1_prop2_and_bridge {K D : Nat} {p : Fin K → ℝ} {α₀ : ℝ}
    (hD : 0 < D) (hα₀ : 0 < α₀) (hp : IsSimplex p) :
    (∀ k : Fin K,
      districtMomentA (p k) α₀ D - 2 * districtMomentA (p k) α₀ D +
        districtRandomMomentC (p k) D =
      (α₀ * p k) * (α₀ - α₀ * p k) / ((D : ℝ) * α₀ * (α₀ + 1))) ∧
    expectedDistrictRandom p α₀ D =
      1 - (α₀ / (α₀ + 1)) * (1 - expectedSq D p) ∧
    ((∃ k₀ : Fin K, 0 < p k₀ ∧ p k₀ < 1) →
      expectedSq D p < expectedDistrictRandom p α₀ D ∧
      expectedDistrictRandom p α₀ D < 1) ∧
    (1 - 1 / (2 * (D : ℝ)) ≤ expectedDistrictRandom p α₀ D ∧
      expectedDistrictRandom p α₀ D ≤ 1) := by
  have hD_pos : (0 : ℝ) < (D : ℝ) := Nat.cast_pos.mpr hD
  have hD_ne : (D : ℝ) ≠ 0 := ne_of_gt hD_pos
  have hα₀_ne : α₀ ≠ 0 := ne_of_gt hα₀
  have hα1_pos : 0 < α₀ + 1 := by linarith
  have hα1_ne : α₀ + 1 ≠ 0 := ne_of_gt hα1_pos
  have hbridge : expectedDistrictRandom p α₀ D =
      1 - (α₀ / (α₀ + 1)) * (1 - expectedSq D p) := by
    rw [(expectedRep_pmf_eq_closedForms hD hp).2.1]
    unfold expectedDistrictRandom closedFormExpectedSq affineRep
    have hterm : ∀ k ∈ (Finset.univ : Finset (Fin K)),
        (α₀ * p k) * (α₀ - α₀ * p k) / ((D : ℝ) * α₀ * (α₀ + 1)) =
          (α₀ / (α₀ + 1)) * (p k * (1 - p k) / (D : ℝ)) := by
      intro k _
      field_simp [hD_ne, hα₀_ne, hα1_ne]
    rw [Finset.sum_congr rfl hterm, ← Finset.mul_sum, ← Finset.sum_div]
    ring
  refine ⟨?_, hbridge, ?_, ?_⟩
  · intro k
    unfold districtMomentA districtRandomMomentC dirichletSecondMoment
    field_simp [hD_ne, hα₀_ne, hα1_ne]
    ring
  · rintro ⟨k₀, hk₀_pos, hk₀_lt1⟩
    have hsq_lt1 := (expectedRose_strict_downward_bias hD hp k₀ hk₀_pos hk₀_lt1).2.2.1
    have h1msq_pos : 0 < 1 - expectedSq D p := by linarith
    have hfrac_pos : 0 < α₀ / (α₀ + 1) := div_pos hα₀ hα1_pos
    have hfrac_lt1 : α₀ / (α₀ + 1) < 1 := (div_lt_one hα1_pos).mpr (by linarith)
    rw [hbridge]
    constructor
    · nlinarith
    · nlinarith
  · rw [hbridge, (expectedRep_pmf_eq_closedForms hD hp).2.1]
    unfold closedFormExpectedSq affineRep
    have hsum_nn : 0 ≤ ∑ k : Fin K, p k * (1 - p k) := by
      refine Finset.sum_nonneg ?_
      intro k _
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      nlinarith
    have hsum_le1 : (∑ k : Fin K, p k * (1 - p k)) ≤ 1 := by
      have hle : ∀ k ∈ (Finset.univ : Finset (Fin K)), p k * (1 - p k) ≤ p k := by
        intro k _
        rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
        nlinarith
      calc
        (∑ k : Fin K, p k * (1 - p k)) ≤ ∑ k : Fin K, p k := Finset.sum_le_sum hle
        _ = 1 := hp.2
    have hfrac_nn : 0 ≤ α₀ / (α₀ + 1) := div_nonneg (le_of_lt hα₀) (le_of_lt hα1_pos)
    have hfrac_le1 : α₀ / (α₀ + 1) ≤ 1 := le_of_lt ((div_lt_one hα1_pos).mpr (by linarith))
    have hdiv_nn : 0 ≤ (∑ k : Fin K, p k * (1 - p k)) / (D : ℝ) :=
      div_nonneg hsum_nn (le_of_lt hD_pos)
    have hdiv_le : (∑ k : Fin K, p k * (1 - p k)) / (D : ℝ) ≤ 1 / (D : ℝ) :=
      div_le_div_of_nonneg_right hsum_le1 (le_of_lt hD_pos)
    have hprod_nn : 0 ≤ (α₀ / (α₀ + 1)) * ((∑ k : Fin K, p k * (1 - p k)) / (D : ℝ)) :=
      mul_nonneg hfrac_nn hdiv_nn
    have hprod_le : (α₀ / (α₀ + 1)) * ((∑ k : Fin K, p k * (1 - p k)) / (D : ℝ)) ≤
        1 / (D : ℝ) := by
      calc
        (α₀ / (α₀ + 1)) * ((∑ k : Fin K, p k * (1 - p k)) / (D : ℝ))
            ≤ 1 * (1 / (D : ℝ)) := mul_le_mul hfrac_le1 hdiv_le hdiv_nn zero_le_one
        _ = 1 / (D : ℝ) := one_mul _
    have hhalf : (1 / 2 : ℝ) * (1 / (D : ℝ)) = 1 / (2 * (D : ℝ)) := by ring
    constructor <;> linarith

/-- **Propositions 3 & 4 (`DistrictRep.R` `selectionRule = "affinity"`)**:
1. For any `K ≥ 1`, `D ≥ 1`, and `α₀ > 0`, `expectedDistrictAffinityFinite` decomposes into the
   `D → ∞` Proposition 4 limit `expectedDistrictAffinityInf p π` plus an exact `1 / (2D)` residual:
   `expectedDistrictAffinityFinite p α₀ π μ D = expectedDistrictAffinityInf p π -
     (1 / (2 * D)) * ∑_k (p_k(1 - p_k)/(α₀ + 1) - 2(μ_k - p_k π_k) + π_k(1 - π_k))`.
2. Symmetry proportionality: `expectedDistrictAffinityInf p π = 1 ↔ p = π` (so symmetric groups
   with `p_k = π_k = 1/K` achieve `1` in the large-`D` limit). -/
theorem districtAffinity_prop3_and_prop4 {K D : Nat}
    (p π μ : Fin K → ℝ) {α₀ : ℝ} (hD : 0 < D) (hα₀ : 0 < α₀) :
    expectedDistrictAffinityFinite p α₀ π μ D =
      expectedDistrictAffinityInf p π -
        (1 / (2 * (D : ℝ))) * ∑ k : Fin K,
          (p k * (1 - p k) / (α₀ + 1) - 2 * (μ k - p k * π k) + π k * (1 - π k)) ∧
    (expectedDistrictAffinityInf p π = 1 ↔ p = π) := by
  have hD_ne : (D : ℝ) ≠ 0 := ne_of_gt (Nat.cast_pos.mpr hD)
  have hα₀_ne : α₀ ≠ 0 := ne_of_gt hα₀
  have hα1_ne : α₀ + 1 ≠ 0 := ne_of_gt (by linarith)
  constructor
  · dsimp only [expectedDistrictAffinityFinite, expectedDistrictAffinityInf, affineRep]
    have hterm : ∀ k ∈ (Finset.univ : Finset (Fin K)),
        ((p k) ^ 2 + (α₀ * p k) * (α₀ - α₀ * p k) / (α₀ ^ 2 * (α₀ + 1) * (D : ℝ)) -
          (2 * μ k / (D : ℝ) + 2 * ((D : ℝ) - 1) * p k * π k / (D : ℝ)) +
          (π k / (D : ℝ) + ((D : ℝ) - 1) * (π k) ^ 2 / (D : ℝ))) =
        (p k - π k) ^ 2 +
          (1 / (D : ℝ)) *
            (p k * (1 - p k) / (α₀ + 1) - 2 * (μ k - p k * π k) + π k * (1 - π k)) := by
      intro k _
      field_simp [hD_ne, hα₀_ne, hα1_ne]
      ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, ← Finset.mul_sum]
    ring
  · simpa [expectedDistrictAffinityInf, sqRep, l2Dev] using sqRep_eq_one_iff p π

/-- **Negative-control counterexample** (Asymmetric affinity voting fails large-`D` proportionality):
Unlike Proposition 2 (`selectionRule = "random"`, which *always* converges to `1` as `D → ∞`),
under largest-group-wins affinity voting whenever plurality win probabilities deviate from
population shares (`π ≠ p`, e.g., `p = ![3/10, 7/10]` with dispersed plurality `π = ![0, 1]`),
the `D → ∞` limit is strictly `< 1` (`91 / 100 < 1`). -/
theorem districtAffinity_asymmetric_limit_lt_one_counterexample :
    (∀ {K : Nat} (p π : Fin K → ℝ), p ≠ π → expectedDistrictAffinityInf p π < 1) ∧
    expectedDistrictAffinityInf (![3 / 10, 7 / 10] : Fin 2 → ℝ) (![0, 1] : Fin 2 → ℝ) =
      91 / 100 ∧
    expectedDistrictAffinityInf (![3 / 10, 7 / 10] : Fin 2 → ℝ) (![0, 1] : Fin 2 → ℝ) < 1 := by
  refine ⟨?_, ?_, ?_⟩
  · intro K p π hne
    have hle : expectedDistrictAffinityInf p π ≤ 1 := by
      unfold expectedDistrictAffinityInf affineRep
      have hnn : 0 ≤ ∑ k : Fin K, (p k - π k) ^ 2 :=
        Finset.sum_nonneg (fun k _ => sq_nonneg _)
      linarith
    have hneq1 : expectedDistrictAffinityInf p π ≠ 1 := by
      intro heq
      exact hne ((sqRep_eq_one_iff p π).mp heq)
    exact lt_of_le_of_ne hle hneq1
  · unfold expectedDistrictAffinityInf affineRep
    simp [Fin.sum_univ_two]
    norm_num
  · unfold expectedDistrictAffinityInf affineRep
    simp [Fin.sum_univ_two]
    norm_num

/-- Finite-electorate Dirichlet–multinomial bridge (`inst_appendix_derivations.tex:536-582`):
1. At `n = 1` voter per district, `finiteElectorateRandomSqDev pk α₀ D 1 = 0` (mechanically perfect
   representation, explaining why `D → ∞` is a fixed-large-`n` institutional benchmark rather than
   subdividing a fixed electorate down to single-voter districts).
2. For any `n ≥ 1`, `D ≥ 1`, and `α₀ > 0`, the exact discrepancy between Proposition 1's continuous
   Dirichlet moment and the `n`-voter Dirichlet–multinomial moment is
   `pk * (1 - pk) * α₀ / (D * n * (α₀ + 1))` (`O(1 / (D n))`). -/
theorem finiteElectorate_dirichlet_multinomial_bridge (pk α₀ : ℝ) {D n : Nat}
    (hD : 0 < D) (hn : 0 < n) (hα₀ : 0 < α₀) :
    finiteElectorateRandomSqDev pk α₀ D 1 = 0 ∧
    (α₀ * pk) * (α₀ - α₀ * pk) / ((D : ℝ) * α₀ * (α₀ + 1)) -
        finiteElectorateRandomSqDev pk α₀ D n =
      pk * (1 - pk) * α₀ / ((D : ℝ) * (n : ℝ) * (α₀ + 1)) := by
  have hD_ne : (D : ℝ) ≠ 0 := ne_of_gt (Nat.cast_pos.mpr hD)
  have hn_ne : (n : ℝ) ≠ 0 := ne_of_gt (Nat.cast_pos.mpr hn)
  have hα₀_ne : α₀ ≠ 0 := ne_of_gt hα₀
  have hα1_ne : α₀ + 1 ≠ 0 := ne_of_gt (by linarith)
  constructor
  · unfold finiteElectorateRandomSqDev
    norm_num
  · unfold finiteElectorateRandomSqDev
    field_simp [hD_ne, hn_ne, hα₀_ne, hα1_ne]
    ring

/-- Cancelled `α₀`-regularized form of `expectedDistrictAffinityFinite`, eliminating the
removable `α₀^2 / α₀^2` singularity in `DistrictRep.R:182`'s `A_term`. -/
noncomputable def expectedDistrictAffinityCancelled {K : Nat}
    (p : Fin K → ℝ) (α₀ : ℝ) (π μ : Fin K → ℝ) (D : Nat) : ℝ :=
  let A := fun k : Fin K => (p k) ^ 2 + p k * (1 - p k) / ((α₀ + 1) * (D : ℝ))
  let B := fun k : Fin K =>
    2 * μ k / (D : ℝ) + 2 * ((D : ℝ) - 1) * p k * π k / (D : ℝ)
  let C := fun k : Fin K =>
    π k / (D : ℝ) + ((D : ℝ) - 1) * (π k) ^ 2 / (D : ℝ)
  affineRep (-1 / 2) 1 (∑ k : Fin K, (A k - B k + C k))

/-- **`DistrictRep.R:182` `α₀^2` Cancellation vs. `0 / 0` Underflow Boundary**:
1. For every `α₀ ≠ 0`, `DistrictRep.R:182`'s uncancelled second-moment ratio
   `(α₀ * p_k) * (α₀ - α₀ * p_k) / (α₀^2 * (α₀ + 1) * D)` equals `p_k * (1 - p_k) / ((α₀ + 1) * D)`,
   so `expectedDistrictAffinityFinite p α₀ π μ D = expectedDistrictAffinityCancelled p α₀ π μ D`.
2. In the pure-segregation `α₀ → 0⁺` vertex limit (where districts collapse to simplex vertices
   with probabilities `p_k`, so `π = p` and `μ = p`), `expectedDistrictAffinityCancelled p 0 p p D = 1`
   smoothly for every `D ≥ 1`.
3. By contrast, at `α₀ = 0` (or when `α₀^2` underflows to `0.0` in IEEE-754 double precision, e.g.
   `concentration = 1e-300`), both numerator and denominator of the uncancelled term vanish (`0 / 0`). -/
theorem districtAffinity_termA_alpha0_sq_cancellation {K D : Nat}
    (p π μ : Fin K → ℝ) (pk α₀ : ℝ) (hD : 0 < D) :
    (α₀ ≠ 0 →
      (α₀ * pk) * (α₀ - α₀ * pk) / (α₀ ^ 2 * (α₀ + 1) * (D : ℝ)) =
        pk * (1 - pk) / ((α₀ + 1) * (D : ℝ)) ∧
      expectedDistrictAffinityFinite p α₀ π μ D =
        expectedDistrictAffinityCancelled p α₀ π μ D) ∧
    expectedDistrictAffinityCancelled p 0 p p D = 1 ∧
    ((0 : ℝ) * pk) * ((0 : ℝ) - (0 : ℝ) * pk) = 0 ∧
    ((0 : ℝ) ^ 2 * ((0 : ℝ) + 1) * (D : ℝ)) = 0 := by
  have hD_ne : (D : ℝ) ≠ 0 := ne_of_gt (Nat.cast_pos.mpr hD)
  have hcancel : ∀ x : ℝ, α₀ ≠ 0 →
      (α₀ * x) * (α₀ - α₀ * x) / (α₀ ^ 2 * (α₀ + 1) * (D : ℝ)) =
        x * (1 - x) / ((α₀ + 1) * (D : ℝ)) := by
    intro x hα₀
    have hnum : (α₀ * x) * (α₀ - α₀ * x) = α₀ ^ 2 * (x * (1 - x)) := by ring
    have hden : α₀ ^ 2 * (α₀ + 1) * (D : ℝ) = α₀ ^ 2 * ((α₀ + 1) * (D : ℝ)) := by ring
    rw [hnum, hden, mul_div_mul_left _ _ (pow_ne_zero 2 hα₀)]
  refine ⟨?_, ?_, by ring, by ring⟩
  · intro hα₀
    refine ⟨hcancel pk hα₀, ?_⟩
    dsimp only [expectedDistrictAffinityFinite, expectedDistrictAffinityCancelled]
    congr 1
    refine Finset.sum_congr rfl ?_
    intro k _
    rw [hcancel (p k) hα₀]
  · dsimp only [expectedDistrictAffinityCancelled, affineRep]
    have hzero : (∑ k : Fin K,
        ((p k) ^ 2 + p k * (1 - p k) / (((0 : ℝ) + 1) * (D : ℝ)) -
          (2 * p k / (D : ℝ) + 2 * ((D : ℝ) - 1) * p k * p k / (D : ℝ)) +
          (p k / (D : ℝ) + ((D : ℝ) - 1) * (p k) ^ 2 / (D : ℝ)))) = 0 := by
      refine Finset.sum_eq_zero ?_
      intro k _
      rw [zero_add, one_mul]
      apply mul_right_cancel₀ hD_ne
      rw [zero_mul]
      simp only [add_mul, sub_mul, div_mul_cancel₀ _ hD_ne]
      ring
    rw [hzero]
    ring

/-- **Explicit `ε`-`D₀` Large-`D` Convergence Corollary for Proposition 4 (`D → ∞`)**:
For any `p, π, μ : Fin K → ℝ` and `α₀ > 0`, `expectedDistrictAffinityFinite p α₀ π μ D` converges
to `expectedDistrictAffinityInf p π` as `D → ∞`. -/
theorem districtAffinity_large_D_convergence {K : Nat}
    (p π μ : Fin K → ℝ) {α₀ : ℝ} (hα₀ : 0 < α₀) :
    ∀ ε : ℝ, 0 < ε → ∃ D₀ : Nat, 0 < D₀ ∧ ∀ D : Nat, D₀ ≤ D →
      |expectedDistrictAffinityFinite p α₀ π μ D - expectedDistrictAffinityInf p π| < ε := by
  intro ε hε
  let C : ℝ := ∑ k : Fin K,
    (p k * (1 - p k) / (α₀ + 1) - 2 * (μ k - p k * π k) + π k * (1 - π k))
  let D₀ : Nat := Int.toNat ⌊|C| / (2 * ε)⌋ + 1
  refine ⟨D₀, Nat.succ_pos _, ?_⟩
  intro D hDD₀
  have hD_pos : 0 < D := lt_of_lt_of_le (Nat.succ_pos _) hDD₀
  have hD_real_pos : (0 : ℝ) < (D : ℝ) := Nat.cast_pos.mpr hD_pos
  have hdecomp := (districtAffinity_prop3_and_prop4 p π μ hD_pos hα₀).1
  have hdiff : expectedDistrictAffinityFinite p α₀ π μ D -
      expectedDistrictAffinityInf p π = -(C / (2 * (D : ℝ))) := by
    rw [hdecomp]
    dsimp [C]
    ring
  rw [hdiff, abs_neg, abs_div, abs_of_pos (by positivity : (0 : ℝ) < 2 * (D : ℝ))]
  have hq_nn : 0 ≤ |C| / (2 * ε) := div_nonneg (abs_nonneg C) (by positivity)
  have hfl_nn : 0 ≤ ⌊|C| / (2 * ε)⌋ := Int.floor_nonneg.mpr hq_nn
  have hcast : ((Int.toNat ⌊|C| / (2 * ε)⌋ : Nat) : ℝ) = (⌊|C| / (2 * ε)⌋ : ℝ) := by
    exact_mod_cast Int.toNat_of_nonneg hfl_nn
  have hlt_D₀ : |C| / (2 * ε) < (D₀ : ℝ) := by
    dsimp [D₀]
    push_cast
    rw [hcast]
    exact Int.lt_floor_add_one _
  have hlt_D : |C| / (2 * ε) < (D : ℝ) := lt_of_lt_of_le hlt_D₀ (Nat.cast_le.mpr hDD₀)
  have hmul : |C| < (D : ℝ) * (2 * ε) := (div_lt_iff₀ (by positivity : (0 : ℝ) < 2 * ε)).mp hlt_D
  rw [div_lt_iff₀ (by positivity : (0 : ℝ) < 2 * (D : ℝ))]
  linarith

/-- **Explicit `ε`-`n₀` Large-Electorate Convergence Corollary (`n → ∞`)**:
For fixed `D ≥ 1` and `α₀ > 0`, as district electorate size `n → ∞`, the `n`-voter
Dirichlet–multinomial squared-deviation moment `finiteElectorateRandomSqDev pk α₀ D n` converges
to Proposition 1's continuous-share Dirichlet moment `α_k(α₀ - α_k) / (D α₀ (α₀ + 1))`. -/
theorem finiteElectorate_large_n_convergence (pk α₀ : ℝ) {D : Nat}
    (hD : 0 < D) (hα₀ : 0 < α₀) :
    ∀ ε : ℝ, 0 < ε → ∃ n₀ : Nat, 0 < n₀ ∧ ∀ n : Nat, n₀ ≤ n →
      |(α₀ * pk) * (α₀ - α₀ * pk) / ((D : ℝ) * α₀ * (α₀ + 1)) -
        finiteElectorateRandomSqDev pk α₀ D n| < ε := by
  intro ε hε
  let M : ℝ := |pk * (1 - pk) * α₀ / ((D : ℝ) * (α₀ + 1))|
  let n₀ : Nat := Int.toNat ⌊M / ε⌋ + 1
  refine ⟨n₀, Nat.succ_pos _, ?_⟩
  intro n hnn₀
  have hn_pos : 0 < n := lt_of_lt_of_le (Nat.succ_pos _) hnn₀
  have hn_real_pos : (0 : ℝ) < (n : ℝ) := Nat.cast_pos.mpr hn_pos
  have hbridge := (finiteElectorate_dirichlet_multinomial_bridge pk α₀ hD hn_pos hα₀).2
  have hrew : pk * (1 - pk) * α₀ / ((D : ℝ) * (n : ℝ) * (α₀ + 1)) =
      (pk * (1 - pk) * α₀ / ((D : ℝ) * (α₀ + 1))) / (n : ℝ) := by
    rw [div_div]
    congr 1
    ring
  rw [hbridge, hrew, abs_div, abs_of_pos hn_real_pos]
  change M / (n : ℝ) < ε
  have hq_nn : 0 ≤ M / ε := div_nonneg (abs_nonneg _) (le_of_lt hε)
  have hfl_nn : 0 ≤ ⌊M / ε⌋ := Int.floor_nonneg.mpr hq_nn
  have hcast : ((Int.toNat ⌊M / ε⌋ : Nat) : ℝ) = (⌊M / ε⌋ : ℝ) := by
    exact_mod_cast Int.toNat_of_nonneg hfl_nn
  have hlt_n₀ : M / ε < (n₀ : ℝ) := by
    dsimp [n₀]
    push_cast
    rw [hcast]
    exact Int.lt_floor_add_one _
  have hlt_n : M / ε < (n : ℝ) := lt_of_lt_of_le hlt_n₀ (Nat.cast_le.mpr hnn₀)
  have hmul : M < (n : ℝ) * ε := (div_lt_iff₀ hε).mp hlt_n
  rw [div_lt_iff₀ hn_real_pos]
  linarith

/-- Repaired subtraction-free i.i.d. convex-combination form of `ExpectedDistrictRepresentation`
under `selectionRule = "affinity"` (`DistrictRep.R:153-224`):
`E[∑_k (P_k - G_k)^2] = (1 / D) * singleDistLoss + (1 - 1 / D) * ∑_k (p_k - π_k)^2`,
where `w = 1 / D ∈ (0, 1]` avoids both `α₀^2` subnormal/zero underflow, `2 * (D - 1)` large-`D`
overflow, and `A_term - B_term + C_term` catastrophic subtraction cancellation. -/
noncomputable def expectedDistrictAffinityRepaired {K : Nat}
    (p π : Fin K → ℝ) (singleDistLoss : ℝ) (D : Nat) : ℝ :=
  let w : ℝ := 1 / (D : ℝ)
  affineRep (-1 / 2) 1 (w * singleDistLoss + (1 - w) * (∑ k : Fin K, (p k - π k) ^ 2))

/-- **Soundness of the Repaired Subtraction-Free Proposition 3 Affinity Decomposition
(`DistrictRep.R:153-224`)**:
1. **Exact algebraic equivalence to Proposition 3**: When `singleDistLoss` equals the exact
   single-district expected squared deviation `∑_k (p_k^2 + p_k(1 - p_k)/(α₀ + 1) - 2 μ_k + π_k)`,
   `expectedDistrictAffinityRepaired` equals `expectedDistrictAffinityCancelled p α₀ π μ D` for
   all `D ≥ 1` and `α₀ + 1 ≠ 0` (and equals `expectedDistrictAffinityFinite p α₀ π μ D` whenever
   `α₀ ≠ 0`).
2. **Binary (`K = 2`) pointwise single-district squared-loss reduction**: For any single-district
   draw `(u, 1 - u)` against winner `(0, 1)` (when `u ≤ 1/2`) or `(1, 0)` (when `u > 1/2`),
   `(u - 0)^2 + ((1 - u) - 1)^2 = 2 * u^2` and `(u - 1)^2 + ((1 - u) - 0)^2 = 2 * (1 - u)^2`,
   justifying the subtraction-free Beta-moment formula
   `2 * ∑_k p_k * (p_k + (1 - p_k)/(α₀ + 1)) * pbeta(1/2, α_k + 2, α_{-k}) ≥ 0`.
3. **Unconditional `[0, 1]` upper-bound & range guarantee**: For every `D ≥ 1` and every
   nonnegative single-district squared loss `0 ≤ singleDistLoss` (both the `K = 2` shifted-Beta
   sum and the `K > 2` simulated `mean(rowSums(Z^2))`), `expectedDistrictAffinityRepaired p π
   singleDistLoss D ≤ 1` unconditionally (never overshooting `1`), and if `singleDistLoss ≤ 2`
   with `p, π ∈ Δ_K`, it lies strictly within `[0, 1]`. -/
theorem districtAffinity_repaired_nonneg_decomposition_soundness {K D : Nat}
    (p π μ : Fin K → ℝ) (α₀ singleDistLoss u : ℝ) (hD : 0 < D) :
    (α₀ + 1 ≠ 0 →
      expectedDistrictAffinityRepaired p π
        (∑ k : Fin K, ((p k) ^ 2 + p k * (1 - p k) / (α₀ + 1) - 2 * μ k + π k)) D =
        expectedDistrictAffinityCancelled p α₀ π μ D) ∧
    ((u - 0) ^ 2 + ((1 - u) - 1) ^ 2 = 2 * u ^ 2 ∧
      (u - 1) ^ 2 + ((1 - u) - 0) ^ 2 = 2 * (1 - u) ^ 2) ∧
    (0 ≤ singleDistLoss →
      expectedDistrictAffinityRepaired p π singleDistLoss D ≤ 1) ∧
    (IsSimplex p → IsSimplex π → 0 ≤ singleDistLoss → singleDistLoss ≤ 2 →
      0 ≤ expectedDistrictAffinityRepaired p π singleDistLoss D ∧
      expectedDistrictAffinityRepaired p π singleDistLoss D ≤ 1) := by
  have hD_pos : (0 : ℝ) < (D : ℝ) := Nat.cast_pos.mpr hD
  have hD_ne : (D : ℝ) ≠ 0 := ne_of_gt hD_pos
  have hw_pos : (0 : ℝ) < 1 / (D : ℝ) := one_div_pos.mpr hD_pos
  have hw_le1 : (1 / (D : ℝ)) ≤ 1 := by
    have h1leD : (1 : ℝ) ≤ (D : ℝ) := by exact_mod_cast Nat.succ_le_of_lt hD
    exact div_le_one_of_le₀ h1leD (le_of_lt hD_pos)
  have h1mw_nn : 0 ≤ 1 - 1 / (D : ℝ) := by linarith
  have hcross_nn : 0 ≤ ∑ k : Fin K, (p k - π k) ^ 2 :=
    Finset.sum_nonneg (fun k _ => sq_nonneg _)
  refine ⟨?_, ⟨by ring, by ring⟩, ?_, ?_⟩
  · intro hα1
    dsimp only [expectedDistrictAffinityRepaired, expectedDistrictAffinityCancelled, affineRep]
    have hsum :
        (1 / (D : ℝ)) *
          (∑ k : Fin K, ((p k) ^ 2 + p k * (1 - p k) / (α₀ + 1) - 2 * μ k + π k)) +
        (1 - 1 / (D : ℝ)) * (∑ k : Fin K, (p k - π k) ^ 2) =
        ∑ k : Fin K,
          (((p k) ^ 2 + p k * (1 - p k) / ((α₀ + 1) * (D : ℝ))) -
            (2 * μ k / (D : ℝ) + 2 * ((D : ℝ) - 1) * p k * π k / (D : ℝ)) +
            (π k / (D : ℝ) + ((D : ℝ) - 1) * (π k) ^ 2 / (D : ℝ))) := by
      rw [Finset.mul_sum, Finset.mul_sum, ← Finset.sum_add_distrib]
      refine Finset.sum_congr rfl ?_
      intro k _
      field_simp [hD_ne, hα1]
      ring
    rw [hsum]
  · intro hloss_nn
    dsimp only [expectedDistrictAffinityRepaired, affineRep]
    have htot_nn : 0 ≤ (1 / (D : ℝ)) * singleDistLoss +
        (1 - 1 / (D : ℝ)) * (∑ k : Fin K, (p k - π k) ^ 2) :=
      add_nonneg (mul_nonneg (le_of_lt hw_pos) hloss_nn) (mul_nonneg h1mw_nn hcross_nn)
    linarith
  · intro hp hπ hloss_nn hloss_le2
    have hcross_le2 : (∑ k : Fin K, (p k - π k) ^ 2) ≤ 2 := by
      have hsq_ge_rose := (roseRep_sqRep_comparison hp hπ).1
      have hrose_lo := (roseRep_bounds hp hπ).1
      unfold sqRep affineRep l2Dev at hsq_ge_rose
      linarith
    have htot_nn : 0 ≤ (1 / (D : ℝ)) * singleDistLoss +
        (1 - 1 / (D : ℝ)) * (∑ k : Fin K, (p k - π k) ^ 2) :=
      add_nonneg (mul_nonneg (le_of_lt hw_pos) hloss_nn) (mul_nonneg h1mw_nn hcross_nn)
    have htot_le2 : (1 / (D : ℝ)) * singleDistLoss +
        (1 - 1 / (D : ℝ)) * (∑ k : Fin K, (p k - π k) ^ 2) ≤ 2 := by
      have h1 : (1 / (D : ℝ)) * singleDistLoss ≤ (1 / (D : ℝ)) * 2 :=
        mul_le_mul_of_nonneg_left hloss_le2 (le_of_lt hw_pos)
      have h2 : (1 - 1 / (D : ℝ)) * (∑ k : Fin K, (p k - π k) ^ 2) ≤ (1 - 1 / (D : ℝ)) * 2 :=
        mul_le_mul_of_nonneg_left hcross_le2 h1mw_nn
      linarith
    dsimp only [expectedDistrictAffinityRepaired, affineRep]
    constructor <;> linarith

end DescRepVerify.DistrictAndGroupAggregation
