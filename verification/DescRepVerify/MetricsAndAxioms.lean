module

public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Tactic

/-!
# Target 1: Representation Metrics, Simplex Axioms, Extremizers, and Input-Validation Boundaries

Formal verification of the descriptive representation indices and helper routines implemented in
`DescriptiveRepresentationCalculator/R/ObservedRep.R` and `HelperFxns.R`, grounded in
Gerring, Jerzak, and Öncel (2024, *APSR*) and Gerring, Hicken, Jerzak, Moser, and Öncel
(`inst.tex`, Section 3.5 and Appendix XII):

- Probability-simplex characterization (`IsSimplex`), coordinate bounds `[0, 1]`, and vertex shares,
- Affine representation index `a * dev + b`, Rose / Loosemore–Hanby `L1` index
  (`1 - (1/2) ∑ |p_k - o_k|`), and squared-deviation `L2` index (`1 - (1/2) ∑ (p_k - o_k)^2`),
- Exact `[0, 1]` bounds on `Δ_K`, proportionality characterization `R = 1 ↔ p = o`, argument
  symmetry, and group-relabeling (`Equiv.Perm (Fin K)`) invariance,
- Minimum seat-shift (total-variation) identity `1 - R = ∑ max(p_k - o_k, 0) = ∑ max(o_k - p_k, 0)`,
- Exact corner evaluation `roseRep p (vertexShare i) = p_i` and global minimum attainment
  `p_{i_min} ≤ roseRep p o` over all `o ∈ Δ_K` (attaining `0` at disjoint corner support `p_i = 0`),
- `1/2`-Lipschitz continuity in both population and body share vectors,
- Comparison inequalities linking `L1` and `L2` indices (`roseRep p o ≤ sqRep p o` on `Δ_K`, exact
  binary `K = 2` quadratic relation `sqRep = 1 - (1 - roseRep)^2`, and Cauchy–Schwarz lower bound
  `(l1Dev p o)^2 ≤ K * l2Dev p o`),
- Sharp negative-control counterexamples when `BodyShares` violates simplex normalization or when
  `deriveBodyShares` encounters unmatched body members / unnamed `PopShares`.
-/

@[expose] public section
namespace DescRepVerify.MetricsAndAxioms

/-- A vector `v : Fin K → ℝ` lies on the `K`-group probability simplex `Δ_K` when all shares are
nonnegative and sum to `1` (exact mathematical specification of `validatePopShares`). -/
def IsSimplex {K : Nat} (v : Fin K → ℝ) : Prop :=
  (∀ k : Fin K, 0 ≤ v k) ∧ (∑ k : Fin K, v k) = 1

/-- Pure single-group corner composition `e_i ∈ Δ_K` placing `100%` share on group `i`. -/
def vertexShare {K : Nat} (i : Fin K) : Fin K → ℝ :=
  fun k => if k = i then 1 else 0

/-- `L1` total absolute share deviation `∑_{k=1}^K |p_k - o_k|` (`shareDeviations(..., "L1")`). -/
def l1Dev {K : Nat} (p o : Fin K → ℝ) : ℝ :=
  ∑ k : Fin K, |p k - o k|

/-- `L2` sum of squared share deviations `∑_{k=1}^K (p_k - o_k)^2` (`shareDeviations(..., "L2")`). -/
def l2Dev {K : Nat} (p o : Fin K → ℝ) : ℝ :=
  ∑ k : Fin K, (p k - o k) ^ 2

/-- General affine representation summary `a * dev + b` (`ObservedRep.R:75`). -/
def affineRep (a b dev : ℝ) : ℝ :=
  a * dev + b

/-- Rose Index of Proportionality (`ObservedRepresentation` with `a = -1/2, b = 1, metric = "L1"`):
`1 - (1/2) * ∑_{k=1}^K |p_k - o_k|`. -/
noncomputable def roseRep {K : Nat} (p o : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (l1Dev p o)

/-- Squared-deviation representation index (`ObservedRepresentation` with `a = -1/2, b = 1,
metric = "L2"`, denoted `\tilde{R}` in `inst.tex`): `1 - (1/2) * ∑_{k=1}^K (p_k - o_k)^2`. -/
noncomputable def sqRep {K : Nat} (p o : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (l2Dev p o)

/-- Every vertex share vector `vertexShare i` belongs to the probability simplex `Δ_K`. -/
theorem vertexShare_isSimplex {K : Nat} (i : Fin K) :
    IsSimplex (vertexShare i) := by
  constructor
  · intro k
    unfold vertexShare
    split_ifs <;> norm_num
  · simp [vertexShare]

/-- Non-vacuity characterization: `Δ_K` is nonempty if and only if `0 < K`. -/
theorem simplex_nonempty_iff (K : Nat) :
    (∃ v : Fin K → ℝ, IsSimplex v) ↔ 0 < K := by
  constructor
  · rintro ⟨v, _, hsum⟩
    by_contra hK
    have hK0 : K = 0 := Nat.eq_zero_of_not_pos hK
    subst hK0
    simp at hsum
  · intro hK
    exact ⟨vertexShare ⟨0, hK⟩, vertexShare_isSimplex ⟨0, hK⟩⟩

/-- Every coordinate of a simplex vector lies in `[0, 1]`. -/
theorem simplex_entry_bounds {K : Nat} {v : Fin K → ℝ} (hv : IsSimplex v) (k : Fin K) :
    0 ≤ v k ∧ v k ≤ 1 := by
  refine ⟨hv.1 k, ?_⟩
  have hle : v k ≤ ∑ j : Fin K, v j :=
    Finset.single_le_sum (fun j _ => hv.1 j) (Finset.mem_univ k)
  linarith [hv.2]

/-- On the simplex `Δ_K`, total `L1` share deviation lies in `[0, 2]`. -/
theorem l1Dev_bounds_on_simplex {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    0 ≤ l1Dev p o ∧ l1Dev p o ≤ 2 := by
  unfold l1Dev
  constructor
  · exact Finset.sum_nonneg (fun k _ => abs_nonneg (p k - o k))
  · have hterm : ∀ k ∈ (Finset.univ : Finset (Fin K)), |p k - o k| ≤ p k + o k := by
      intro k _
      have hpk := hp.1 k
      have hok := ho.1 k
      rw [abs_le]
      constructor <;> linarith
    have hsum := Finset.sum_le_sum hterm
    rw [Finset.sum_add_distrib, hp.2, ho.2] at hsum
    linarith

/-- Exact `[0, 1]` range theorem for the Rose Index of Proportionality on `Δ_K`. -/
theorem roseRep_bounds {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    0 ≤ roseRep p o ∧ roseRep p o ≤ 1 := by
  rcases l1Dev_bounds_on_simplex hp ho with ⟨hlo, hhi⟩
  unfold roseRep affineRep
  constructor <;> linarith

/-- Proportionality characterization for `roseRep`: `roseRep p o = 1` iff `p = o`. -/
theorem roseRep_eq_one_iff {K : Nat} (p o : Fin K → ℝ) :
    roseRep p o = 1 ↔ p = o := by
  unfold roseRep affineRep l1Dev
  have hlin : (-1 / 2 : ℝ) * (∑ k : Fin K, |p k - o k|) + 1 = 1 ↔
      (∑ k : Fin K, |p k - o k|) = 0 := by
    constructor <;> intro h <;> linarith
  rw [hlin, Finset.sum_eq_zero_iff_of_nonneg (fun k _ => abs_nonneg (p k - o k))]
  constructor
  · intro h
    funext k
    have hk := abs_eq_zero.mp (h k (Finset.mem_univ k))
    linarith
  · rintro rfl k _
    simp

/-- Proportionality characterization for `sqRep`: `sqRep p o = 1` iff `p = o`. -/
theorem sqRep_eq_one_iff {K : Nat} (p o : Fin K → ℝ) :
    sqRep p o = 1 ↔ p = o := by
  unfold sqRep affineRep l2Dev
  have hlin : (-1 / 2 : ℝ) * (∑ k : Fin K, (p k - o k) ^ 2) + 1 = 1 ↔
      (∑ k : Fin K, (p k - o k) ^ 2) = 0 := by
    constructor <;> intro h <;> linarith
  rw [hlin, Finset.sum_eq_zero_iff_of_nonneg (fun k _ => sq_nonneg (p k - o k))]
  constructor
  · intro h
    funext k
    have hk := sq_eq_zero_iff.mp (h k (Finset.mem_univ k))
    linarith
  · rintro rfl k _
    simp

/-- Symmetry and group-relabeling (`Equiv.Perm (Fin K)`) invariance of `roseRep` and `sqRep`. -/
theorem rep_symm_and_perm_invariant {K : Nat} (p o : Fin K → ℝ) (σ : Equiv.Perm (Fin K)) :
    roseRep p o = roseRep o p ∧
    sqRep p o = sqRep o p ∧
    roseRep (p ∘ σ) (o ∘ σ) = roseRep p o ∧
    sqRep (p ∘ σ) (o ∘ σ) = sqRep p o := by
  refine ⟨?_, ?_, ?_, ?_⟩
  · unfold roseRep affineRep l1Dev
    congr 2
    refine Finset.sum_congr rfl ?_
    intro k _
    exact abs_sub_comm (p k) (o k)
  · unfold sqRep affineRep l2Dev
    congr 2
    refine Finset.sum_congr rfl ?_
    intro k _
    ring
  · unfold roseRep affineRep l1Dev
    congr 2
    exact Equiv.sum_comp σ (fun k => |p k - o k|)
  · unfold sqRep affineRep l2Dev
    congr 2
    exact Equiv.sum_comp σ (fun k => (p k - o k) ^ 2)

/-- Minimum seat-shift (total-variation) identity (`inst.tex` Appendix XII, Eq. `eq:Rose`):
on `Δ_K`, `1 - roseRep p o` equals both the total under-representation shortfall
`∑ max(p_k - o_k, 0)` and the total over-representation surplus `∑ max(o_k - p_k, 0)`. -/
theorem roseRep_seat_shift_identity {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    1 - roseRep p o = (∑ k : Fin K, max (p k - o k) 0) ∧
    1 - roseRep p o = (∑ k : Fin K, max (o k - p k) 0) := by
  have hzero : (∑ k : Fin K, (p k - o k)) = 0 := by
    rw [Finset.sum_sub_distrib, hp.2, ho.2, sub_self]
  have hpos_pw : ∀ x : ℝ, |x| + x = 2 * max x 0 := by
    intro x
    rcases le_or_gt 0 x with hx | hx
    · rw [abs_of_nonneg hx, max_eq_left hx]; ring
    · rw [abs_of_neg hx, max_eq_right (le_of_lt hx)]; ring
  have hneg_pw : ∀ x : ℝ, |x| - x = 2 * max (-x) 0 := by
    intro x
    have h := hpos_pw (-x)
    rw [abs_neg] at h
    linarith
  constructor
  · have hsum : (∑ k : Fin K, (|p k - o k| + (p k - o k))) =
        2 * (∑ k : Fin K, max (p k - o k) 0) := by
      rw [Finset.mul_sum]
      refine Finset.sum_congr rfl ?_
      intro k _
      exact hpos_pw (p k - o k)
    rw [Finset.sum_add_distrib, hzero, add_zero] at hsum
    unfold roseRep affineRep l1Dev
    linarith
  · have hsum : (∑ k : Fin K, (|p k - o k| - (p k - o k))) =
        2 * (∑ k : Fin K, max (o k - p k) 0) := by
      rw [Finset.mul_sum]
      refine Finset.sum_congr rfl ?_
      intro k _
      simpa [neg_sub] using hneg_pw (p k - o k)
    rw [Finset.sum_sub_distrib, hzero, sub_zero] at hsum
    unfold roseRep affineRep l1Dev
    linarith

/-- Corner evaluation and sharp minimum over `o ∈ Δ_K`:
1. Evaluating `roseRep` against a pure single-group body `vertexShare i` yields `p i`
   (and `0` whenever `p i = 0`, i.e. disjoint corner support).
2. If `p i_min` is a minimum population share (`∀ k, p i_min ≤ p k`), then for *every* body
   composition `o ∈ Δ_K`, `p i_min ≤ roseRep p o`, with exact equality at `o = vertexShare i_min`. -/
theorem roseRep_corner_attainment_and_min {K : Nat} {p : Fin K → ℝ} (hp : IsSimplex p) :
    (∀ i : Fin K, roseRep p (vertexShare i) = p i) ∧
    (∀ (iMin : Fin K) (o : Fin K → ℝ),
      (∀ k : Fin K, p iMin ≤ p k) → IsSimplex o → p iMin ≤ roseRep p o) := by
  constructor
  · intro i
    have hshift := (roseRep_seat_shift_identity hp (vertexShare_isSimplex i)).2
    have hpi := simplex_entry_bounds hp i
    have hsum : (∑ k : Fin K, max (vertexShare i k - p k) 0) = 1 - p i := by
      have hcongr : ∀ k ∈ (Finset.univ : Finset (Fin K)),
          max (vertexShare i k - p k) 0 = if k = i then 1 - p i else 0 := by
        intro k _
        unfold vertexShare
        split_ifs with hki
        · subst hki
          exact max_eq_left (by linarith)
        · have hpk := hp.1 k
          exact max_eq_right (by linarith)
      rw [Finset.sum_congr rfl hcongr]
      simp
    linarith
  · intro iMin o hmin ho
    have hshift := (roseRep_seat_shift_identity hp ho).2
    let S : Finset (Fin K) := Finset.univ.filter (fun k => p k < o k)
    have hS_eq : (∑ k : Fin K, max (o k - p k) 0) = ∑ k ∈ S, (o k - p k) := by
      rw [← Finset.sum_filter_add_sum_filter_not Finset.univ (fun k => p k < o k)]
      have h1 : (∑ k ∈ S, max (o k - p k) 0) = ∑ k ∈ S, (o k - p k) := by
        refine Finset.sum_congr rfl ?_
        intro k hk
        have hlt : p k < o k := (Finset.mem_filter.mp hk).2
        exact max_eq_left (by linarith)
      have h2 : (∑ k ∈ Finset.univ.filter (fun k => ¬ p k < o k), max (o k - p k) 0) = 0 := by
        refine Finset.sum_eq_zero ?_
        intro k hk
        have hle : o k ≤ p k := not_lt.mp (Finset.mem_filter.mp hk).2
        exact max_eq_right (by linarith)
      rw [h1, h2, add_zero]
    by_cases hS : S.Nonempty
    · rcases hS with ⟨k₀, hk₀⟩
      have ho_sub : (∑ k ∈ S, o k) ≤ 1 := by
        have hle : (∑ k ∈ S, o k) ≤ ∑ k : Fin K, o k :=
          Finset.sum_le_univ_sum_of_nonneg ho.1
        linarith [ho.2]
      have hp_sub : p iMin ≤ ∑ k ∈ S, p k := by
        have h1 : p k₀ ≤ ∑ k ∈ S, p k :=
          Finset.single_le_sum (fun j _ => hp.1 j) hk₀
        exact le_trans (hmin k₀) h1
      have hdiff : (∑ k ∈ S, (o k - p k)) ≤ 1 - p iMin := by
        rw [Finset.sum_sub_distrib]
        linarith
      linarith
    · rw [Finset.not_nonempty_iff_eq_empty] at hS
      rw [hS, Finset.sum_empty] at hS_eq
      have hpi := (simplex_entry_bounds hp iMin).2
      linarith

/-- `1/2`-Lipschitz continuity of `roseRep` with respect to `L1` perturbations of `(p, o)`. -/
theorem roseRep_lipschitz {K : Nat} (p₁ p₂ o₁ o₂ : Fin K → ℝ) :
    |roseRep p₁ o₁ - roseRep p₂ o₂| ≤ (1 / 2 : ℝ) * (l1Dev p₁ p₂ + l1Dev o₁ o₂) := by
  unfold roseRep affineRep l1Dev
  have hrew : ((-1 / 2 : ℝ) * (∑ k : Fin K, |p₁ k - o₁ k|) + 1) -
      ((-1 / 2 : ℝ) * (∑ k : Fin K, |p₂ k - o₂ k|) + 1) =
      (-1 / 2 : ℝ) * ∑ k : Fin K, (|p₁ k - o₁ k| - |p₂ k - o₂ k|) := by
    rw [Finset.sum_sub_distrib]
    ring
  rw [hrew, abs_mul]
  have habs_half : |(-1 / 2 : ℝ)| = 1 / 2 := by norm_num
  rw [habs_half]
  have hsum_abs : |∑ k : Fin K, (|p₁ k - o₁ k| - |p₂ k - o₂ k|)| ≤
      (∑ k : Fin K, |p₁ k - p₂ k|) + (∑ k : Fin K, |o₁ k - o₂ k|) := by
    calc
      |∑ k : Fin K, (|p₁ k - o₁ k| - |p₂ k - o₂ k|)|
          ≤ ∑ k : Fin K, |(|p₁ k - o₁ k| - |p₂ k - o₂ k|)| :=
            Finset.abs_sum_le_sum_abs _ _
      _ ≤ ∑ k : Fin K, (|p₁ k - p₂ k| + |o₁ k - o₂ k|) := by
            refine Finset.sum_le_sum ?_
            intro k _
            have h1 := abs_sub_abs_le_abs_sub (p₁ k - o₁ k) (p₂ k - o₂ k)
            have h1' := abs_sub_abs_le_abs_sub (p₂ k - o₂ k) (p₁ k - o₁ k)
            rw [abs_sub_comm (p₂ k - o₂ k) (p₁ k - o₁ k)] at h1'
            have habs1 : |(|p₁ k - o₁ k| - |p₂ k - o₂ k|)| ≤
                |(p₁ k - o₁ k) - (p₂ k - o₂ k)| := abs_le.mpr ⟨by linarith, h1⟩
            have h2 : |(p₁ k - o₁ k) - (p₂ k - o₂ k)| =
                |(p₁ k - p₂ k) + (o₂ k - o₁ k)| := by ring_nf
            have h3 := abs_add_le (p₁ k - p₂ k) (o₂ k - o₁ k)
            rw [abs_sub_comm (o₂ k) (o₁ k)] at h3
            linarith
      _ = (∑ k : Fin K, |p₁ k - p₂ k|) + (∑ k : Fin K, |o₁ k - o₂ k|) :=
            Finset.sum_add_distrib
  linarith

/-- Comparison inequalities linking `roseRep` (`L1`) and `sqRep` (`L2`) (`ObservedRep.R:29-31`
and `inst.tex` Section 3.5):
1. On `Δ_K`, `roseRep p o ≤ sqRep p o` (the `L2` index always upper-bounds the Rose `L1` index),
   and `sqRep p o ≤ 1`.
2. Cauchy–Schwarz lower bound: `(l1Dev p o)^2 ≤ K * l2Dev p o` for every `K : Nat`.
(See `binary_sqRep_eq_quadratic_roseRep` below for the exact `K = 2` quadratic identity.) -/
theorem roseRep_sqRep_comparison {K : Nat} {p o : Fin K → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    roseRep p o ≤ sqRep p o ∧
    sqRep p o ≤ 1 ∧
    (l1Dev p o) ^ 2 ≤ (K : ℝ) * l2Dev p o := by
  have hle_dev : l2Dev p o ≤ l1Dev p o := by
    unfold l2Dev l1Dev
    refine Finset.sum_le_sum ?_
    intro k _
    have hpk := simplex_entry_bounds hp k
    have hok := simplex_entry_bounds ho k
    have habs_le : |p k - o k| ≤ 1 := by
      rw [abs_le]
      constructor <;> linarith
    have habs_nn : 0 ≤ |p k - o k| := abs_nonneg _
    have hsq : (p k - o k) ^ 2 = |p k - o k| * |p k - o k| := by
      rw [← sq_abs]; ring
    rw [hsq]
    nlinarith
  have hl2_nn : 0 ≤ l2Dev p o :=
    Finset.sum_nonneg (fun k _ => sq_nonneg (p k - o k))
  have hcs : (l1Dev p o) ^ 2 ≤ (K : ℝ) * l2Dev p o := by
    unfold l1Dev l2Dev
    have hLagrange : 0 ≤ ∑ j : Fin K, ∑ k : Fin K, (|p j - o j| - |p k - o k|) ^ 2 :=
      Finset.sum_nonneg (fun j _ => Finset.sum_nonneg (fun k _ => sq_nonneg _))
    have hexp : (∑ j : Fin K, ∑ k : Fin K, (|p j - o j| - |p k - o k|) ^ 2) =
        2 * (K : ℝ) * (∑ k : Fin K, (p k - o k) ^ 2) -
        2 * (∑ k : Fin K, |p k - o k|) ^ 2 := by
      have hinner : ∀ j : Fin K,
          (∑ k : Fin K, (|p j - o j| - |p k - o k|) ^ 2) =
          (K : ℝ) * (p j - o j) ^ 2 - 2 * |p j - o j| * (∑ k : Fin K, |p k - o k|) +
            (∑ k : Fin K, (p k - o k) ^ 2) := by
        intro j
        have hterm : ∀ k ∈ (Finset.univ : Finset (Fin K)),
            (|p j - o j| - |p k - o k|) ^ 2 =
            (p j - o j) ^ 2 - 2 * |p j - o j| * |p k - o k| + (p k - o k) ^ 2 := by
          intro k _
          have h1 : |p j - o j| ^ 2 = (p j - o j) ^ 2 := sq_abs _
          have h2 : |p k - o k| ^ 2 = (p k - o k) ^ 2 := sq_abs _
          linarith [sq_sub_sq |p j - o j| |p k - o k|,
            show (|p j - o j| - |p k - o k|) ^ 2 =
              |p j - o j| ^ 2 - 2 * |p j - o j| * |p k - o k| + |p k - o k| ^ 2 by ring]
        rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, Finset.sum_sub_distrib]
        simp [Finset.mul_sum]
      simp_rw [hinner]
      rw [Finset.sum_add_distrib, Finset.sum_sub_distrib]
      simp [← Finset.mul_sum, ← Finset.sum_mul]
      ring
    linarith
  unfold roseRep sqRep affineRep
  refine ⟨by linarith, by linarith, hcs⟩

/-- Exact binary (`K = 2`) functional relation between `sqRep` and `roseRep` (`inst.tex` Sec. 3.5):
on `Δ_2`, `sqRep p o = 1 - (1 - roseRep p o)^2`. -/
theorem binary_sqRep_eq_quadratic_roseRep {p o : Fin 2 → ℝ}
    (hp : IsSimplex p) (ho : IsSimplex o) :
    sqRep p o = 1 - (1 - roseRep p o) ^ 2 := by
  have hp_sum : p 0 + p 1 = 1 := by simpa [Fin.sum_univ_two] using hp.2
  have ho_sum : o 0 + o 1 = 1 := by simpa [Fin.sum_univ_two] using ho.2
  have hdiff : p 1 - o 1 = -(p 0 - o 0) := by linarith
  unfold sqRep roseRep affineRep l2Dev l1Dev
  rw [Fin.sum_univ_two, Fin.sum_univ_two, hdiff, abs_neg]
  have hsq : |p 0 - o 0| ^ 2 = (p 0 - o 0) ^ 2 := sq_abs _
  nlinarith

/-- Non-vacuity witness instantiating `MetricsAndAxioms` on the package test benchmark
(`test-calculations.R`: `PopShares = (4/5, 1/5)`, `BodyShares = (8/9, 1/9)`). -/
theorem metrics_benchmark_witness :
    let p : Fin 2 → ℝ := ![4 / 5, 1 / 5]
    let o : Fin 2 → ℝ := ![8 / 9, 1 / 9]
    IsSimplex p ∧ IsSimplex o ∧
    roseRep p o = 41 / 45 ∧
    sqRep p o = 2009 / 2025 ∧
    roseRep p o < sqRep p o := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]; norm_num
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]; norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]
    norm_num
  · unfold sqRep affineRep l2Dev
    simp [Fin.sum_univ_two]
    norm_num
  · unfold roseRep sqRep affineRep l1Dev l2Dev
    simp [Fin.sum_univ_two]
    norm_num

/-- **Negative-control counterexample 1** (`ObservedRep.R` unvalidated `BodyShares`):
`ObservedRepresentation` validates `IsSimplex p` (`validatePopShares`), but does NOT validate
`IsSimplex o` when `BodyShares` is supplied directly. For `p = ![1, 0] ∈ Δ_2` and nonnegative
unnormalized `o = ![0, 3]` (`∑ o = 3 ≠ 1`), *both* the `[0, 1]` lower bound `0 ≤ roseRep p o`
and the ordering `roseRep p o ≤ sqRep p o` fail (`roseRep p o = -1 < 0` and
`sqRep p o = -4 < roseRep p o`). -/
theorem roseRep_out_of_bounds_without_body_simplex_counterexample :
    let p : Fin 2 → ℝ := ![1, 0]
    let o : Fin 2 → ℝ := ![0, 3]
    IsSimplex p ∧ (∀ k : Fin 2, 0 ≤ o k) ∧
    roseRep p o = -1 ∧ roseRep p o < 0 ∧ sqRep p o < roseRep p o := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]
  · intro k; fin_cases k <;> norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]
    norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]
    norm_num
  · unfold sqRep roseRep affineRep l2Dev l1Dev
    simp [Fin.sum_univ_two]
    norm_num

/-- **Negative-control counterexample 2 & legacy regression guard**
(`HelperFxns.R:deriveBodyShares` + `ObservedRep.R`):
1. When `BodyMemberCharacteristics = c("A", "X")` against `PopShares = c("A" = 1/2, "B" = 1/2)`,
   `deriveBodyShares` normalizes by total body length `2` *before* dropping `"X"`, yielding
   sub-simplex `oDiluted = ![1/2, 0]` (`∑ oDiluted = 1/2 < 1`) with `roseRep p oDiluted = 3/4`,
   strictly inflating the score over matched-member renormalization `oRenorm = ![1, 0]`
   (`roseRep p oRenorm = 1/2`).
2. *(Fixed legacy defect regression guard)*: Prior to the `length(BodyShares) != length(PopShares)`
   and `deriveBodyShares` name-validation repair in `ObservedRep.R` / `HelperFxns.R`, supplying
   unnamed `PopShares = c(1/2, 1/2)` (`names(PopShares) == NULL`) evaluated `BodyShares[NULL]`
   (length `0`) and `affineRep (-1/2) 1 0 = 1`, falsely reporting perfect proportionality
   (`1 ≠ 1/2`). See `observedRepAligned_guard_soundness` below for soundness of the repaired guard. -/
theorem unmatched_dilution_and_unnamed_alignment_counterexample :
    let p : Fin 2 → ℝ := ![1 / 2, 1 / 2]
    let oDiluted : Fin 2 → ℝ := ![1 / 2, 0]
    let oRenorm : Fin 2 → ℝ := ![1, 0]
    IsSimplex p ∧ IsSimplex oRenorm ∧ ¬ IsSimplex oDiluted ∧
    roseRep p oRenorm = 1 / 2 ∧
    roseRep p oDiluted = 3 / 4 ∧
    roseRep p oRenorm < roseRep p oDiluted ∧
    affineRep (-1 / 2) 1 0 = 1 ∧
    affineRep (-1 / 2) 1 0 ≠ roseRep p oRenorm := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]; norm_num
  · refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]
  · intro h
    have hsum := h.2
    norm_num [Fin.sum_univ_two] at hsum
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]; norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]; norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]; norm_num
  · unfold affineRep; norm_num
  · unfold roseRep affineRep l1Dev
    simp [Fin.sum_univ_two]; norm_num

/-- Repaired alignment-guarded `ObservedRepresentation` (`ObservedRep.R:69-73` + `HelperFxns.R:35-72`):
returns `none` (`NA` with alignment warning) whenever `deriveBodyShares` rejects invalid/missing/
mismatched names (`namesValid = false`, returning `numeric(0)` of length `0 ≠ K_pop`) or when a
supplied `BodyShares` vector has length `K_body ≠ K_pop`; otherwise evaluates `roseRep` on the
aligned `K_pop`-group vectors. -/
noncomputable def observedRepAligned {K_pop K_body : Nat}
    (namesValid : Bool) (p : Fin K_pop → ℝ) (o : Fin K_body → ℝ) : Option ℝ :=
  if h : namesValid = true ∧ K_body = K_pop then
    some (roseRep p (fun k => o ( Fin.cast h.2.symm k )))
  else
    none

/-- **Soundness of the Repaired `ObservedRepresentation` Alignment Guard**:
1. Whenever name validation fails (`namesValid = false`, e.g. unnamed, partially named, `NA`-named,
   duplicate-named, or mismatched-key `PopShares` / `BodyShares`) or lengths mismatch
   (`K_body ≠ K_pop`, including `K_body = 0` from `numeric(0)`), `observedRepAligned` returns `none`
   (`NA`) instead of silently returning `1`.
2. Whenever `namesValid = true`, `K_body = K_pop = K`, and `p, o ∈ Δ_K`, `observedRepAligned`
   returns `some (roseRep p o)` satisfying `0 ≤ roseRep p o ≤ 1` and `roseRep p o = 1 ↔ p = o`. -/
theorem observedRepAligned_guard_soundness {K : Nat} (p o : Fin K → ℝ) :
    (∀ {K_body : Nat} (oBad : Fin K_body → ℝ),
      observedRepAligned false p oBad = none) ∧
    (∀ {K_body : Nat} (namesValid : Bool) (oBad : Fin K_body → ℝ),
      K_body ≠ K → observedRepAligned namesValid p oBad = none) ∧
    (IsSimplex p → IsSimplex o →
      observedRepAligned true p o = some (roseRep p o) ∧
      0 ≤ roseRep p o ∧ roseRep p o ≤ 1 ∧
      (roseRep p o = 1 ↔ p = o)) := by
  refine ⟨?_, ?_, ?_⟩
  · intro K_body oBad
    simp [observedRepAligned]
  · intro K_body namesValid oBad hne
    unfold observedRepAligned
    split_ifs with h
    · exact False.elim (hne h.2)
    · rfl
  · intro hp ho
    have heq : observedRepAligned true p o = some (roseRep p o) := by
      simp [observedRepAligned]
    rcases roseRep_bounds hp ho with ⟨hlo, hhi⟩
    exact ⟨heq, hlo, hhi, roseRep_eq_one_iff p o⟩

end DescRepVerify.MetricsAndAxioms
