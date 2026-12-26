module

public import DescRepVerify.MetricsAndAxioms
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Tactic

/-!
# Target 2: Expected Representation Under Multinomial Random Sampling (`ExpectedRep.R`)

Formal verification of `DescriptiveRepresentationCalculator/R/ExpectedRep.R` grounded in
Gerring, Jerzak, and Öncel (2024, *APSR*, "The Composition of Descriptive Representation") and
Gerring, Hicken, Jerzak, Moser, and Öncel (`inst.tex`):

- Exact Binomial marginal PMF `binomPMF N j p` for each group's seat count `X_k ~ Binomial(N, p_k)`
  under multinomial random body selection of size `N`,
- First-principles telescoping proofs (zero external probabilistic axioms) that:
  1. `binomMeanAbsDev N p = 2 (⌊Np⌋ + 1) C(N, ⌊Np⌋ + 1) p^(⌊Np⌋ + 1) (1 - p)^(N - ⌊Np⌋) / N`
     (the De Moivre–Frame–Diaconis–Zabell closed form implemented in `ExpectedRep.R` for `"L1"`),
  2. `binomMeanSqDev N p = p (1 - p) / N` (exact `"L2"` closed form in `ExpectedRep.R:65`),
  3. Log-space evaluation (`ExpectedRep.R:68-73`) equals the direct closed form on `p ∈ (0, 1)`,
- **Flagship substantive theorem (`expectedRose_strict_downward_bias`)**: For every finite body size
  `N ≥ 1` and every `p ∈ Δ_K` with at least one interior group `0 < p_k < 1`,
  `expectedRose N p < 1` and `expectedSq N p < 1` (proving finite-body downward bias under fair
  random selection), while `expectedRose N (vertexShare i) = 1`,
- Variance bound `binomMeanAbsDev N p ≤ √(p(1-p)/N)`, strict `N`-monotonicity of `expectedSq`,
  and `O(1/√N)` convergence `expectedRose N p → 1` as `N → ∞`,
- Exact small-body closed forms (`N = 1` Herfindahl identity `expectedRose 1 p = ∑ p_k^2`, and
  `N = 2` formulas),
- Sharp negative-control counterexample showing `validatePopShares` (`tol = 10⁻⁶`) admits vectors
  with `p_k > 1` where `1 - p_k < 0` exits the domain of `log(1 - PopShares)` in `ExpectedRep.R`.
-/

@[expose] public section
namespace DescRepVerify.ExpectedRepresentation

open DescRepVerify.MetricsAndAxioms

/-- Marginal Binomial(`N`, `p`) probability mass `C(N, j) p^j (1 - p)^(N - j)`. -/
def binomPMF (N j : Nat) (p : ℝ) : ℝ :=
  (Nat.choose N j : ℝ) * p ^ j * (1 - p) ^ (N - j)

/-- True expected absolute share deviation `E[|X / N - p|]` for `X ~ Binomial(N, p)`. -/
noncomputable def binomMeanAbsDev (N : Nat) (p : ℝ) : ℝ :=
  ∑ j ∈ Finset.range (N + 1), |(j : ℝ) / (N : ℝ) - p| * binomPMF N j p

/-- True expected squared share deviation `E[(X / N - p)^2]` for `X ~ Binomial(N, p)`. -/
noncomputable def binomMeanSqDev (N : Nat) (p : ℝ) : ℝ :=
  ∑ j ∈ Finset.range (N + 1), ((j : ℝ) / (N : ℝ) - p) ^ 2 * binomPMF N j p

/-- Nonnegative integer floor `⌊N * p⌋₊ = Int.toNat ⌊N * p⌋` used in `ExpectedRep.R`. -/
noncomputable def floorNat (N : Nat) (p : ℝ) : Nat :=
  Int.toNat ⌊(N : ℝ) * p⌋

/-- Direct closed-form Binomial share MAD in `ExpectedRep.R:78-82`:
`2 * (1 - p)^(N - m) * p^(m + 1) * (m + 1) * choose(N, m + 1) / N` with `m = ⌊N * p⌋₊`. -/
noncomputable def closedFormBinomMAD (N : Nat) (p : ℝ) : ℝ :=
  let m := floorNat N p
  2 * (1 - p) ^ (N - m) * p ^ (m + 1) * ((m + 1 : Nat) : ℝ) *
    (Nat.choose N (m + 1) : ℝ) / (N : ℝ)

/-- Log-space Binomial share MAD in `ExpectedRep.R:68-74`:
`exp(log 2 + (N - m) log(1 - p) + (m + 1) log p + log(m + 1) + log(choose(N, m + 1))) / N`. -/
noncomputable def logSpaceBinomMAD (N : Nat) (p : ℝ) : ℝ :=
  let m := floorNat N p
  Real.exp (Real.log 2 + ((N - m : Nat) : ℝ) * Real.log (1 - p) +
    ((m + 1 : Nat) : ℝ) * Real.log p + Real.log ((m + 1 : Nat) : ℝ) +
    Real.log (Nat.choose N (m + 1) : ℝ)) / (N : ℝ)

/-- Expected Rose Index (`metric = "L1"`, `a = -1/2, b = 1`) defined directly from the Binomial
marginal PMFs of multinomial sampling of size `N`. -/
noncomputable def expectedRose {K : Nat} (N : Nat) (p : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (∑ k : Fin K, binomMeanAbsDev N (p k))

/-- Closed-form Expected Rose Index computed by `ExpectedRepresentation(..., metric = "L1")`. -/
noncomputable def closedFormExpectedRose {K : Nat} (N : Nat) (p : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (∑ k : Fin K, closedFormBinomMAD N (p k))

/-- Expected squared-deviation index (`metric = "L2"`, `a = -1/2, b = 1`) defined directly from
the Binomial marginal PMFs of multinomial sampling of size `N`. -/
noncomputable def expectedSq {K : Nat} (N : Nat) (p : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 (∑ k : Fin K, binomMeanSqDev N (p k))

/-- Closed-form Expected squared-deviation index computed by `ExpectedRep.R:65`:
`1 - (1/2) * (∑ p_k * (1 - p_k)) / N`. -/
noncomputable def closedFormExpectedSq {K : Nat} (N : Nat) (p : Fin K → ℝ) : ℝ :=
  affineRep (-1 / 2) 1 ((∑ k : Fin K, p k * (1 - p k)) / (N : ℝ))

/-- Combinatorial absorption identity `(j + 1) * C(N, j + 1) = (N - j) * C(N, j)`. -/
theorem choose_mul_succ_eq (N j : Nat) :
    (j + 1) * Nat.choose N (j + 1) = (N - j) * Nat.choose N j := by
  induction N generalizing j with
  | zero => simp
  | succ n ih =>
    cases j with
    | zero => simp
    | succ k =>
      simp only [Nat.choose_succ_succ, Nat.succ_sub_succ_eq_sub]
      have h1 := ih k
      have h2 := ih (k + 1)
      by_cases hkn : k + 1 ≤ n
      · calc
          (k + 1 + 1) * (Nat.choose n (k + 1) + Nat.choose n (k + 1 + 1))
              = (k + 1) * Nat.choose n (k + 1) + Nat.choose n (k + 1) +
                  (k + 1 + 1) * Nat.choose n (k + 1 + 1) := by ring
          _ = (n - k) * Nat.choose n k + Nat.choose n (k + 1) +
                  (n - (k + 1)) * Nat.choose n (k + 1) := by rw [h1, h2]
          _ = (n - k) * Nat.choose n k +
                  (1 + (n - (k + 1))) * Nat.choose n (k + 1) := by ring
          _ = (n - k) * (Nat.choose n k + Nat.choose n (k + 1)) := by
                have hsub : 1 + (n - (k + 1)) = n - k := by omega
                rw [hsub]; ring
      · have hzero1 : Nat.choose n (k + 1) = 0 := Nat.choose_eq_zero_of_lt (by omega)
        have hzero2 : Nat.choose n (k + 1 + 1) = 0 := Nat.choose_eq_zero_of_lt (by omega)
        have hsub0 : n - k = 0 := by omega
        simp [hzero1, hzero2, hsub0]

/-- Nonnegativity and normalization (`∑_{j=0}^N binomPMF N j p = 1`) for `p ∈ [0, 1]`. -/
theorem binomPMF_nonneg_and_sum_eq_one (N : Nat) (p : ℝ) :
    ((0 ≤ p ∧ p ≤ 1) → ∀ j : Nat, 0 ≤ binomPMF N j p) ∧
    (∑ j ∈ Finset.range (N + 1), binomPMF N j p) = 1 := by
  constructor
  · rintro ⟨hp0, hp1⟩ j
    unfold binomPMF
    have h1 : 0 ≤ (Nat.choose N j : ℝ) := Nat.cast_nonneg _
    have h2 : 0 ≤ p ^ j := pow_nonneg hp0 _
    have h3 : 0 ≤ (1 - p) ^ (N - j) := pow_nonneg (by linarith) _
    positivity
  · have hpow := add_pow p (1 - p) N
    have hone : (p + (1 - p)) ^ N = 1 := by ring
    rw [hone] at hpow
    rw [hpow]
    refine Finset.sum_congr rfl ?_
    intro j _
    unfold binomPMF
    ring

/-- Telescoping primitive `T(j) = j * C(N, j) * p^j * (1 - p)^(N + 1 - j)` for Binomial first
moments and partial centered sums. -/
private def binomTeleT (N : Nat) (p : ℝ) (j : Nat) : ℝ :=
  (j : ℝ) * (Nat.choose N j : ℝ) * p ^ j * (1 - p) ^ (N + 1 - j)

private theorem binomTeleT_step (N j : Nat) (p : ℝ) (hj : j ≤ N) :
    binomTeleT N p (j + 1) - binomTeleT N p j =
      ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p := by
  unfold binomTeleT binomPMF
  have habs : ((j + 1 : Nat) : ℝ) * (Nat.choose N (j + 1) : ℝ) =
      ((N : ℝ) - (j : ℝ)) * (Nat.choose N j : ℝ) := by
    have hnat : (((j + 1) * Nat.choose N (j + 1) : Nat) : ℝ) =
        (((N - j) * Nat.choose N j : Nat) : ℝ) := by
      exact_mod_cast choose_mul_succ_eq N j
    simpa [Nat.cast_mul, Nat.cast_sub hj] using hnat
  have hexp1 : N + 1 - (j + 1) = N - j := by omega
  have hexp2 : N + 1 - j = (N - j) + 1 := by omega
  rw [habs, hexp1, hexp2, pow_succ p j, pow_succ (1 - p) (N - j)]
  ring

/-- Exact partial centered Binomial sum (De Moivre–Frame identity): for every `m ≤ N`,
`∑_{j=0}^m (N p - j) binomPMF N j p = (m + 1) C(N, m + 1) p^(m + 1) (1 - p)^(N - m)`. -/
theorem binom_partial_centered_sum (N m : Nat) (p : ℝ) (hm : m ≤ N) :
    (∑ j ∈ Finset.range (m + 1), ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p) =
      ((m + 1 : Nat) : ℝ) * (Nat.choose N (m + 1) : ℝ) * p ^ (m + 1) * (1 - p) ^ (N - m) := by
  have hcongr : ∀ j ∈ Finset.range (m + 1),
      ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p =
        binomTeleT N p (j + 1) - binomTeleT N p j := by
    intro j hj
    have hj_lt : j < m + 1 := Finset.mem_range.mp hj
    exact (binomTeleT_step N j p (by omega)).symm
  rw [Finset.sum_congr rfl hcongr, Finset.sum_range_sub (binomTeleT N p) (m + 1)]
  unfold binomTeleT
  have hexp : N + 1 - (m + 1) = N - m := by omega
  rw [hexp]
  simp

/-- Centered first moment of `Binomial(N, p)` vanishes (`E[N p - X] = 0`). -/
theorem binom_centered_first_moment_zero (N : Nat) (p : ℝ) :
    (∑ j ∈ Finset.range (N + 1), ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p) = 0 := by
  rw [binom_partial_centered_sum N N p le_rfl]
  simp

/-- Floor bounds for `floorNat N p = ⌊N * p⌋₊` when `p ∈ [0, 1]`. -/
theorem floorNat_bounds (N : Nat) {p : ℝ} (hp0 : 0 ≤ p) (hp1 : p ≤ 1) :
    floorNat N p ≤ N ∧
    (floorNat N p : ℝ) ≤ (N : ℝ) * p ∧
    (N : ℝ) * p < (floorNat N p : ℝ) + 1 := by
  unfold floorNat
  have hprod_nn : 0 ≤ (N : ℝ) * p := mul_nonneg (Nat.cast_nonneg N) hp0
  have hfl_nn : 0 ≤ ⌊(N : ℝ) * p⌋ := Int.floor_nonneg.mpr hprod_nn
  have hcast : ((Int.toNat ⌊(N : ℝ) * p⌋ : Nat) : ℝ) = (⌊(N : ℝ) * p⌋ : ℝ) := by
    exact_mod_cast Int.toNat_of_nonneg hfl_nn
  have hle_np : ((Int.toNat ⌊(N : ℝ) * p⌋ : Nat) : ℝ) ≤ (N : ℝ) * p := by
    rw [hcast]; exact Int.floor_le ((N : ℝ) * p)
  have hlt_succ : (N : ℝ) * p < ((Int.toNat ⌊(N : ℝ) * p⌋ : Nat) : ℝ) + 1 := by
    rw [hcast]; exact Int.lt_floor_add_one ((N : ℝ) * p)
  have hle_N_real : ((Int.toNat ⌊(N : ℝ) * p⌋ : Nat) : ℝ) ≤ (N : ℝ) := by
    calc
      ((Int.toNat ⌊(N : ℝ) * p⌋ : Nat) : ℝ) ≤ (N : ℝ) * p := hle_np
      _ ≤ (N : ℝ) * 1 := mul_le_mul_of_nonneg_left hp1 (Nat.cast_nonneg N)
      _ = (N : ℝ) := mul_one _
  exact ⟨Nat.cast_le.mp hle_N_real, hle_np, hlt_succ⟩

/-- **Exact Binomial Mean Absolute Deviation Theorem (`ExpectedRep.R` `metric = "L1"`)**:
For every `N ≥ 1` and `p ∈ [0, 1]`, the true Binomial expectation `binomMeanAbsDev N p` equals
`closedFormBinomMAD N p`. -/
theorem binomMeanAbsDev_eq_closedForm {N : Nat} {p : ℝ}
    (hN : 0 < N) (hp0 : 0 ≤ p) (hp1 : p ≤ 1) :
    binomMeanAbsDev N p = closedFormBinomMAD N p := by
  have hN_pos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr hN
  have hN_ne : (N : ℝ) ≠ 0 := ne_of_gt hN_pos
  rcases floorNat_bounds N hp0 hp1 with ⟨hm_le_N, hm_le_np, hnp_lt_succ⟩
  set m := floorNat N p
  have hscale : binomMeanAbsDev N p =
      (∑ j ∈ Finset.range (N + 1), |(j : ℝ) - (N : ℝ) * p| * binomPMF N j p) / (N : ℝ) := by
    unfold binomMeanAbsDev
    rw [Finset.sum_div]
    refine Finset.sum_congr rfl ?_
    intro j _
    have hdiv : (j : ℝ) / (N : ℝ) - p = ((j : ℝ) - (N : ℝ) * p) / (N : ℝ) := by
      field_simp [hN_ne]
    rw [hdiv, abs_div, abs_of_pos hN_pos]
    ring
  have hadd_zero : (∑ j ∈ Finset.range (N + 1), |(j : ℝ) - (N : ℝ) * p| * binomPMF N j p) =
      ∑ j ∈ Finset.range (N + 1),
        (|(j : ℝ) - (N : ℝ) * p| + ((N : ℝ) * p - (j : ℝ))) * binomPMF N j p := by
    have hdist : (∑ j ∈ Finset.range (N + 1),
        (|(j : ℝ) - (N : ℝ) * p| + ((N : ℝ) * p - (j : ℝ))) * binomPMF N j p) =
        (∑ j ∈ Finset.range (N + 1), |(j : ℝ) - (N : ℝ) * p| * binomPMF N j p) +
        (∑ j ∈ Finset.range (N + 1), ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p) := by
      rw [← Finset.sum_add_distrib]
      refine Finset.sum_congr rfl ?_
      intro j _; ring
    rw [hdist, binom_centered_first_moment_zero N p, add_zero]
  have hsplit_len : (m + 1) + (N - m) = N + 1 := by omega
  rw [hscale, hadd_zero, ← hsplit_len, Finset.sum_range_add]
  have hleft : (∑ j ∈ Finset.range (m + 1),
      (|(j : ℝ) - (N : ℝ) * p| + ((N : ℝ) * p - (j : ℝ))) * binomPMF N j p) =
      2 * (∑ j ∈ Finset.range (m + 1), ((N : ℝ) * p - (j : ℝ)) * binomPMF N j p) := by
    rw [Finset.mul_sum]
    refine Finset.sum_congr rfl ?_
    intro j hj
    have hj_le_m : j ≤ m := Nat.lt_succ_iff.mp (Finset.mem_range.mp hj)
    have hj_real : (j : ℝ) ≤ (N : ℝ) * p := le_trans (Nat.cast_le.mpr hj_le_m) hm_le_np
    rw [abs_of_nonpos (by linarith)]
    ring
  have hright : (∑ i ∈ Finset.range (N - m),
      (|((m + 1 + i : Nat) : ℝ) - (N : ℝ) * p| +
        ((N : ℝ) * p - ((m + 1 + i : Nat) : ℝ))) * binomPMF N (m + 1 + i) p) = 0 := by
    refine Finset.sum_eq_zero ?_
    intro i _
    have hge : (m : ℝ) + 1 ≤ ((m + 1 + i : Nat) : ℝ) := by
      have hnat : m + 1 ≤ m + 1 + i := Nat.le_add_right _ _
      exact_mod_cast hnat
    have hnonneg : 0 ≤ ((m + 1 + i : Nat) : ℝ) - (N : ℝ) * p := by linarith
    rw [abs_of_nonneg hnonneg]
    ring
  rw [hleft, hright, add_zero, binom_partial_centered_sum N m p hm_le_N]
  unfold closedFormBinomMAD
  change (2 * (((m + 1 : Nat) : ℝ) * (Nat.choose N (m + 1) : ℝ) * p ^ (m + 1) *
      (1 - p) ^ (N - m))) / (N : ℝ) =
    2 * (1 - p) ^ (N - m) * p ^ (m + 1) * ((m + 1 : Nat) : ℝ) *
      (Nat.choose N (m + 1) : ℝ) / (N : ℝ)
  ring

/-- Telescoping primitive `U(j) = j * (N p + p - j) * C(N, j) * p^j * (1 - p)^(N + 1 - j)` for
Binomial second central moments. -/
private def binomTeleU (N : Nat) (p : ℝ) (j : Nat) : ℝ :=
  (j : ℝ) * ((N : ℝ) * p + p - (j : ℝ)) * (Nat.choose N j : ℝ) * p ^ j * (1 - p) ^ (N + 1 - j)

private theorem binomTeleU_step (N j : Nat) (p : ℝ) (hj : j ≤ N) :
    binomTeleU N p (j + 1) - binomTeleU N p j =
      (((j : ℝ) - (N : ℝ) * p) ^ 2 - (N : ℝ) * p * (1 - p)) * binomPMF N j p := by
  unfold binomTeleU binomPMF
  have habs : ((j + 1 : Nat) : ℝ) * (Nat.choose N (j + 1) : ℝ) =
      ((N : ℝ) - (j : ℝ)) * (Nat.choose N j : ℝ) := by
    have hnat : (((j + 1) * Nat.choose N (j + 1) : Nat) : ℝ) =
        (((N - j) * Nat.choose N j : Nat) : ℝ) := by
      exact_mod_cast choose_mul_succ_eq N j
    simpa [Nat.cast_mul, Nat.cast_sub hj] using hnat
  have hmul : ((j + 1 : Nat) : ℝ) * ((N : ℝ) * p + p - ((j + 1 : Nat) : ℝ)) *
      (Nat.choose N (j + 1) : ℝ) =
      ((N : ℝ) * p + p - ((j : ℝ) + 1)) * (((j + 1 : Nat) : ℝ) * (Nat.choose N (j + 1) : ℝ)) := by
    push_cast; ring
  have hexp1 : N + 1 - (j + 1) = N - j := by omega
  have hexp2 : N + 1 - j = (N - j) + 1 := by omega
  rw [hmul, habs, hexp1, hexp2, pow_succ p j, pow_succ (1 - p) (N - j)]
  ring

/-- **Exact Binomial Squared-Deviation Theorem (`ExpectedRep.R` `metric = "L2"`)**:
For every `N ≥ 1` and `p : ℝ`, `binomMeanSqDev N p = p * (1 - p) / N`. -/
theorem binomMeanSqDev_eq_closedForm {N : Nat} (hN : 0 < N) (p : ℝ) :
    binomMeanSqDev N p = p * (1 - p) / (N : ℝ) := by
  have hN_pos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr hN
  have hN_ne : (N : ℝ) ≠ 0 := ne_of_gt hN_pos
  have htele : (∑ j ∈ Finset.range (N + 1),
      (((j : ℝ) - (N : ℝ) * p) ^ 2 - (N : ℝ) * p * (1 - p)) * binomPMF N j p) = 0 := by
    have hcongr : ∀ j ∈ Finset.range (N + 1),
        (((j : ℝ) - (N : ℝ) * p) ^ 2 - (N : ℝ) * p * (1 - p)) * binomPMF N j p =
          binomTeleU N p (j + 1) - binomTeleU N p j := by
      intro j hj
      exact (binomTeleU_step N j p (Nat.lt_succ_iff.mp (Finset.mem_range.mp hj))).symm
    rw [Finset.sum_congr rfl hcongr, Finset.sum_range_sub (binomTeleU N p) (N + 1)]
    unfold binomTeleU
    simp
  have hsplit : (∑ j ∈ Finset.range (N + 1),
      ((j : ℝ) - (N : ℝ) * p) ^ 2 * binomPMF N j p) = (N : ℝ) * p * (1 - p) := by
    have hsub : (∑ j ∈ Finset.range (N + 1),
        (((j : ℝ) - (N : ℝ) * p) ^ 2 - (N : ℝ) * p * (1 - p)) * binomPMF N j p) =
        (∑ j ∈ Finset.range (N + 1), ((j : ℝ) - (N : ℝ) * p) ^ 2 * binomPMF N j p) -
        (N : ℝ) * p * (1 - p) * (∑ j ∈ Finset.range (N + 1), binomPMF N j p) := by
      rw [Finset.mul_sum, ← Finset.sum_sub_distrib]
      refine Finset.sum_congr rfl ?_
      intro j _; ring
    rw [hsub, (binomPMF_nonneg_and_sum_eq_one N p).2, mul_one] at htele
    linarith
  unfold binomMeanSqDev
  have hscale : (∑ j ∈ Finset.range (N + 1), ((j : ℝ) / (N : ℝ) - p) ^ 2 * binomPMF N j p) =
      (∑ j ∈ Finset.range (N + 1), ((j : ℝ) - (N : ℝ) * p) ^ 2 * binomPMF N j p) /
        ((N : ℝ) ^ 2) := by
    rw [Finset.sum_div]
    refine Finset.sum_congr rfl ?_
    intro j _
    field_simp [hN_ne]
  rw [hscale, hsplit]
  field_simp [hN_ne]

/-- Vector-level closed-form equivalence for `ExpectedRepresentation` across all `K` groups on
`Δ_K` (`metric = "L1"` and `metric = "L2"`), plus log-space equivalence on `(0, 1)`. -/
theorem expectedRep_pmf_eq_closedForms {K N : Nat} {p : Fin K → ℝ}
    (hN : 0 < N) (hp : IsSimplex p) :
    expectedRose N p = closedFormExpectedRose N p ∧
    expectedSq N p = closedFormExpectedSq N p ∧
    (∀ k : Fin K, 0 < p k → p k < 1 → logSpaceBinomMAD N (p k) = closedFormBinomMAD N (p k)) := by
  refine ⟨?_, ?_, ?_⟩
  · unfold expectedRose closedFormExpectedRose
    congr 1
    refine Finset.sum_congr rfl ?_
    intro k _
    rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
    exact binomMeanAbsDev_eq_closedForm hN hp0 hp1
  · unfold expectedSq closedFormExpectedSq
    congr 1
    rw [Finset.sum_div]
    refine Finset.sum_congr rfl ?_
    intro k _
    exact binomMeanSqDev_eq_closedForm hN (p k)
  · intro k hpk_pos hpk_lt1
    dsimp only [logSpaceBinomMAD, closedFormBinomMAD]
    set m := floorNat N (p k)
    have h1mp_pos : 0 < 1 - p k := by linarith
    have hm_lt_N : m < N := by
      have hle_np := (floorNat_bounds N (le_of_lt hpk_pos) (le_of_lt hpk_lt1)).2.1
      have hN_pos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr hN
      have hlt_real : (m : ℝ) < (N : ℝ) := by
        calc
          (m : ℝ) ≤ (N : ℝ) * p k := hle_np
          _ < (N : ℝ) * 1 := mul_lt_mul_of_pos_left hpk_lt1 hN_pos
          _ = (N : ℝ) := mul_one _
      exact Nat.cast_lt.mp hlt_real
    have hchoose_pos : 0 < (Nat.choose N (m + 1) : ℝ) :=
      Nat.cast_pos.mpr (Nat.choose_pos (by omega))
    have hm1_pos : 0 < ((m + 1 : Nat) : ℝ) := by positivity
    have h2_pos : (0 : ℝ) < 2 := by norm_num
    rw [Real.exp_add, Real.exp_add, Real.exp_add, Real.exp_add,
      Real.exp_log h2_pos, Real.exp_log hm1_pos, Real.exp_log hchoose_pos,
      Real.exp_natCast_mul, Real.exp_log h1mp_pos,
      Real.exp_natCast_mul, Real.exp_log hpk_pos]

/-- **Flagship Substantive Theorem (`expectedRose_strict_downward_bias`)**:
For any finite body size `N ≥ 1` and any population `p ∈ Δ_K` with at least one interior group
`0 < p_{k₀} < 1`, expected descriptive representation under fair random sampling is **strictly less
than `1`** under both `"L1"` (Rose) and `"L2"` indices (`expectedRose N p < 1` and
`expectedSq N p < 1`), whereas degenerate single-group vertices satisfy
`expectedRose N (vertexShare i) = 1`. -/
theorem expectedRose_strict_downward_bias {K N : Nat} {p : Fin K → ℝ}
    (hN : 0 < N) (hp : IsSimplex p) (k₀ : Fin K)
    (hk₀_pos : 0 < p k₀) (hk₀_lt1 : p k₀ < 1) :
    0 ≤ expectedRose N p ∧
    expectedRose N p < 1 ∧
    expectedSq N p < 1 ∧
    (∀ i : Fin K, expectedRose N (vertexShare i) = 1) := by
  have hN_pos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr hN
  have hcf := expectedRep_pmf_eq_closedForms hN hp
  have hmad_nonneg : ∀ k : Fin K, 0 ≤ binomMeanAbsDev N (p k) := by
    intro k
    rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
    exact Finset.sum_nonneg (fun j _ =>
      mul_nonneg (abs_nonneg _) ((binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j))
  have hmad_le : ∀ k : Fin K, binomMeanAbsDev N (p k) ≤ 2 * p k := by
    intro k
    rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
    rw [binomMeanAbsDev_eq_closedForm hN hp0 hp1]
    dsimp only [closedFormBinomMAD]
    set m := floorNat N (p k)
    have hm_le_N : m ≤ N := (floorNat_bounds N hp0 hp1).1
    have hpart := (binom_partial_centered_sum N m (p k) hm_le_N).symm
    have hpart_le : ((m + 1 : Nat) : ℝ) * (Nat.choose N (m + 1) : ℝ) *
        p k ^ (m + 1) * (1 - p k) ^ (N - m) ≤ (N : ℝ) * p k := by
      rw [hpart]
      calc
        (∑ j ∈ Finset.range (m + 1), ((N : ℝ) * p k - (j : ℝ)) * binomPMF N j (p k))
            ≤ ∑ j ∈ Finset.range (m + 1), ((N : ℝ) * p k) * binomPMF N j (p k) := by
              refine Finset.sum_le_sum ?_
              intro j _
              have hpmf := (binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j
              have hj_nn : (0 : ℝ) ≤ (j : ℝ) := Nat.cast_nonneg j
              nlinarith
        _ = ((N : ℝ) * p k) * (∑ j ∈ Finset.range (m + 1), binomPMF N j (p k)) := by
              rw [← Finset.mul_sum]
        _ ≤ ((N : ℝ) * p k) * (∑ j ∈ Finset.range (N + 1), binomPMF N j (p k)) := by
              refine mul_le_mul_of_nonneg_left ?_ (by positivity)
              exact Finset.sum_le_sum_of_subset_of_nonneg
                (Finset.range_mono (by omega))
                (fun j _ _ => (binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j)
        _ = (N : ℝ) * p k := by
              rw [(binomPMF_nonneg_and_sum_eq_one N (p k)).2, mul_one]
    have hrew : 2 * (1 - p k) ^ (N - m) * p k ^ (m + 1) * ((m + 1 : Nat) : ℝ) *
        (Nat.choose N (m + 1) : ℝ) =
        2 * (((m + 1 : Nat) : ℝ) * (Nat.choose N (m + 1) : ℝ) * p k ^ (m + 1) *
          (1 - p k) ^ (N - m)) := by ring
    rw [hrew, div_le_iff₀ hN_pos]
    linarith
  have hk₀_mad_pos : 0 < binomMeanAbsDev N (p k₀) := by
    rw [binomMeanAbsDev_eq_closedForm hN (le_of_lt hk₀_pos) (le_of_lt hk₀_lt1)]
    unfold closedFormBinomMAD
    set m := floorNat N (p k₀)
    have hm_lt_N : m < N := by
      have hle_np := (floorNat_bounds N (le_of_lt hk₀_pos) (le_of_lt hk₀_lt1)).2.1
      have hlt : (m : ℝ) < (N : ℝ) := by nlinarith
      exact Nat.cast_lt.mp hlt
    have h1mp_pos : 0 < 1 - p k₀ := by linarith
    have hchoose_pos : 0 < (Nat.choose N (m + 1) : ℝ) :=
      Nat.cast_pos.mpr (Nat.choose_pos (by omega))
    have hm1_pos : 0 < ((m + 1 : Nat) : ℝ) := by positivity
    positivity
  refine ⟨?_, ?_, ?_, ?_⟩
  · have hsum_le_two : (∑ k : Fin K, binomMeanAbsDev N (p k)) ≤ 2 := by
      calc
        (∑ k : Fin K, binomMeanAbsDev N (p k))
            ≤ ∑ k : Fin K, 2 * p k := Finset.sum_le_sum (fun k _ => hmad_le k)
        _ = 2 * (∑ k : Fin K, p k) := by rw [← Finset.mul_sum]
        _ = 2 := by rw [hp.2]; ring
    unfold expectedRose affineRep
    linarith
  · have hsum_pos : 0 < ∑ k : Fin K, binomMeanAbsDev N (p k) :=
      lt_of_lt_of_le hk₀_mad_pos
        (Finset.single_le_sum (fun k _ => hmad_nonneg k) (Finset.mem_univ k₀))
    unfold expectedRose affineRep
    linarith
  · rw [hcf.2.1]
    unfold closedFormExpectedSq affineRep
    have hterm_nn : ∀ k : Fin K, 0 ≤ p k * (1 - p k) := by
      intro k
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      nlinarith
    have hk₀_sq_pos : 0 < p k₀ * (1 - p k₀) := mul_pos hk₀_pos (by linarith)
    have hsum_pos : 0 < ∑ k : Fin K, p k * (1 - p k) :=
      lt_of_lt_of_le hk₀_sq_pos
        (Finset.single_le_sum (fun k _ => hterm_nn k) (Finset.mem_univ k₀))
    have hdiv_pos : 0 < (∑ k : Fin K, p k * (1 - p k)) / (N : ℝ) :=
      div_pos hsum_pos hN_pos
    linarith
  · intro i
    have hvi := vertexShare_isSimplex i
    rw [(expectedRep_pmf_eq_closedForms hN hvi).1]
    unfold closedFormExpectedRose affineRep
    have hzero : (∑ k : Fin K, closedFormBinomMAD N (vertexShare i k)) = 0 := by
      refine Finset.sum_eq_zero ?_
      intro k _
      unfold vertexShare
      dsimp only [closedFormBinomMAD]
      split_ifs with hki
      · have hmN : floorNat N 1 = N := by unfold floorNat; simp
        have hch : Nat.choose N (floorNat N 1 + 1) = 0 := by
          rw [hmN]; exact Nat.choose_eq_zero_of_lt (Nat.lt_succ_self N)
        simp [hch]
      · have hm0 : floorNat N 0 = 0 := by unfold floorNat; simp
        simp [hm0]
    rw [hzero]; ring

/-- Cauchy–Schwarz / Jensen variance upper bound on Binomial mean absolute deviation:
for `N ≥ 1` and `p ∈ [0, 1]`, `(binomMeanAbsDev N p)^2 ≤ p * (1 - p) / N` and
`binomMeanAbsDev N p ≤ √(p * (1 - p) / N)`. -/
theorem binomMeanAbsDev_le_sqrt_var {N : Nat} {p : ℝ}
    (hN : 0 < N) (hp0 : 0 ≤ p) (hp1 : p ≤ 1) :
    (binomMeanAbsDev N p) ^ 2 ≤ p * (1 - p) / (N : ℝ) ∧
    binomMeanAbsDev N p ≤ Real.sqrt (p * (1 - p) / (N : ℝ)) := by
  set μ := binomMeanAbsDev N p
  have hvar_nn : 0 ≤ ∑ j ∈ Finset.range (N + 1),
      (|(j : ℝ) / (N : ℝ) - p| - μ) ^ 2 * binomPMF N j p :=
    Finset.sum_nonneg (fun j _ =>
      mul_nonneg (sq_nonneg _) ((binomPMF_nonneg_and_sum_eq_one N p).1 ⟨hp0, hp1⟩ j))
  have hexp : (∑ j ∈ Finset.range (N + 1),
      (|(j : ℝ) / (N : ℝ) - p| - μ) ^ 2 * binomPMF N j p) =
      binomMeanSqDev N p - μ ^ 2 := by
    have hterm : ∀ j ∈ Finset.range (N + 1),
        (|(j : ℝ) / (N : ℝ) - p| - μ) ^ 2 * binomPMF N j p =
        ((j : ℝ) / (N : ℝ) - p) ^ 2 * binomPMF N j p -
          2 * μ * (|(j : ℝ) / (N : ℝ) - p| * binomPMF N j p) +
          μ ^ 2 * binomPMF N j p := by
      intro j _
      have hsq : |(j : ℝ) / (N : ℝ) - p| ^ 2 = ((j : ℝ) / (N : ℝ) - p) ^ 2 := sq_abs _
      calc
        (|(j : ℝ) / (N : ℝ) - p| - μ) ^ 2 * binomPMF N j p
            = (|(j : ℝ) / (N : ℝ) - p| ^ 2 - 2 * μ * |(j : ℝ) / (N : ℝ) - p| + μ ^ 2) *
                binomPMF N j p := by ring
        _ = ((j : ℝ) / (N : ℝ) - p) ^ 2 * binomPMF N j p -
              2 * μ * (|(j : ℝ) / (N : ℝ) - p| * binomPMF N j p) +
              μ ^ 2 * binomPMF N j p := by rw [hsq]; ring
    rw [Finset.sum_congr rfl hterm, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      ← Finset.mul_sum, ← Finset.mul_sum, (binomPMF_nonneg_and_sum_eq_one N p).2, mul_one]
    unfold binomMeanSqDev μ binomMeanAbsDev
    ring
  rw [hexp, binomMeanSqDev_eq_closedForm hN p] at hvar_nn
  have hsq_le : μ ^ 2 ≤ p * (1 - p) / (N : ℝ) := by linarith
  exact ⟨hsq_le, Real.le_sqrt_of_sq_le hsq_le⟩

/-- Asymptotic convergence & finite-sample `O(1/√N)` lower bound as body size `N → ∞`:
1. For all `N ≥ 1` and `p ∈ Δ_K`, `1 - (1/2) ∑ √(p_k(1-p_k)/N) ≤ expectedRose N p ≤ 1`.
2. Strict `N`-monotonicity of `expectedSq`: if `1 ≤ N₁ < N₂` and `∃ k₀, 0 < p_{k₀} < 1`, then
   `expectedSq N₁ p < expectedSq N₂ p`.
3. For every `ε > 0`, there exists `N₀ ≥ 1` such that for all `N ≥ N₀`,
   `1 - ε < expectedRose N p ∧ expectedRose N p ≤ 1`. -/
theorem expectedRep_rate_monotonicity_and_convergence {K : Nat} {p : Fin K → ℝ}
    (hp : IsSimplex p) :
    (∀ N : Nat, 0 < N →
      1 - (1 / 2 : ℝ) * (∑ k : Fin K, Real.sqrt (p k * (1 - p k) / (N : ℝ))) ≤
        expectedRose N p ∧
      expectedRose N p ≤ 1) ∧
    (∀ N₁ N₂ : Nat, 0 < N₁ → N₁ < N₂ → (∃ k₀ : Fin K, 0 < p k₀ ∧ p k₀ < 1) →
      expectedSq N₁ p < expectedSq N₂ p) ∧
    (∀ ε : ℝ, 0 < ε → ∃ N₀ : Nat, 0 < N₀ ∧ ∀ N : Nat, N₀ ≤ N →
      1 - ε < expectedRose N p ∧ expectedRose N p ≤ 1) := by
  refine ⟨?_, ?_, ?_⟩
  · intro N hN
    have hmad_nn : ∀ k : Fin K, 0 ≤ binomMeanAbsDev N (p k) := by
      intro k
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      exact Finset.sum_nonneg (fun j _ =>
        mul_nonneg (abs_nonneg _) ((binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j))
    have hsum_le : (∑ k : Fin K, binomMeanAbsDev N (p k)) ≤
        ∑ k : Fin K, Real.sqrt (p k * (1 - p k) / (N : ℝ)) := by
      refine Finset.sum_le_sum ?_
      intro k _
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      exact (binomMeanAbsDev_le_sqrt_var hN hp0 hp1).2
    have hsum_nn : 0 ≤ ∑ k : Fin K, binomMeanAbsDev N (p k) :=
      Finset.sum_nonneg (fun k _ => hmad_nn k)
    unfold expectedRose affineRep
    constructor <;> linarith
  · rintro N₁ N₂ hN₁ hN₁₂ ⟨k₀, hk₀_pos, hk₀_lt1⟩
    have hN₂ : 0 < N₂ := lt_trans hN₁ hN₁₂
    rw [(expectedRep_pmf_eq_closedForms hN₁ hp).2.1, (expectedRep_pmf_eq_closedForms hN₂ hp).2.1]
    unfold closedFormExpectedSq affineRep
    have hS_pos : 0 < ∑ k : Fin K, p k * (1 - p k) := by
      have hnn : ∀ k : Fin K, 0 ≤ p k * (1 - p k) := by
        intro k
        rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
        nlinarith
      exact lt_of_lt_of_le (mul_pos hk₀_pos (by linarith))
        (Finset.single_le_sum (fun k _ => hnn k) (Finset.mem_univ k₀))
    have hN₁_pos : (0 : ℝ) < (N₁ : ℝ) := Nat.cast_pos.mpr hN₁
    have hlt_cast : (N₁ : ℝ) < (N₂ : ℝ) := Nat.cast_lt.mpr hN₁₂
    have hdiv_lt : (∑ k : Fin K, p k * (1 - p k)) / (N₂ : ℝ) <
        (∑ k : Fin K, p k * (1 - p k)) / (N₁ : ℝ) :=
      div_lt_div_of_pos_left hS_pos hN₁_pos hlt_cast
    linarith
  · intro ε hε
    have hK_pos : 0 < K := (simplex_nonempty_iff K).mp ⟨p, hp⟩
    have hK_real_pos : (0 : ℝ) < (K : ℝ) := Nat.cast_pos.mpr hK_pos
    let N₀ : Nat := Int.toNat ⌊(K : ℝ) ^ 2 / (16 * ε ^ 2)⌋ + 1
    refine ⟨N₀, Nat.succ_pos _, ?_⟩
    intro N hNN₀
    have hN_pos : 0 < N := lt_of_lt_of_le (Nat.succ_pos _) hNN₀
    have hN_real_gt : (K : ℝ) ^ 2 / (16 * ε ^ 2) < (N : ℝ) := by
      have hq_nn : 0 ≤ (K : ℝ) ^ 2 / (16 * ε ^ 2) := by positivity
      have hfl_nn : 0 ≤ ⌊(K : ℝ) ^ 2 / (16 * ε ^ 2)⌋ := Int.floor_nonneg.mpr hq_nn
      have hcast : ((Int.toNat ⌊(K : ℝ) ^ 2 / (16 * ε ^ 2)⌋ : Nat) : ℝ) =
          (⌊(K : ℝ) ^ 2 / (16 * ε ^ 2)⌋ : ℝ) := by
        exact_mod_cast Int.toNat_of_nonneg hfl_nn
      have hlt1 : (K : ℝ) ^ 2 / (16 * ε ^ 2) < (N₀ : ℝ) := by
        dsimp [N₀]
        push_cast
        rw [hcast]
        exact Int.lt_floor_add_one _
      exact lt_of_lt_of_le hlt1 (Nat.cast_le.mpr hNN₀)
    have hterm_lt : ∀ k : Fin K, binomMeanAbsDev N (p k) < 2 * ε / (K : ℝ) := by
      intro k
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      have hmad_nn : 0 ≤ binomMeanAbsDev N (p k) :=
        Finset.sum_nonneg (fun j _ =>
          mul_nonneg (abs_nonneg _) ((binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j))
      have hsq := (binomMeanAbsDev_le_sqrt_var hN_pos hp0 hp1).1
      have hp1mp : p k * (1 - p k) ≤ 1 / 4 := by nlinarith [sq_nonneg (p k - 1 / 2)]
      have hN_real_pos : (0 : ℝ) < (N : ℝ) := Nat.cast_pos.mpr hN_pos
      have hsq_quarter : (binomMeanAbsDev N (p k)) ^ 2 ≤ 1 / (4 * (N : ℝ)) := by
        have hdiv : p k * (1 - p k) / (N : ℝ) ≤ (1 / 4 : ℝ) / (N : ℝ) :=
          div_le_div_of_nonneg_right hp1mp (le_of_lt hN_real_pos)
        have hrew : (1 / 4 : ℝ) / (N : ℝ) = 1 / (4 * (N : ℝ)) := by ring
        linarith
      have hbound_sq : 1 / (4 * (N : ℝ)) < (2 * ε / (K : ℝ)) ^ 2 := by
        have h16 : 0 < 16 * ε ^ 2 := by positivity
        have hmul : (K : ℝ) ^ 2 < (N : ℝ) * (16 * ε ^ 2) :=
          (div_lt_iff₀ h16).mp hN_real_gt
        have h4N : 0 < 4 * (N : ℝ) := by positivity
        have hK2 : 0 < (K : ℝ) ^ 2 := by positivity
        rw [div_pow, div_lt_div_iff₀ h4N hK2]
        nlinarith
      have hlt_sq : (binomMeanAbsDev N (p k)) ^ 2 < (2 * ε / (K : ℝ)) ^ 2 :=
        lt_of_le_of_lt hsq_quarter hbound_sq
      have hrhs_pos : 0 < 2 * ε / (K : ℝ) := by positivity
      by_contra hnot
      have hge : 2 * ε / (K : ℝ) ≤ binomMeanAbsDev N (p k) := le_of_not_gt hnot
      nlinarith
    have hsum_lt : (∑ k : Fin K, binomMeanAbsDev N (p k)) < 2 * ε := by
      have hstrict : (∑ k : Fin K, binomMeanAbsDev N (p k)) <
          ∑ _k : Fin K, (2 * ε / (K : ℝ)) := by
        refine Finset.sum_lt_sum_of_nonempty (Finset.univ_nonempty_iff.mpr ⟨⟨0, hK_pos⟩⟩) ?_
        intro k _
        exact hterm_lt k
      have hrhs : (∑ _k : Fin K, (2 * ε / (K : ℝ))) = 2 * ε := by
        simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
        exact mul_div_cancel₀ (2 * ε) (ne_of_gt hK_real_pos)
      linarith
    have hsum_nn : 0 ≤ ∑ k : Fin K, binomMeanAbsDev N (p k) := by
      refine Finset.sum_nonneg ?_
      intro k _
      rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
      exact Finset.sum_nonneg (fun j _ =>
        mul_nonneg (abs_nonneg _) ((binomPMF_nonneg_and_sum_eq_one N (p k)).1 ⟨hp0, hp1⟩ j))
    unfold expectedRose affineRep
    constructor <;> linarith

/-- Exact small-body closed forms (`N = 1` and `N = 2`):
1. For a single-seat office (`N = 1`, e.g., president/governor/mayor) and *any* `p ∈ Δ_K`,
   `expectedRose 1 p = ∑_{k=1}^K p_k^2` (the Herfindahl homogeneity index!) and
   `expectedSq 1 p = (1 + ∑_{k=1}^K p_k^2) / 2`.
2. For a two-seat body (`N = 2`) with symmetric binary shares `p = ![1/2, 1/2]`,
   `expectedRose 1 ![1/2, 1/2] = 1/2 < 3/4 = expectedRose 2 ![1/2, 1/2]`. -/
theorem expectedRose_small_N_closed_forms :
    (∀ {K : Nat} {p : Fin K → ℝ}, IsSimplex p →
      expectedRose 1 p = (∑ k : Fin K, (p k) ^ 2) ∧
      expectedSq 1 p = (1 + ∑ k : Fin K, (p k) ^ 2) / 2) ∧
    expectedRose 1 ![1 / 2, 1 / 2] = 1 / 2 ∧
    expectedRose 2 ![1 / 2, 1 / 2] = 3 / 4 := by
  refine ⟨?_, ?_, ?_⟩
  · intro K p hp
    have h1 : 0 < (1 : Nat) := by decide
    rw [(expectedRep_pmf_eq_closedForms h1 hp).1, (expectedRep_pmf_eq_closedForms h1 hp).2.1]
    have hsq_id : (∑ k : Fin K, p k * (1 - p k)) = 1 - ∑ k : Fin K, (p k) ^ 2 := by
      have hterm : ∀ k ∈ (Finset.univ : Finset (Fin K)),
          p k * (1 - p k) = p k - (p k) ^ 2 := by intro k _; ring
      rw [Finset.sum_congr rfl hterm, Finset.sum_sub_distrib, hp.2]
    constructor
    · unfold closedFormExpectedRose affineRep
      have hmad1 : ∀ k ∈ (Finset.univ : Finset (Fin K)),
          closedFormBinomMAD 1 (p k) = 2 * (p k * (1 - p k)) := by
        intro k _
        rcases simplex_entry_bounds hp k with ⟨hp0, hp1⟩
        dsimp only [closedFormBinomMAD]
        by_cases hpk1 : p k = 1
        · rw [hpk1]
          have hm1 : floorNat 1 1 = 1 := by unfold floorNat; simp
          rw [hm1]; norm_num
        · have hp_lt1 : p k < 1 := lt_of_le_of_ne hp1 hpk1
          have hm0 : floorNat 1 (p k) = 0 := by
            unfold floorNat
            have hfl : ⌊((1 : Nat) : ℝ) * p k⌋ = 0 :=
              Int.floor_eq_iff.mpr ⟨by push_cast; linarith, by push_cast; linarith⟩
            rw [hfl]; rfl
          rw [hm0]; simp; ring
      rw [Finset.sum_congr rfl hmad1, ← Finset.mul_sum, hsq_id]
      ring
    · unfold closedFormExpectedSq affineRep
      rw [hsq_id]
      norm_num
      ring
  · unfold expectedRose affineRep binomMeanAbsDev binomPMF
    simp [Fin.sum_univ_two, Finset.sum_range_succ]
    norm_num
  · unfold expectedRose affineRep binomMeanAbsDev binomPMF
    simp [Fin.sum_univ_two, Finset.sum_range_succ]
    norm_num

/-- Non-vacuity benchmark witness matching `test-calculations.R`:
for `PopShares = ![4/5, 1/5]` and `BodyN = 9`, `expectedRose 9 ![4/5, 1/5]` equals the exact
rational value `8717049 / 9765625` (`0.8926258176`) and `expectedSq 9 ![4/5, 1/5] = 221 / 225`. -/
theorem expectedRep_test_benchmark_witness :
    let p : Fin 2 → ℝ := ![4 / 5, 1 / 5]
    IsSimplex p ∧
    expectedRose 9 p = 8717049 / 9765625 ∧
    expectedSq 9 p = 221 / 225 := by
  dsimp
  have hp : IsSimplex (![4 / 5, 1 / 5] : Fin 2 → ℝ) := by
    refine ⟨?_, ?_⟩
    · intro k; fin_cases k <;> norm_num
    · simp [Fin.sum_univ_two]; norm_num
  refine ⟨hp, ?_, ?_⟩
  · rw [(expectedRep_pmf_eq_closedForms (by decide : 0 < 9) hp).1]
    unfold closedFormExpectedRose affineRep
    rw [Fin.sum_univ_two]
    dsimp only [closedFormBinomMAD, Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.head_cons]
    have hm0 : floorNat 9 (4 / 5 : ℝ) = 7 := by
      unfold floorNat
      have hfl : ⌊((9 : Nat) : ℝ) * (4 / 5 : ℝ)⌋ = 7 :=
        Int.floor_eq_iff.mpr ⟨by norm_num, by norm_num⟩
      rw [hfl]; rfl
    have hm1 : floorNat 9 (1 / 5 : ℝ) = 1 := by
      unfold floorNat
      have hfl : ⌊((9 : Nat) : ℝ) * (1 / 5 : ℝ)⌋ = 1 :=
        Int.floor_eq_iff.mpr ⟨by norm_num, by norm_num⟩
      rw [hfl]; rfl
    have hch8 : Nat.choose 9 (7 + 1) = 9 := by decide
    have hch2 : Nat.choose 9 (1 + 1) = 36 := by decide
    rw [hm0, hm1, hch8, hch2]
    norm_num
  · rw [(expectedRep_pmf_eq_closedForms (by decide : 0 < 9) hp).2.1]
    unfold closedFormExpectedSq affineRep
    simp [Fin.sum_univ_two]
    norm_num

/-- **Negative-control counterexample** (`HelperFxns.R:validatePopShares` + `ExpectedRep.R:69`):
`validatePopShares` enforces `(∀ k, 0 ≤ p_k)` and `|(∑ p_k) - 1| ≤ 10⁻⁶` (`tol = 1e-6`),
without clamping coordinates to `≤ 1`. The vector `p = ![1 + 5e-7, 0]` passes `validatePopShares`
(and even escapes `ExpectedRep.R:77`'s `|max(p) - 1| < 1e-10` branch!), yet `1 - p 0 = -5e-7 < 0`
falls strictly outside the `(0, ∞)` domain of `log(1 - PopShares)` (producing `NaN` in R). -/
theorem validatePopShares_tol_exceeds_one_domain_counterexample :
    let p : Fin 2 → ℝ := ![1 + (5 : ℝ) / 10000000, 0]
    (∀ k : Fin 2, 0 ≤ p k) ∧
    |(∑ k : Fin 2, p k) - 1| ≤ (1 : ℝ) / 1000000 ∧
    |max (p 0) (p 1) - 1| ≥ (1 : ℝ) / 10000000000 ∧
    1 - p 0 < 0 := by
  dsimp
  refine ⟨?_, ?_, ?_, ?_⟩
  · intro k; fin_cases k <;> norm_num
  · simp [Fin.sum_univ_two]; norm_num
  · have hmax : max ((1 : ℝ) + 5 / 10000000) 0 = 1 + 5 / 10000000 :=
      max_eq_left (by norm_num)
    rw [hmax]; norm_num
  · norm_num

end DescRepVerify.ExpectedRepresentation
