# `DescriptiveRepresentationCalculator` Formal Verification Results (`DescRepVerify`)

## 1. Executive Summary

- **Verification Target**: `/Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software/DescriptiveRepresentationCalculator/R/` (`HelperFxns.R`, `ObservedRep.R`, `ExpectedRep.R`, `VarRep.R`, `RelativeRep.R`, `CompareRep.R`, `DistrictRep.R`, `GroupRep.R`) and the mathematical theory in Gerring, Jerzak, & Öncel (2024, *APSR*) and Gerring, Hicken, Jerzak, Moser, & Öncel (`inst.tex` and `inst_appendix_derivations.tex`).
- **Lean Toolchain & Foundation Audit**: Lean `v4.37.0-rc2` + Mathlib `v4.37.0-rc2`, compiled with `-DautoImplicit=false -DwarningAsError=true`. All **5 `DescRepVerify` modules** (`DescRepVerify` root + 4 target submodules), **157 audited declarations**, and **61 noninternal theorem declarations** (including all **54 explicitly required headline, witness, soundness, and counterexample theorems**) pass `Audit.lean` (zero `unsafe` declarations; axioms strictly restricted to `[propext, Classical.choice, Quot.sound]`), standalone kernel replay via `leanchecker --verbose DescRepVerify`, and regex scan confirming **0 occurrences** of `sorry`, `admit`, `axiom`, `unsafe`, `native_decide`, or `sorryAx`.
- **Zero-Tautology Design**: `DescRepVerify.ExpectedRepresentation` defines `expectedRose` and `expectedSq` directly from the discrete Binomial marginal probability mass functions $\Pr(X_k = j) = \binom{N}{j} p_k^j (1 - p_k)^{N - j}$ and proves from first principles (via combinatorial absorption and telescoping sums) that they equal the closed-form De Moivre–Frame–Diaconis–Zabell `"L1"` formula and `"L2"` formula implemented in `ExpectedRep.R`.
- **Live Differential Bridge**: `bridge/verify_bridges.R` directly sources all 8 `.R` files in `DescriptiveRepresentationCalculator/R/` under `/usr/local/bin/Rscript --vanilla` and passes **1,399 live numerical, exact-enumeration, Beta-quadrature, raw Dirichlet-district simulation (`K = 1, 2, 3`), randomized-simplex, repaired-guard, and negative-control assertions**, cross-checked in `bridge/verify_bridges.py` against **22 exact arbitrary-precision `fractions.Fraction` and boundary receipts** covering every deterministic function in the package.

### Formalization Trust Boundary

Consistent with `inst_appendix_derivations.tex` ("Lean Verification of the Analytical Claims"), the formalization separates discrete/algebraic claims proved unconditionally in Lean from continuous/multivariate probabilistic moment inputs:
1. **Unconditionally Machine-Proved in Lean**: Simplex geometry and metric axioms (`MetricsAndAxioms`); discrete `Binomial(N, p_k)` PMF expectations, closed-form `"L1"`/`"L2"` identities, log-space equivalence, finite-body strict downward bias `< 1`, `O(1/√N)` bounds, `ε`-`N₀` convergence to `1`, and `N = 1` Herfindahl identity (`ExpectedRepresentation`); discrete probability simplex (`IsSimplex w`) null mean-zero, Steiner known-mean optimality, unit-variance standardization, Bhatia–Davis variance bound `Var(R) ≤ E[R](1 - E[R]) ≤ 1/4`, affine invariance, and unequal-`N` null bias (`VarianceAndRelativeRep`); `GroupRepresentation` identities, multi-district `L1` Jensen inequality, exact `L2` variance-gap identity, iff sign-alignment characterization, algebraic moment reductions and `ε`-`D₀` / `ε`-`n₀` convergence theorems for `DistrictRep.R` Propositions 1–4 and the finite-electorate bridge, and `α₀^2` cancellation vs. `0/0` underflow (`DistrictAndGroupAggregation`).
2. **Parametric Probabilistic Inputs Validated by Live Oracles (`bridge/verify_bridges.R`)**: Marginalization of joint `Multinomial(N, p)` seat counts to `Binomial(N, p_k)` marginals + linearity of expectation across correlated coordinates (validated against exact joint `dmultinom` enumeration); continuous `Dirichlet(α₀ p)` single-district second moment (`dirichletSecondMoment`), `Dirichlet–Multinomial` finite-electorate variance (`finiteElectorateRandomSqDev`), i.i.d. cross-district expansion (`districtMomentA`, `districtRandomMomentC`), and Beta/Dirichlet plurality-win probabilities and upper-tail moments `(π_k, μ_k)` (validated against independent `stats::integrate` numerical Beta quadrature for `K = 2` and raw `rgamma`-Dirichlet simulation for `K = 2` and `K = 3`). Note that in `districtAffinity_asymmetric_limit_lt_one_counterexample`, the concrete witness `π = (0, 1)` for `p = (3/10, 7/10)` represents the `α₀ → ∞` zero-dispersion limit, while the theorem's universal clause `∀ p ≠ π, expectedDistrictAffinityInf p π < 1` covers all finite-`α₀` asymmetric Beta/Dirichlet plurality vectors as well.

---

## 2. Verified Theorem, Non-Vacuity Witness, & Negative-Control Inventory (54 Required Theorems / 61 Noninternal Theorems)

### Target 1 — `DescRepVerify.MetricsAndAxioms` (17 headline theorems)
- **Simplex & Coordinate Structure**:
  - `vertexShare_isSimplex`: Pure single-group composition `vertexShare i` belongs to $\Delta_K$.
  - `simplex_nonempty_iff`: $\Delta_K$ is nonempty iff $K > 0$.
  - `simplex_entry_bounds`: Every coordinate of $v \in \Delta_K$ satisfies $0 \le v_k \le 1$.
  - `l1Dev_bounds_on_simplex`: On $\Delta_K \times \Delta_K$, $0 \le \sum_k |p_k - o_k| \le 2$.
- **Axioms, Invariances, & Extremizers of `ObservedRepresentation`**:
  - `roseRep_bounds`: Exact range $0 \le \text{roseRep}(p, o) \le 1$ on $\Delta_K$.
  - `roseRep_eq_one_iff`, `sqRep_eq_one_iff`: Exact proportionality characterization $R(p, o) = 1 \iff p = o$ and $\tilde{R}(p, o) = 1 \iff p = o$.
  - `rep_symm_and_perm_invariant`: Argument symmetry and group-relabeling (`Equiv.Perm (Fin K)`) invariance for both `"L1"` and `"L2"`.
  - `roseRep_seat_shift_identity`: Total-variation / minimum seat-shift identity (`inst.tex` Appendix XII, Eq. `eq:Rose`): $1 - R(p, o) = \sum_k \max(p_k - o_k, 0) = \sum_k \max(o_k - p_k, 0)$.
  - `roseRep_corner_attainment_and_min`: Exact evaluation $R(p, e_i) = p_i$ at every simplex corner $e_i$ (attaining $0$ whenever $p_i = 0$) and sharp global lower bound $\min_k p_k \le R(p, o)$ across all $o \in \Delta_K$.
  - `roseRep_lipschitz`: $\frac{1}{2}$-Lipschitz stability $|R(p_1, o_1) - R(p_2, o_2)| \le \frac{1}{2}(\|p_1 - p_2\|_1 + \|o_1 - o_2\|_1)$.
  - `roseRep_sqRep_comparison`: On $\Delta_K$, $R(p, o) \le \tilde{R}(p, o) \le 1$, and Cauchy–Schwarz lower bound $(\sum_k |p_k - o_k|)^2 \le K \sum_k (p_k - o_k)^2$.
  - `binary_sqRep_eq_quadratic_roseRep`: On $\Delta_2$, $\tilde{R}(p, o) = 1 - (1 - R(p, o))^2$, proving $\tilde{R}$ preserves exact gap ordering when $K = 2$ (`inst.tex` Sec. 3.5).
- **Non-Vacuity Witness & Negative Controls**:
  - `metrics_benchmark_witness`: Exact rational verification on `test-calculations.R` (`p = (4/5, 1/5)`, `o = (8/9, 1/9)` $\implies R = 41/45 < \tilde{R} = 2009/2025$).
  - `roseRep_out_of_bounds_without_body_simplex_counterexample` *(negative control)*: Dropping `IsSimplex o` (`p = (1, 0)`, `o = (0, 3)`) breaks both $R \ge 0$ ($R = -1 < 0$) and $R \le \tilde{R}$ ($\tilde{R} = -4 < R$).
  - `unmatched_dilution_and_unnamed_alignment_counterexample` *(negative control & legacy regression guard)*: Pre-filter normalization with unmatched body members yields sub-simplex `oDiluted = (1/2, 0)` inflating $R$ from $1/2$ to $3/4$, while legacy unguarded empty-sum evaluation on unnamed `PopShares` returned $1 \ne 1/2$.
  - `observedRepAligned_guard_soundness` *(repaired alignment guard soundness)*: Proves that rejecting invalid/missing/mismatched share names or mismatched lengths (`K_body ≠ K_pop`, including `K_body = 0` from `deriveBodyShares`) returns `none` (`NA`), while valid aligned simplex shares return `some (roseRep p o)` strictly within `[0, 1]` (`= 1 ↔ p = o`).

### Target 2 — `DescRepVerify.ExpectedRepresentation` (14 headline theorems)
- **First-Principles Closed-Form Derivations**:
  - `choose_mul_succ_eq`: Combinatorial absorption $(j + 1)\binom{N}{j + 1} = (N - j)\binom{N}{j}$.
  - `binomPMF_nonneg_and_sum_eq_one`: Nonnegativity and $\sum_{j=0}^N \binom{N}{j} p^j (1-p)^{N-j} = 1$.
  - `binom_partial_centered_sum`: Exact De Moivre–Frame partial sum $\sum_{j=0}^m (Np - j)\Pr(X=j) = (m+1)\binom{N}{m+1} p^{m+1}(1-p)^{N-m}$.
  - `binom_centered_first_moment_zero`: $\sum_{j=0}^N (Np - j)\Pr(X=j) = 0$.
  - `floorNat_bounds`: Exact range and real-inequality bounds for $m = \lfloor Np \rfloor_+$.
  - `binomMeanAbsDev_eq_closedForm`: Proves $\E|X/N - p| = \frac{2(m+1)}{N}\binom{N}{m+1}p^{m+1}(1-p)^{N-m}$ (`ExpectedRep.R` `"L1"`).
  - `binomMeanSqDev_eq_closedForm`: Proves $\E[(X/N - p)^2] = \frac{p(1-p)}{N}$ (`ExpectedRep.R` `"L2"`).
  - `expectedRep_pmf_eq_closedForms`: Full $K$-group vector equivalence of PMF expectations, direct closed forms, and `ExpectedRep.R`'s log-space formula on $p_k \in (0, 1)$.
- **Substantive Institutional Theorems, Asymptotics, & Small-`N` Identities**:
  - `expectedRose_strict_downward_bias` *(flagship theorem of Gerring, Jerzak, & Öncel 2024)*: For every finite body $N \ge 1$ and any $p \in \Delta_K$ with an interior group $0 < p_{k_0} < 1$, $0 \le \E[R(O_N, p)] < 1$ and $\E[\tilde{R}(O_N, p)] < 1$, proving that raw `ObservedRepresentation < 1` arises mechanically from finite body size even under completely unbiased selection (while vertex populations satisfy $\E[R] = 1$).
  - `binomMeanAbsDev_le_sqrt_var`: $(\E|X/N - p|)^2 \le p(1-p)/N$.
  - `expectedRep_rate_monotonicity_and_convergence`: Finite-sample lower bound $1 - \frac{1}{2}\sum_k \sqrt{p_k(1-p_k)/N} \le \E[R(O_N, p)] \le 1$, strict $N$-monotonicity of $\E[\tilde{R}(O_N, p)]$, and $\varepsilon$-$N_0$ convergence $\E[R(O_N, p)] \to 1$ as $N \to \infty$.
  - `expectedRose_small_N_closed_forms`: Single-seat Herfindahl identity $\E[R(O_1, p)] = \sum_{k=1}^K p_k^2$ and $\E[\tilde{R}(O_1, p)] = (1 + \sum_k p_k^2)/2$, plus $\E[R(O_2, (1/2, 1/2))] = 3/4 > 1/2 = \E[R(O_1, (1/2, 1/2))]$.
- **Non-Vacuity Witness & Negative Control**:
  - `expectedRep_test_benchmark_witness`: Exact rational proof of `test-calculations.R` benchmark $\E[R(O_9, (4/5, 1/5))] = 8717049 / 9765625$ (`0.8926258176`) and $\E[\tilde{R}(O_9, (4/5, 1/5))] = 221 / 225$.
  - `validatePopShares_tol_exceeds_one_domain_counterexample` *(negative control)*: `p = (1 + 5e-7, 0)` passes `validatePopShares` (`tol = 1e-6`) and escapes the `|max(p) - 1| < 1e-10` branch, leaving `1 - p_0 < 0` outside the domain of `log(1 - PopShares)`.

### Target 3 — `DescRepVerify.VarianceAndRelativeRep` (7 headline theorems)
- `relativeRepRaw_shift_invariant_and_linear`: `ObsRep - ExpRep = a * (devObs - meanDev)` (invariant to `b`).
- `sdRepMonte_properties`: Nonnegativity, shift-invariance in `b`, `|a|`-homogeneity, and exact zero-SD characterization for `SDRepresentation`.
- `relativeRepStd_affine_invariance_and_guard`: Zero-SD `none` (`NA`) safety guard and complete invariance of standardized `RelativeRepresentation` across all orientation-preserving (`a < 0`, arbitrary `b`) affine transformations.
- `null_relativeRep_mean_zero_steiner_and_unit_var`: Exact null mean-zero $\E[\text{RelRep}] = 0$, Steiner optimality $\E[(R - c)^2] = \operatorname{Var}(R) + (\mu - c)^2$ justifying `VarRep.R`'s $1/\texttt{nMonte}$ variance estimator around exact analytical `MeanTrue`, and standardized unit second moment $\E[Z^2] = 1$.
- `null_roseRep_bhatia_davis_variance_bound`: Simplex Bhatia–Davis / Popoviciu bound $0 \le \operatorname{Var}(R) \le \E[R](1 - \E[R]) \le 1/4$ ($\operatorname{SD}(R) \le 1/2$).
- `compareRep_algebraic_and_equal_size_null_laws`: Self-zero, antisymmetry, 3-body transitivity, and exact equivalence `CompareRep = RelRep₁ - RelRep₂` (hence zero null expectation) when $N_1 = N_2 = N$.
- `compareRep_unequal_bodyN_size_bias_counterexample` *(negative control)*: Under identical fair random selection across unequal body sizes $1 \le N_1 < N_2$, raw `CompareRepresentation` has strictly negative null expectation in `"L2"` for all interior $p$ and in `"L1"` on $p = (1/2, 1/2)$ ($N_1 = 1 < N_2 = 2 \implies -1/4 < 0$).

### Target 4 — `DescRepVerify.DistrictAndGroupAggregation` (16 headline theorems)
- **Group-Level Diagnostics (`GroupRep.R`)**:
  - `groupShortfall_zero_sum_and_reconstruction`: $\sum_k \text{Shortfall}_k = 0$ and exact reconstruction of `roseRep`, `1 - roseRep`, and `sqRep`.
  - `groupShortfallRatio_laws`: $\text{ShortfallRatio}_k \le 1$, $= 1 \iff o_k = 0$, $= 0 \iff o_k = p_k$, and $\sum_k p_k \cdot \text{ShortfallRatio}_k = 0$.
  - `groupShortfall_vs_ratio_rank_reversal_witness`: Concrete 3-group witness proving rank reversal between large-minority `Shortfall` (`0.20 > 0.04`) and small-minority `ShortfallRatio` (`0.50 < 0.80`).
- **Multi-District Weighted Aggregation Convexity & Sign-Cancellation Characterization**:
  - `aggShare_isSimplex`: Simplex preservation under weighted district aggregation.
  - `national_roseRep_ge_weighted_district_roseRep`: Multi-district `L1` Jensen inequality $R(\bar{p}, \bar{o}) \ge \sum_d w_d R(p_d, o_d)$.
  - `national_sqRep_exact_variance_gap_and_jensen`: Exact `L2` identity $\tilde{R}(\bar{p}, \bar{o}) - \sum_d w_d \tilde{R}(p_d, o_d) = \frac{1}{2}\sum_k \sum_d w_d (\Delta_{d,k} - \bar{\Delta}_k)^2 \ge 0$.
  - `national_roseRep_eq_weighted_iff_no_sign_cancellation`: For $w_d > 0$, national `roseRep` equals weighted district `roseRep` **iff** $(p_{d_1,k} - o_{d_1,k})(p_{d_2,k} - o_{d_2,k}) \ge 0$ for all $k, d_1, d_2$.
  - `cross_district_cancellation_strict_gap_counterexample` *(negative control)*: 2-district SMD witness where district average is $1/2$ while opposing shortfalls cancel nationally to $1 > 1/2$.
- **Dirichlet Single-Member-District Benchmarks (`DistrictRep.R` & `inst_appendix_derivations.tex`)**:
  - `districtRandom_prop1_prop2_and_bridge`: Proves Proposition 1 raw moment reduction $A_k - 2A_k + C_k = \frac{\alpha_k(\alpha_0 - \alpha_k)}{D\alpha_0(\alpha_0+1)}$, the exact concentration bridge $\E[\tilde{R}^{\text{SMD}}_{\text{rand}}] = 1 - \frac{\alpha_0}{\alpha_0 + 1}(1 - \E[\tilde{R}_{\text{single}}(D, p)])$ (sandwiching random SMD strictly between single-body `ExpectedRepresentation(..., BodyN = D, metric = "L2")` as $\alpha_0 \to \infty$ and $1$ as $\alpha_0 \to 0^+$), and Proposition 2 uniform $1 - 1/(2D)$ convergence bound.
  - `districtAffinity_prop3_and_prop4`: Proves Propositions 3 & 4 exact $1/(2D)$ finite-to-asymptotic affinity decomposition for general $K$ and symmetric proportionality $\E[\tilde{R}^{\text{SMD}}_{\text{aff},\infty}] = 1 \iff p = \pi$.
  - `districtAffinity_large_D_convergence`: Explicit $\varepsilon$-$D_0$ convergence proof that `expectedDistrictAffinityFinite p α₀ π μ D → expectedDistrictAffinityInf p π` as $D \to \infty$.
  - `districtAffinity_asymmetric_limit_lt_one_counterexample` *(negative control)*: Proves $\pi \ne p \implies \text{expectedDistrictAffinityInf}(p, \pi) < 1$ (`91/100 < 1` for `p = (0.3, 0.7)` and $\alpha_0 \to \infty$ limit `π = (0, 1)`).
  - `districtAffinity_termA_alpha0_sq_cancellation`: Proves $\frac{(\alpha_0 p_k)(\alpha_0 - \alpha_0 p_k)}{\alpha_0^2(\alpha_0 + 1)D} = \frac{p_k(1 - p_k)}{(\alpha_0 + 1)D}$ for $\alpha_0 \ne 0$, smooth evaluation of the cancelled affinity formula to $1$ in the $\alpha_0 \to 0^+$ pure-segregation vertex limit ($\pi = p, \mu = p$), and simultaneous vanishing (`0 / 0`) of the legacy uncancelled numerator and denominator at $\alpha_0 = 0$.
  - `districtAffinity_repaired_nonneg_decomposition_soundness` *(repaired Proposition 3 soundness)*: Proves exact algebraic equivalence between the subtraction-free i.i.d. decomposition $\E[\sum_k (P_k - G_k)^2] = \frac{1}{D}\text{singleDistLoss} + (1 - \frac{1}{D})\sum_k (p_k - \pi_k)^2$ implemented in `DistrictRep.R` and Proposition 3 (`expectedDistrictAffinityCancelled`), proves the $K = 2$ pointwise single-district squared-loss reduction $(u - 0)^2 + ((1 - u) - 1)^2 = 2u^2$ and $(u - 1)^2 + ((1 - u) - 0)^2 = 2(1 - u)^2$, and guarantees unconditional `[0, 1]` upper-bound and range safety whenever `0 ≤ singleDistLoss ≤ 2`.
  - `finiteElectorate_dirichlet_multinomial_bridge`: Proves $n = 1$ single-voter district degeneracy (`= 0`) and exact $O(1/(Dn))$ algebraic discrepancy against Proposition 1.
  - `finiteElectorate_large_n_convergence`: Explicit $\varepsilon$-$n_0$ convergence proof that `finiteElectorateRandomSqDev pk α₀ D n` converges to Proposition 1's continuous-Dirichlet moment as $n \to \infty$.

---

## 3. Paper-vs-Code Nuances & Edge-Case Boundary Findings

Formalizing the R implementation line-by-line against the mathematical specifications surfaced **six concrete boundary findings** (each formalized in `DescRepVerify` and tested live in `bridge/verify_bridges.R`), of which **Findings #1 and #6 have now been surgically repaired, adversarially audited, and verified end-to-end**:

1. **[FIXED & VERIFIED] Unnamed / Malformed `PopShares` or Unaligned `BodyShares` in `ObservedRepresentation` and `deriveBodyShares`** (`R/HelperFxns.R`, `R/ObservedRep.R`, `R/GroupRep.R`)
   - *Legacy Defect*: When `PopShares` was unnamed (e.g., `PopShares = c(0.5, 0.5)`) and raw `BodyMemberCharacteristics = c("A", "A")` was supplied, `deriveBodyShares` returned `numeric(0)`. `GroupRepresentation` checked `length(BodyShares) != length(PopShares)` and returned `NA`, whereas `ObservedRepresentation` evaluated `sum(numeric(0)) = 0` and silently returned `1.0` (propagating into `RelativeRepresentation` and `CompareRepresentation`). Partial/empty/`NA`/duplicate names, all-`NA` rosters, and mismatched named `BodyShares` key sets also bypassed alignment checks.
   - *Repair & Verification*: Added the `length(BodyShares) != length(PopShares)` warning + `NA` guard in `ObservedRep.R` (matching `GroupRep.R`) and tightened `deriveBodyShares` in `HelperFxns.R` to require complete, unique non-empty group names on raw-roster and named-share paths (plus non-zero tabulated roster counts and exact key-set equality on named `BodyShares`, while preserving positional matching for unnamed `BodyShares`). Formalized in `MetricsAndAxioms.observedRepAligned_guard_soundness` (retaining `unmatched_dilution_and_unnamed_alignment_counterexample` as regression guard) and verified live in `bridge/verify_bridges.{R,py}`.

2. **Unmatched Body Members Dilute `BodyShares` Off the Simplex (`∑ o_k < 1`)** (`R/HelperFxns.R:34-39`)
   - *Mechanism*: When `BodyMemberCharacteristics = c("A", "X")` and `PopShares = c("A" = 0.5, "B" = 0.5)`, `checkUnmatchedBodyMembers` warns that `"X"` *"will be ignored"*, yet `prop.table(table(BodyMemberCharacteristics))` divides by total length `2` *before* subsetting to `names(PopShares)`. The resulting `BodyShares = c("A" = 0.5, "B" = 0.0)` sums to `0.5 < 1`, yielding `ObservedRepresentation = 0.75` rather than `0.50` (the value obtained either by renormalizing over matched members or by retaining `"X"` with population share `0`).
   - *Formalized in*: `MetricsAndAxioms.unmatched_dilution_and_unnamed_alignment_counterexample`.

3. **Unvalidated `BodyShares` Argument Can Violate `[0, 1]` Range and `L1 ≤ L2` Ordering** (`R/ObservedRep.R:57-75`, `R/CompareRep.R:73-82`)
   - *Mechanism*: `validatePopShares` validates `PopShares ∈ Δ_K`, whereas pre-computed `BodyShares` is never validated for nonnegativity or unit sum. Supplying unnormalized counts or percentages (e.g., `BodyShares = c("A" = 0, "B" = 3)`) produces negative representation scores (`-1`) and reverses `ObservedRep(L1) <= ObservedRep(L2)` (`-4 < -1`).
   - *Formalized in*: `MetricsAndAxioms.roseRep_out_of_bounds_without_body_simplex_counterexample`.

4. **`validatePopShares` Tolerance (`tol = 1e-6`) Admits `PopShares > 1` Outside `log(1 - PopShares)` Domain, and Near-Vertex `1e-10` Branch Overflows `choose` for Large `BodyN`** (`R/HelperFxns.R:10-20`, `R/ExpectedRep.R:68-83`)
   - *Mechanism*: Because `validatePopShares` checks `PopShares >= 0` and `abs(sum(PopShares) - 1) <= 1e-6` without clamping entries to `[0, 1]`, rounded shares like `c(1 + 5e-7, 0)` pass validation, miss the `abs(max(PopShares) - 1) < 1e-10` fallback, and evaluate `log(1 - (1 + 5e-7)) = NaN`. Conversely, shares with `0 < 1 - max(PopShares) < 1e-10` (e.g., `c(1 - 5e-11, 5e-11)`) trigger the non-log `choose(BodyN, ...)` branch at line 77, which overflows to `Inf * 0 = NaN` when `BodyN` is very large (`1e13`).
   - *Formalized in*: `ExpectedRepresentation.validatePopShares_tol_exceeds_one_domain_counterexample`.

5. **Substantive Scope Condition on `CompareRepresentation` Across Unequal Tier/Chamber Sizes ($N_1 \ne N_2$)** (`R/CompareRep.R`, `inst.tex` Sec. 3.6)
   - *Mechanism*: In `inst.tex`'s stylized mixed-system simulations, MMD and SMD tiers have equal size ($D$ seats each), where `CompareRepresentation` equals `RelativeRepresentation_1 - RelativeRepresentation_2` and has zero null expectation (`VarianceAndRelativeRep.compareRep_algebraic_and_equal_size_null_laws`). In real-world mixed legislatures or bicameral comparisons where $N_1 < N_2$, raw `CompareRepresentation` has strictly negative null expectation under identical fair random sampling (`VarianceAndRelativeRep.compareRep_unequal_bodyN_size_bias_counterexample`), motivating `RelativeRepresentation` differences when $N_1 \ne N_2$.

6. **[FIXED & VERIFIED] Tiny- & Extreme-`concentration` Numerical Instability in `ExpectedDistrictRepresentation`** (`R/DistrictRep.R`, `R/HelperFxns.R`)
   - *Legacy Defect*: `DistrictRep.R` previously computed `A_term <- PopShares^2 + alpha * (alpha0 - alpha) / (alpha0^2 * (alpha0 + 1) * D)` without cancelling `alpha0^2` (overshooting `1.0` at `concentration = 1e-160` due to IEEE-754 subnormal rounding and underflowing to `0.0 / 0.0 = NaN` at `concentration = 1e-300`), suffered `A_term - B_term + C_term` subtraction cancellation at `1e-18`, overflowed at huge `concentration` / `nDistricts`, and used `max.col`'s default `1e-5` relative tolerance for `K > 2` plurality winners.
   - *Repair & Verification*: Cancelled `alpha0` / `alpha0^2`, normalized Dirichlet mean `p_dir <- PopShares / sum(PopShares)` with `alpha0 <- concentration * sum(PopShares)`, evaluated Proposition 3 via the subtraction-free i.i.d. decomposition $(1/D)\E\|P_1 - W_1\|^2 + (1 - 1/D)\sum_k (p_k - \pi_k)^2$ (using shifted-Beta moments + subnormal-`alpha` guard for `K = 2`, and max-rescaled gamma draws + strict exact-tie plurality winners + direct district residuals `Z = P - W` for `K > 2`), and preserved full 53-bit numeric precision in `f2n`. Formalized in `DistrictAndGroupAggregation.districtAffinity_repaired_nonneg_decomposition_soundness` (alongside `districtAffinity_termA_alpha0_sq_cancellation`) and verified live in `bridge/verify_bridges.{R,py}`.
