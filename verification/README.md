# DescriptiveRepresentationCalculator Formal Verification Suite (`DescRepVerify`)

Self-contained Lean 4 (`leanprover/lean4:v4.37.0-rc2` + Mathlib `v4.37.0-rc2`) and live R + Python exact-rational differential bridge verification suite strictly scoped to `/Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software`.

## Scope & Strict Library Boundary

This verification package verifies **only** code and mathematical specifications inside `/Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software/DescriptiveRepresentationCalculator/R/`, grounded in the companion theoretical manuscripts:
- `R/HelperFxns.R` (`f2n`, `validatePopShares`, `deriveBodyShares`, `shareDeviations`, `checkUnmatchedBodyMembers`)
- `R/ObservedRep.R` (`ObservedRepresentation` for `metric = "L1"` Rose Index and `metric = "L2"` squared-deviation index)
- `R/ExpectedRep.R` (`ExpectedRepresentation` exact Binomial/Multinomial `"L1"` De Moivre–Frame–Diaconis–Zabell closed form, log-space evaluation, and `"L2"` closed form)
- `R/VarRep.R` (`SDRepresentation` known-mean Monte Carlo residual standard deviation)
- `R/RelativeRep.R` (`RelativeRepresentation` raw and standardized representation residuals)
- `R/CompareRep.R` (`CompareRepresentation` two-body and mixed-system tier comparison)
- `R/DistrictRep.R` (`ExpectedDistrictRepresentation` Dirichlet single-member-district random-sampling and largest-group-wins affinity-voting Propositions 1–4)
- `R/GroupRep.R` (`GroupRepresentation` per-group `Shortfall` and `ShortfallRatio` diagnostics)

**Theoretical References Formalized:**
1. John Gerring, Connor T. Jerzak, and Erzen Öncel (2024), *"The Composition of Descriptive Representation,"* *American Political Science Review*, 118(2): 784–801.
2. John Gerring, Allen Hicken, Connor T. Jerzak, Robert G. Moser, and Erzen Öncel, *"Electoral Rules and Descriptive Representation: A Comprehensive View Across Multiple Identities"* (`inst.tex` Section 3.5, Section 4.4, Appendix V / `inst_appendix_derivations.tex`, and Appendix XII).

**Explicitly excluded:** External empirical data pipelines, search-enabled biographical coding agents, and optimal-transport party-cleavage indices outside `DescriptiveRepresentationCalculator/R/` are outside this suite's scope.

---

## Formalization Trust Boundary

Following the convention in `inst_appendix_derivations.tex` ("Lean Verification of the Analytical Claims"), this suite maintains an explicit boundary between discrete/algebraic objects proved directly from first principles in Lean and continuous/multivariate probabilistic moments supplied as parametric model definitions and validated empirically in the live R differential bridge:

1. **Machine-Proved from First Principles in Lean 4 (`DescRepVerify`)**:
   - All simplex geometry, Rose (`L1`) and squared-deviation (`L2`) metric axioms, minimum seat-shift identities, corner extremizers, Lipschitz bounds, and `L1`–`L2` comparison inequalities (`MetricsAndAxioms.lean`).
   - Exact discrete Binomial marginal probability mass functions (`binomPMF N j p`), from which both the De Moivre–Frame–Diaconis–Zabell `"L1"` closed form (`binomMeanAbsDev_eq_closedForm`) and `"L2"` `p(1-p)/N` closed form (`binomMeanSqDev_eq_closedForm`), log-space equivalence, strict finite-body downward bias `< 1`, `O(1/√N)` variance bounds, `ε`-`N₀` convergence to `1`, and `N = 1` Herfindahl identity are derived with zero probabilistic axioms (`ExpectedRepresentation.lean`).
   - Exact discrete-simplex (`IsSimplex w`) null expectation, Steiner known-mean optimality, unit-variance standardization, Bhatia–Davis variance bound `Var(R) ≤ E[R](1 - E[R]) ≤ 1/4`, affine invariance laws, and unequal-body-size null bias (`VarianceAndRelativeRep.lean`).
   - Exact `GroupRepresentation` decompositions, multi-district `L1` Jensen inequality, exact `L2` between-district variance-gap identity, necessary-and-sufficient sign-alignment equality characterization, exact moment reductions and `ε`-`D₀` / `ε`-`n₀` convergence proofs for `DistrictRep.R` Propositions 1–4 and the finite-electorate bridge, and the `α₀^2` cancellation vs. `0/0` underflow boundary (`DistrictAndGroupAggregation.lean`).
2. **Parametric Probabilistic Moment Inputs & Empirical Bridge Coverage (`bridge/verify_bridges.R`)**:
   - Coordinate marginalization of a joint `Multinomial(N, p)` draw into `Binomial(N, p_k)` marginals together with linearity of expectation across the `K` correlated coordinates (verified in `verify_bridges.R` via exact joint `dmultinom` enumeration over all simplex compositions).
   - Continuous `Dirichlet(α₀ p)` single-district second moment (`dirichletSecondMoment`), `Dirichlet–Multinomial` finite-electorate variance (`finiteElectorateRandomSqDev`), cross-district i.i.d. moment expansion (`districtMomentA`, `districtRandomMomentC`), and Beta/Dirichlet plurality-win probabilities and upper-tail first moments `(π_k, μ_k)` (verified in `verify_bridges.R` via independent `stats::integrate` numerical Beta quadrature for `K = 2` and independent raw `rgamma`-Dirichlet district simulation for `K = 2` and `K = 3`).

---

## Quickstart

Run the full 5-gate verification runner from any directory:

```bash
/Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software/verification/verify.sh
```

For single-threaded execution on shared multi-process machines:

```bash
LEAN_NUM_THREADS=1 /Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software/verification/verify.sh
```

For an additional standalone replay of all compiled `.olean` proof objects and transitive imports starting from an empty kernel environment:

```bash
/Users/cjerzak/Documents/DescriptiveRepresentationCalculator-software/verification/verify.sh --fresh
```

`verify.sh` executes five sequential gates:
1. **Live R + Python exact-rational differential bridge** (`bridge/verify_bridges.py` invoking `/usr/local/bin/Rscript --vanilla bridge/verify_bridges.R`), directly sourcing all 8 `.R` files in `../DescriptiveRepresentationCalculator/R/` (zero mocks) across canonical, randomized, boundary, quadrature, Dirichlet-simulation, exact-enumeration, and negative-control cases.
2. **Lean 4 compilation** (`lake build DescRepVerify` with `-DautoImplicit=false -DwarningAsError=true`).
3. **Environment-wide foundation & safety audit** (`Audit.lean`), walking `env.header.moduleNames` / `moduleData` across all 5 `DescRepVerify` modules to reject any `unsafe` declaration, enforce standard Lean foundations only (`propext`, `Classical.choice`, `Quot.sound`), and verify presence of all 54 required headline, witness, soundness, and counterexample theorems.
4. **Standalone kernel replay** (`lake env leanchecker --verbose DescRepVerify`).
5. **Completeness & zero-shortcut gate**, confirming `Audit.lean` and `leanchecker` audited every `DescRepVerify` module and scanning `DescRepVerify.lean` + `DescRepVerify/*.lean` to reject `sorry`, `admit`, `axiom`, `unsafe`, `native_decide`, and `sorryAx`.

---

## Module, Code, and Paper Map

| File | Verification Surface | R Source & Paper Targets |
|---|---|---|
| `DescRepVerify.lean` | Root library aggregator importing all 4 target submodules | All `DescriptiveRepresentationCalculator/R/*.R` |
| `DescRepVerify/MetricsAndAxioms.lean` | **Target 1**: Probability simplex `Δ_K`, Rose `L1` and squared-deviation `L2` indices, `[0, 1]` range bounds, `R = 1 ↔ p = o`, argument symmetry & `Equiv.Perm` group-relabeling invariance, minimum seat-shift identity `1 - R = ∑ max(p_k - o_k, 0)`, sharp corner evaluation `roseRep p (vertexShare i) = p_i` & global minimum `p_{i_min} ≤ roseRep p o`, `1/2`-Lipschitz continuity, `roseRep ≤ sqRep` + binary `K = 2` quadratic identity + Cauchy–Schwarz bound, repaired alignment-guard soundness (`observedRepAligned_guard_soundness`), and unvalidated-`BodyShares` / unmatched-member / legacy unnamed-`PopShares` counterexamples | `R/ObservedRep.R`, `R/HelperFxns.R`; Gerring et al. (2024), `inst.tex` Sec. 3.5 & App. XII |
| `DescRepVerify/ExpectedRepresentation.lean` | **Target 2**: Binomial marginal PMFs of multinomial sampling, first-principles telescoping proofs of the De Moivre–Frame–Diaconis–Zabell `"L1"` closed form and `"L2"` `p(1-p)/N` closed form, log-space equivalence on `(0, 1)`, **flagship finite-body downward bias theorem (`expectedRose N p < 1`)**, variance bound `E|O_{N,k} - p_k| ≤ √(p_k(1-p_k)/N)`, strict `N`-monotonicity of `"L2"` & `ε`-`N₀` convergence to `1` as `N → ∞`, `N = 1` Herfindahl identity `∑ p_k^2` & `N = 2` closed forms, and `validatePopShares` tolerance-overflow `log(1 - p_k)` domain counterexample | `R/ExpectedRep.R`, `R/HelperFxns.R`; Gerring, Jerzak, & Öncel (2024 *APSR*) |
| `DescRepVerify/VarianceAndRelativeRep.lean` | **Target 3**: Shift-invariance & `|a|`-homogeneity of `SDRepresentation`, zero-SD characterization & `NA` guard, orientation-preserving (`a < 0`) affine invariance of standardized `RelativeRepresentation`, null mean-zero (`E[RelRep] = 0`) & unit-variance (`E[Z^2] = 1`) laws, Steiner known-mean decomposition justifying `1 / nMonte` around analytical `MeanTrue`, Bhatia–Davis simplex variance bound `Var(R) ≤ E[R](1 - E[R]) ≤ 1/4`, `CompareRepresentation` cocycle laws & equal-`N` unbiasedness, and unequal-body-size `N_1 < N_2` systematic size-bias counterexample | `R/VarRep.R`, `R/RelativeRep.R`, `R/CompareRep.R`; Gerring et al. (2024 *APSR*), `inst.tex` |
| `DescRepVerify/DistrictAndGroupAggregation.lean` | **Target 4**: `GroupRepresentation` zero-sum shortfalls, index reconstructions, `ShortfallRatio` characterizations (`= 1 ↔ o_k = 0`, `= 0 ↔ o_k = p_k`), and large- vs. small-minority rank-reversal witness; multi-district weighted aggregation `L1` Jensen inequality, exact `L2` between-district variance-gap identity, **iff sign-alignment equality characterization**, and 2-district SMD cancellation counterexample; `ExpectedDistrictRepresentation` Propositions 1–4 (including exact `(α₀ / (α₀ + 1))` concentration bridge to single-body `ExpectedRepresentation`, `α₀^2` cancellation vs. legacy `0/0` underflow boundary, subtraction-free repaired affinity decomposition soundness `districtAffinity_repaired_nonneg_decomposition_soundness`, and `ε`-`D₀` convergence), asymmetric affinity non-convergence counterexample, and finite-electorate Dirichlet–multinomial bridge + `ε`-`n₀` convergence | `R/DistrictRep.R`, `R/GroupRep.R`; `inst.tex` Sec. 3.5, Sec. 4.4, & `inst_appendix_derivations.tex` |
| `Audit.lean` | Environment-wide constant, axiom, `unsafe`, module-count, and 54-theorem completeness inspector | All `DescRepVerify` modules |
| `bridge/verify_bridges.R` & `bridge/verify_bridges.py` | Live R execution of `DescriptiveRepresentationCalculator/R/*.R` cross-checked against Python exact `fractions.Fraction` arithmetic, numerical Beta quadrature, and raw Dirichlet simulation | `DescriptiveRepresentationCalculator/R/*.R` |

See [`RESULTS.md`](./RESULTS.md) for the complete theorem inventory, trust-boundary specification, negative-control outcomes, bridge diagnostics, and paper-vs-code boundary findings.
