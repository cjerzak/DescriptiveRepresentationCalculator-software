import Lean
import DescRepVerify

/-! Inspect every declaration originating in `DescRepVerify` and all `DescRepVerify.*`
submodules, including private helpers and compiler-generated terms. Reject any `unsafe`
declaration, any foundation outside `[propext, Classical.choice, Quot.sound]`, and any
missing headline theorem, non-vacuity witness, or negative-control counterexample. -/

open Lean

set_option maxHeartbeats 20000000 in
run_cmd do
  let env ← getEnv
  let allow := [``propext, ``Classical.choice, ``Quot.sound]
  let mut seen : NameSet := {}
  let mut moduleCount : Nat := 0
  let mut declCount : Nat := 0
  let mut visibleTheorems : Nat := 0
  for mod in env.header.moduleNames, data in env.header.moduleData do
    unless (`DescRepVerify).isPrefixOf mod do continue
    moduleCount := moduleCount + 1
    let mut modTheorems : Nat := 0
    for info in data.constants do
      declCount := declCount + 1
      if info.isUnsafe then
        throwError "Unexpected unsafe declaration {info.name} in {mod}"
      for dep in (← collectAxioms info.name) do
        unless allow.contains dep do
          throwError "Unexpected axiom {dep} in {info.name}"
      seen := seen.insert info.name
      if info.isTheorem && !info.name.isInternal then
        visibleTheorems := visibleTheorems + 1
        modTheorems := modTheorems + 1
    logInfo m!"{mod}   {modTheorems} noninternal theorem declarations"

  let required := [
    -- Target 1: ObservedRep.R & HelperFxns.R metrics, simplex axioms, extremizers, & boundaries
    ``DescRepVerify.MetricsAndAxioms.vertexShare_isSimplex,
    ``DescRepVerify.MetricsAndAxioms.simplex_nonempty_iff,
    ``DescRepVerify.MetricsAndAxioms.simplex_entry_bounds,
    ``DescRepVerify.MetricsAndAxioms.l1Dev_bounds_on_simplex,
    ``DescRepVerify.MetricsAndAxioms.roseRep_bounds,
    ``DescRepVerify.MetricsAndAxioms.roseRep_eq_one_iff,
    ``DescRepVerify.MetricsAndAxioms.sqRep_eq_one_iff,
    ``DescRepVerify.MetricsAndAxioms.rep_symm_and_perm_invariant,
    ``DescRepVerify.MetricsAndAxioms.roseRep_seat_shift_identity,
    ``DescRepVerify.MetricsAndAxioms.roseRep_corner_attainment_and_min,
    ``DescRepVerify.MetricsAndAxioms.roseRep_lipschitz,
    ``DescRepVerify.MetricsAndAxioms.roseRep_sqRep_comparison,
    ``DescRepVerify.MetricsAndAxioms.binary_sqRep_eq_quadratic_roseRep,
    ``DescRepVerify.MetricsAndAxioms.metrics_benchmark_witness,
    ``DescRepVerify.MetricsAndAxioms.roseRep_out_of_bounds_without_body_simplex_counterexample,
    ``DescRepVerify.MetricsAndAxioms.unmatched_dilution_and_unnamed_alignment_counterexample,
    ``DescRepVerify.MetricsAndAxioms.observedRepAligned_guard_soundness,
    -- Target 2: ExpectedRep.R closed-form Binomial/Multinomial expectations, downward bias, & limits
    ``DescRepVerify.ExpectedRepresentation.choose_mul_succ_eq,
    ``DescRepVerify.ExpectedRepresentation.binomPMF_nonneg_and_sum_eq_one,
    ``DescRepVerify.ExpectedRepresentation.binom_partial_centered_sum,
    ``DescRepVerify.ExpectedRepresentation.binom_centered_first_moment_zero,
    ``DescRepVerify.ExpectedRepresentation.floorNat_bounds,
    ``DescRepVerify.ExpectedRepresentation.binomMeanAbsDev_eq_closedForm,
    ``DescRepVerify.ExpectedRepresentation.binomMeanSqDev_eq_closedForm,
    ``DescRepVerify.ExpectedRepresentation.expectedRep_pmf_eq_closedForms,
    ``DescRepVerify.ExpectedRepresentation.expectedRose_strict_downward_bias,
    ``DescRepVerify.ExpectedRepresentation.binomMeanAbsDev_le_sqrt_var,
    ``DescRepVerify.ExpectedRepresentation.expectedRep_rate_monotonicity_and_convergence,
    ``DescRepVerify.ExpectedRepresentation.expectedRose_small_N_closed_forms,
    ``DescRepVerify.ExpectedRepresentation.expectedRep_test_benchmark_witness,
    ``DescRepVerify.ExpectedRepresentation.validatePopShares_tol_exceeds_one_domain_counterexample,
    -- Target 3: VarRep.R, RelativeRep.R, & CompareRep.R null distributions, affine laws, & size bias
    ``DescRepVerify.VarianceAndRelativeRep.relativeRepRaw_shift_invariant_and_linear,
    ``DescRepVerify.VarianceAndRelativeRep.sdRepMonte_properties,
    ``DescRepVerify.VarianceAndRelativeRep.relativeRepStd_affine_invariance_and_guard,
    ``DescRepVerify.VarianceAndRelativeRep.null_relativeRep_mean_zero_steiner_and_unit_var,
    ``DescRepVerify.VarianceAndRelativeRep.null_roseRep_bhatia_davis_variance_bound,
    ``DescRepVerify.VarianceAndRelativeRep.compareRep_algebraic_and_equal_size_null_laws,
    ``DescRepVerify.VarianceAndRelativeRep.compareRep_unequal_bodyN_size_bias_counterexample,
    -- Target 4: GroupRep.R, multi-district Jensen convexity & cancellation, & DistrictRep.R Props 1-4
    ``DescRepVerify.DistrictAndGroupAggregation.groupShortfall_zero_sum_and_reconstruction,
    ``DescRepVerify.DistrictAndGroupAggregation.groupShortfallRatio_laws,
    ``DescRepVerify.DistrictAndGroupAggregation.groupShortfall_vs_ratio_rank_reversal_witness,
    ``DescRepVerify.DistrictAndGroupAggregation.aggShare_isSimplex,
    ``DescRepVerify.DistrictAndGroupAggregation.national_roseRep_ge_weighted_district_roseRep,
    ``DescRepVerify.DistrictAndGroupAggregation.national_sqRep_exact_variance_gap_and_jensen,
    ``DescRepVerify.DistrictAndGroupAggregation.national_roseRep_eq_weighted_iff_no_sign_cancellation,
    ``DescRepVerify.DistrictAndGroupAggregation.cross_district_cancellation_strict_gap_counterexample,
    ``DescRepVerify.DistrictAndGroupAggregation.districtRandom_prop1_prop2_and_bridge,
    ``DescRepVerify.DistrictAndGroupAggregation.districtAffinity_prop3_and_prop4,
    ``DescRepVerify.DistrictAndGroupAggregation.districtAffinity_asymmetric_limit_lt_one_counterexample,
    ``DescRepVerify.DistrictAndGroupAggregation.finiteElectorate_dirichlet_multinomial_bridge,
    ``DescRepVerify.DistrictAndGroupAggregation.districtAffinity_termA_alpha0_sq_cancellation,
    ``DescRepVerify.DistrictAndGroupAggregation.districtAffinity_repaired_nonneg_decomposition_soundness,
    ``DescRepVerify.DistrictAndGroupAggregation.districtAffinity_large_D_convergence,
    ``DescRepVerify.DistrictAndGroupAggregation.finiteElectorate_large_n_convergence
  ]
  for thm in required do
    unless seen.contains thm do
      throwError "Missing required theorem {thm} in DescRepVerify audit"
  if moduleCount != 5 then
    throwError "Expected 5 DescRepVerify modules (root + 4 targets), saw {moduleCount}"
  logInfo m!"PASS  audited {declCount} declarations and {visibleTheorems} noninternal theorems across {moduleCount} DescRepVerify modules ({required.length} required headline/witness/counterexample theorems verified)."
