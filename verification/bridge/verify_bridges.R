# Live R Differential Bridge for DescRepVerify
# Directly sources all 8 real R source files in DescriptiveRepresentationCalculator/R/
# (zero mocks) and tests exact mathematical agreement against every theorem, witness,
# and negative-control counterexample proved in DescRepVerify/*.lean.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_dir <- if (length(file_arg) > 0) {
  dirname(normalizePath(sub("^--file=", "", file_arg[1])))
} else {
  getwd()
}
r_pkg_dir <- normalizePath(file.path(script_dir, "..", "..", "DescriptiveRepresentationCalculator", "R"))

expected_r_files <- c(
  "HelperFxns.R", "ObservedRep.R", "ExpectedRep.R", "VarRep.R",
  "RelativeRep.R", "CompareRep.R", "DistrictRep.R", "GroupRep.R"
)
for (fname in expected_r_files) {
  fpath <- file.path(r_pkg_dir, fname)
  if (!file.exists(fpath)) {
    stop(sprintf("Missing expected R source file: %s", fpath))
  }
  source(fpath, local = FALSE)
}

check_count <- 0L
assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) {
    stop(sprintf("BRIDGE ASSERTION FAILED: %s", msg), call. = FALSE)
  }
  check_count <<- check_count + 1L
}

assert_close <- function(actual, expected, tol = 1e-11, msg = "") {
  diff <- max(abs(actual - expected))
  if (!is.finite(diff) || diff > tol) {
    stop(sprintf(
      "BRIDGE NUMERICAL MISMATCH (%s): max |actual - expected| = %.3e > %.3e (actual=%s, expected=%s)",
      msg, diff, tol, paste(signif(actual, 12), collapse = ","),
      paste(signif(expected, 12), collapse = ",")
    ), call. = FALSE)
  }
  check_count <<- check_count + 1L
}

set.seed(20261226L)

# ==============================================================================
# Suite 1: MetricsAndAxioms.lean vs ObservedRep.R & HelperFxns.R
# ==============================================================================
body_chars <- c("A", "B", "A", "A", "A", "A", "A", "A", "A")
pop_bench <- c("A" = 4 / 5, "B" = 1 / 5)

obs_l1_bench <- ObservedRepresentation(BodyMemberCharacteristics = body_chars,
                                       PopShares = pop_bench, metric = "L1")
obs_l2_bench <- ObservedRepresentation(BodyMemberCharacteristics = body_chars,
                                       PopShares = pop_bench, metric = "L2")
assert_close(obs_l1_bench, 41 / 45, 1e-14, "metrics_benchmark_witness L1 = 41/45")
assert_close(obs_l2_bench, 2009 / 2025, 1e-14, "metrics_benchmark_witness L2 = 2009/2025")
assert_true(obs_l1_bench < obs_l2_bench, "metrics_benchmark_witness L1 < L2")

# Randomized simplex trials across K in {2, 3, 5, 8}
for (K in c(2L, 3L, 5L, 8L)) {
  nms <- paste0("G", seq_len(K))
  for (trial in seq_len(20L)) {
    p <- rexp(K); p <- p / sum(p); names(p) <- nms
    o <- rexp(K); o <- o / sum(o); names(o) <- nms
    if (trial == 1L) {
      # include boundary zero shares
      p[K] <- 0; p <- p / sum(p); names(p) <- nms
    }

    r_l1 <- ObservedRepresentation(PopShares = p, BodyShares = o, metric = "L1")
    r_l2 <- ObservedRepresentation(PopShares = p, BodyShares = o, metric = "L2")
    r_l1_sym <- ObservedRepresentation(PopShares = o, BodyShares = p, metric = "L1")
    perm <- sample.int(K)
    r_l1_perm <- ObservedRepresentation(PopShares = p[perm], BodyShares = o[perm], metric = "L1")
    r_l2_perm <- ObservedRepresentation(PopShares = p[perm], BodyShares = o[perm], metric = "L2")

    assert_true(r_l1 >= -1e-14 && r_l1 <= 1 + 1e-14, "roseRep_bounds in [0, 1]")
    assert_close(r_l1, r_l1_sym, 1e-14, "rep_symm_and_perm_invariant symmetry")
    assert_close(r_l1, r_l1_perm, 1e-14, "rep_symm_and_perm_invariant L1 perm")
    assert_close(r_l2, r_l2_perm, 1e-14, "rep_symm_and_perm_invariant L2 perm")
    assert_close(ObservedRepresentation(PopShares = p, BodyShares = p, metric = "L1"),
                 1.0, 1e-14, "roseRep_eq_one_iff")
    assert_close(ObservedRepresentation(PopShares = p, BodyShares = p, metric = "L2"),
                 1.0, 1e-14, "sqRep_eq_one_iff")

    # Seat-shift total-variation identity
    assert_close(1 - r_l1, sum(pmax(p - o, 0)), 1e-14, "roseRep_seat_shift_identity shortfall")
    assert_close(1 - r_l1, sum(pmax(o - p, 0)), 1e-14, "roseRep_seat_shift_identity surplus")

    # Corner attainment & global minimum over simplex
    i_min <- which.min(p)
    e_min <- rep(0, K); e_min[i_min] <- 1; names(e_min) <- nms
    r_corner <- ObservedRepresentation(PopShares = p, BodyShares = e_min, metric = "L1")
    assert_close(r_corner, unname(p[i_min]), 1e-14, "roseRep_corner_attainment_and_min attainment")
    assert_true(r_l1 + 1e-14 >= unname(p[i_min]), "roseRep_corner_attainment_and_min lower bound")

    # L1 <= L2, Cauchy-Schwarz, and binary quadratic identity
    assert_true(r_l1 <= r_l2 + 1e-14, "roseRep_sqRep_comparison L1 <= L2")
    l1_dev <- sum(abs(p - o))
    l2_dev <- sum((p - o)^2)
    assert_true(l1_dev^2 <= K * l2_dev + 1e-13, "roseRep_sqRep_comparison Cauchy-Schwarz")
    if (K == 2L) {
      assert_close(r_l2, 1 - (1 - r_l1)^2, 1e-14, "binary_sqRep_eq_quadratic_roseRep")
    }

    # 1/2-Lipschitz perturbation check
    p2 <- rexp(K); p2 <- p2 / sum(p2); names(p2) <- nms
    o2 <- rexp(K); o2 <- o2 / sum(o2); names(o2) <- nms
    r2_l1 <- ObservedRepresentation(PopShares = p2, BodyShares = o2, metric = "L1")
    assert_true(
      abs(r_l1 - r2_l1) <= 0.5 * (sum(abs(p - p2)) + sum(abs(o - o2))) + 1e-14,
      "roseRep_lipschitz"
    )
  }
}

# Negative controls in MetricsAndAxioms.lean
neg1_l1 <- ObservedRepresentation(PopShares = c("A" = 1, "B" = 0),
                                  BodyShares = c("A" = 0, "B" = 3), metric = "L1")
neg1_l2 <- ObservedRepresentation(PopShares = c("A" = 1, "B" = 0),
                                  BodyShares = c("A" = 0, "B" = 3), metric = "L2")
assert_close(neg1_l1, -1.0, 1e-14, "roseRep_out_of_bounds_without_body_simplex_counterexample L1 = -1")
assert_close(neg1_l2, -4.0, 1e-14, "roseRep_out_of_bounds_without_body_simplex_counterexample L2 = -4 < L1")

neg2_diluted <- suppressWarnings(
  ObservedRepresentation(BodyMemberCharacteristics = c("A", "X"),
                         PopShares = c("A" = 0.5, "B" = 0.5))
)
neg2_renorm <- ObservedRepresentation(BodyMemberCharacteristics = c("A"),
                                      PopShares = c("A" = 0.5, "B" = 0.5))
assert_close(neg2_diluted, 0.75, 1e-14, "unmatched_dilution score = 3/4")
assert_close(neg2_renorm, 0.50, 1e-14, "matched renormalization score = 1/2")

# Repaired alignment guard (observedRepAligned_guard_soundness vs legacy empty-sum counterexample)
assert_warn_na <- function(expr_fn, msg) {
  warned <- FALSE
  val <- withCallingHandlers(expr_fn(), warning = function(w) {
    warned <<- grepl("could not be aligned", conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  assert_true(warned && is.na(val), msg)
  invisible(val)
}

repaired_unnamed_obs <- assert_warn_na(
  function() ObservedRepresentation(BodyMemberCharacteristics = c("A", "A"),
                                    PopShares = c(0.5, 0.5)),
  "ObservedRepresentation warns and returns NA on unnamed PopShares"
)
repaired_unnamed_grp <- assert_warn_na(
  function() GroupRepresentation(BodyMemberCharacteristics = c("A", "A"),
                                 PopShares = c(0.5, 0.5)),
  "GroupRepresentation warns and returns NA on unnamed PopShares"
)
assert_warn_na(
  function() ObservedRepresentation(BodyMemberCharacteristics = c("A", "B"),
                                    PopShares = c("A" = 0.5, 0.5)),
  "ObservedRepresentation warns and returns NA on partially named PopShares"
)
assert_warn_na(
  function() RelativeRepresentation(BodyMemberCharacteristics = c("A", "B"),
                                    PopShares = c(0.5, 0.5)),
  "RelativeRepresentation propagates warning + NA on unnamed PopShares"
)
assert_warn_na(
  function() CompareRepresentation(BodyMemberCharacteristics1 = c("A", "A"),
                                   BodyMemberCharacteristics2 = c("B", "B"),
                                   PopShares = c(0.5, 0.5)),
  "CompareRepresentation propagates warning + NA on unnamed PopShares"
)
assert_warn_na(
  function() ObservedRepresentation(PopShares = c("A" = 0.8, "B" = 0.2),
                                    BodyShares = setNames(c(0.8, 0.2), c(NA_character_, NA_character_))),
  "ObservedRepresentation rejects all-NA BodyShares names"
)
assert_warn_na(
  function() ObservedRepresentation(PopShares = c("A" = 0.5, "B" = 0.5),
                                    BodyShares = c("A" = 0.25, "B" = 0.25, "C" = 0.5)),
  "ObservedRepresentation rejects mismatched named BodyShares keys"
)
# Explicit negative-control contrast: legacy unguarded empty-sum formula evaluated to 1.0
legacy_empty_sum <- -0.5 * sum(numeric(0)) + 1.0
assert_close(legacy_empty_sum, 1.0, 1e-14, "legacy unguarded empty-sum contrast = 1")

# ==============================================================================
# Suite 2: ExpectedRepresentation.lean vs ExpectedRep.R
# ==============================================================================
assert_close(
  ExpectedRepresentation(PopShares = pop_bench, BodyN = 9L, metric = "L1"),
  8717049 / 9765625, 1e-13, "expectedRep_test_benchmark_witness L1 = 8717049/9765625"
)
assert_close(
  ExpectedRepresentation(PopShares = pop_bench, BodyN = 9L, metric = "L2"),
  221 / 225, 1e-14, "expectedRep_test_benchmark_witness L2 = 221/225"
)

# Exact Binomial PMF sum vs ExpectedRepresentation closed form across configurations
pmf_expected_rep <- function(p, N, metric = "L1") {
  j <- 0:N
  devs <- vapply(p, function(pk) {
    probs <- dbinom(j, size = N, prob = pk)
    if (metric == "L1") sum(abs(j / N - pk) * probs) else sum((j / N - pk)^2 * probs)
  }, numeric(1))
  1 - 0.5 * sum(devs)
}

test_pops <- list(
  c(0.5, 0.5),
  c(0.8, 0.2),
  c(0.25, 0.50, 0.25),
  c(0.5, 0.5, 0.0),
  c(1.0, 0.0),
  c(0.1, 0.2, 0.3, 0.4),
  c(1 / 7, 2 / 7, 4 / 7)
)
for (p in test_pops) {
  # Small-N = 1 Herfindahl identity
  assert_close(ExpectedRepresentation(PopShares = p, BodyN = 1L, metric = "L1"),
               sum(p^2), 1e-13, "expectedRose_small_N_closed_forms N=1 Herfindahl")
  assert_close(ExpectedRepresentation(PopShares = p, BodyN = 1L, metric = "L2"),
               (1 + sum(p^2)) / 2, 1e-13, "expectedSq N=1 closed form")

  for (N in c(1L, 2L, 9L, 25L, 80L)) {
    e_l1 <- ExpectedRepresentation(PopShares = p, BodyN = N, metric = "L1")
    e_l2 <- ExpectedRepresentation(PopShares = p, BodyN = N, metric = "L2")
    assert_close(e_l1, pmf_expected_rep(p, N, "L1"), 1e-12, "binomMeanAbsDev_eq_closedForm")
    assert_close(e_l2, pmf_expected_rep(p, N, "L2"), 1e-12, "binomMeanSqDev_eq_closedForm")

    # Variance lower bound 1 - 0.5 * sum(sqrt(p*(1-p)/N)) <= expectedRose
    lb <- 1 - 0.5 * sum(sqrt(p * (1 - p) / N))
    assert_true(e_l1 + 1e-13 >= lb && e_l1 <= 1 + 1e-13,
                "expectedRep_rate_monotonicity_and_convergence lower/upper bound")

    if (any(p > 0 & p < 1)) {
      assert_true(e_l1 < 1 - 1e-14 && e_l2 < 1 - 1e-14, "expectedRose_strict_downward_bias")
      e_l2_next <- ExpectedRepresentation(PopShares = p, BodyN = N + 5L, metric = "L2")
      assert_true(e_l2 < e_l2_next, "expectedSq strict N-monotonicity")
    } else {
      assert_close(e_l1, 1.0, 1e-14, "expectedRose vertex = 1")
    }
  }
}
assert_close(ExpectedRepresentation(PopShares = c(0.5, 0.5), BodyN = 2L, metric = "L1"),
             0.75, 1e-14, "expectedRose N=2 binary symmetric = 3/4")

# Negative control: validatePopShares tol=1e-6 admits p_1 = 1 + 5e-7 > 1 causing log(1 - p_1) = NaN
tol_leak_val <- suppressWarnings(
  ExpectedRepresentation(PopShares = c(1 + 5e-7, 0), BodyN = 10L, metric = "L1")
)
assert_true(is.nan(tol_leak_val), "validatePopShares_tol_exceeds_one_domain_counterexample produces NaN")

# ==============================================================================
# Suite 3: VarianceAndRelativeRep.lean vs VarRep.R, RelativeRep.R, CompareRep.R
# ==============================================================================
# Direct RelativeRepresentation(..., standardize = FALSE) across default & custom (a, b) and metrics
rel_raw_l1 <- RelativeRepresentation(body_chars, pop_bench, a = -0.5, b = 1,
                                     standardize = FALSE, metric = "L1")
rel_raw_l2 <- RelativeRepresentation(body_chars, pop_bench, a = -0.5, b = 1,
                                     standardize = FALSE, metric = "L2")
rel_raw_pct <- RelativeRepresentation(body_chars, pop_bench, a = -50, b = 100,
                                      standardize = FALSE, metric = "L1")
rel_raw_pos_a <- RelativeRepresentation(body_chars, pop_bench, a = 2, b = -17,
                                        standardize = FALSE, metric = "L1")
exp_l1_bench <- ExpectedRepresentation(PopShares = pop_bench, BodyN = 9L, metric = "L1")
exp_l2_bench <- ExpectedRepresentation(PopShares = pop_bench, BodyN = 9L, metric = "L2")
assert_close(rel_raw_l1, obs_l1_bench - exp_l1_bench, 1e-14,
             "RelativeRepresentation standardize=FALSE L1 == ObsRep - ExpRep")
assert_close(rel_raw_l2, obs_l2_bench - exp_l2_bench, 1e-14,
             "RelativeRepresentation standardize=FALSE L2 == ObsRep - ExpRep")
assert_close(rel_raw_pct, 100 * rel_raw_l1, 1e-12,
             "relativeRepRaw_shift_invariant_and_linear (-50, 100) scaling & b-invariance")
assert_close(rel_raw_pos_a, -4 * rel_raw_l1, 1e-13,
             "relativeRepRaw_shift_invariant_and_linear (2, -17) linearity & b-invariance")

set.seed(777L)
sd_default <- SDRepresentation(PopShares = pop_bench, BodyN = 12L, a = -0.5, b = 1, nMonte = 5000L)
set.seed(777L)
sd_pct <- SDRepresentation(PopShares = pop_bench, BodyN = 12L, a = -50, b = 100, nMonte = 5000L)
assert_close(sd_pct, 100 * sd_default, 1e-12, "sdRepMonte_properties |a|-homogeneity & b-invariance")

set.seed(888L)
z_default <- RelativeRepresentation(body_chars, pop_bench, a = -0.5, b = 1,
                                    standardize = TRUE, nMonte = 5000L)
set.seed(888L)
z_pct <- RelativeRepresentation(body_chars, pop_bench, a = -50, b = 100,
                                standardize = TRUE, nMonte = 5000L)
assert_close(z_default, z_pct, 1e-12, "relativeRepStd_affine_invariance_and_guard scale invariance")

# Zero-SD guard (K = 1 and degenerate vertex)
z_zero <- suppressWarnings(
  RelativeRepresentation(c("A", "A", "A"), c("A" = 1.0), standardize = TRUE, nMonte = 200L)
)
assert_true(is.na(z_zero), "relativeRepStd zero-SD guard returns NA")

# Exact multinomial enumeration for K = 3, N = 6 verifying null mean 0, unit variance, & Bhatia-Davis
p3 <- c("A" = 0.25, "B" = 0.50, "C" = 0.25)
N_enum <- 6L
w_list <- numeric(0)
r_list <- numeric(0)
for (n1 in 0:N_enum) {
  for (n2 in 0:(N_enum - n1)) {
    n3 <- N_enum - n1 - n2
    w_list_val <- dmultinom(c(n1, n2, n3), prob = p3)
    o_vec <- c("A" = n1, "B" = n2, "C" = n3) / N_enum
    w_list <- c(w_list, w_list_val)
    r_list <- c(r_list, ObservedRepresentation(PopShares = p3, BodyShares = o_vec, metric = "L1"))
  }
}
exp_p3 <- ExpectedRepresentation(PopShares = p3, BodyN = N_enum, metric = "L1")
assert_close(sum(w_list), 1.0, 1e-14, "multinomial weights sum to 1")
assert_close(sum(w_list * r_list), exp_p3, 1e-13, "multinomial E[Rose] == ExpectedRepresentation")
assert_close(sum(w_list * (r_list - exp_p3)), 0.0, 1e-14, "null E[RelRep] == 0")
var_exact <- sum(w_list * (r_list - exp_p3)^2)
z_exact <- (r_list - exp_p3) / sqrt(var_exact)
assert_close(sum(w_list * z_exact^2), 1.0, 1e-14, "null E[Z^2] == 1")
assert_true(var_exact <= exp_p3 * (1 - exp_p3) + 1e-14 && exp_p3 * (1 - exp_p3) <= 0.25 + 1e-14,
            "null_roseRep_bhatia_davis_variance_bound")

# CompareRepresentation algebraic laws & unequal-body-size negative control
b1 <- c("A", "B", "A", "A")
b2 <- body_chars
b3 <- c("B", "B", "A", "A", "B")
c12 <- CompareRepresentation(b1, b2, pop_bench)
c21 <- CompareRepresentation(b2, b1, pop_bench)
c23 <- CompareRepresentation(b2, b3, pop_bench)
c13 <- CompareRepresentation(b1, b3, pop_bench)
assert_close(CompareRepresentation(b1, b1, pop_bench), 0.0, 1e-14, "compareRep self-zero")
assert_close(c12, -c21, 1e-14, "compareRep antisymmetry")
assert_close(c13, c12 + c23, 1e-14, "compareRep 3-body cocycle transitivity")

# Negative control: unequal body sizes N1 = 1 vs N2 = 2 under fair random sampling from c(0.5, 0.5)
p_sym2 <- c("A" = 0.5, "B" = 0.5)
null_bias_l1 <- ExpectedRepresentation(p_sym2, BodyN = 1L, metric = "L1") -
  ExpectedRepresentation(p_sym2, BodyN = 2L, metric = "L1")
null_bias_l2 <- ExpectedRepresentation(p3, BodyN = 3L, metric = "L2") -
  ExpectedRepresentation(p3, BodyN = 30L, metric = "L2")
assert_close(null_bias_l1, -0.25, 1e-14, "compareRep_unequal_bodyN_size_bias_counterexample L1 = -1/4")
assert_true(null_bias_l2 < -0.05, "compareRep_unequal_bodyN_size_bias_counterexample L2 < 0")

# ==============================================================================
# Suite 4: DistrictAndGroupAggregation.lean vs GroupRep.R & DistrictRep.R
# ==============================================================================
gr_bench <- GroupRepresentation(BodyMemberCharacteristics = body_chars, PopShares = pop_bench)
assert_close(sum(gr_bench$Shortfall), 0.0, 1e-14, "groupShortfall_zero_sum")
assert_close(1 - 0.5 * sum(abs(gr_bench$Shortfall)), obs_l1_bench, 1e-14,
             "groupShortfall reconstructs roseRep")
assert_close(sum(pmax(gr_bench$Shortfall, 0)), 1 - obs_l1_bench, 1e-14,
             "groupShortfall positive part == 1 - roseRep")
assert_close(1 - 0.5 * sum(gr_bench$Shortfall^2), obs_l2_bench, 1e-14,
             "groupShortfall reconstructs sqRep")
assert_close(sum(gr_bench$PopShare * gr_bench$ShortfallRatio), 0.0, 1e-14,
             "groupShortfallRatio weighted sum == 0")

# Rank-reversal witness between Shortfall and ShortfallRatio
gr_rev <- GroupRepresentation(
  PopShares = c("LargeMin" = 0.40, "SmallMin" = 0.05, "Maj" = 0.55),
  BodyShares = c("LargeMin" = 0.20, "SmallMin" = 0.01, "Maj" = 0.79)
)
assert_true(gr_rev$Shortfall[2] < gr_rev$Shortfall[1] &&
              gr_rev$ShortfallRatio[1] < gr_rev$ShortfallRatio[2],
            "groupShortfall_vs_ratio_rank_reversal_witness")

# Multi-district weighted aggregation convexity (L1 Jensen, L2 exact variance gap, sign-alignment iff)
for (trial in seq_len(25L)) {
  D <- 5L; K <- 4L; nms <- paste0("G", seq_len(K))
  w <- rexp(D); w <- w / sum(w)
  p_mat <- matrix(rexp(D * K), nrow = D, ncol = K)
  p_mat <- p_mat / rowSums(p_mat); colnames(p_mat) <- nms
  o_mat <- matrix(rexp(D * K), nrow = D, ncol = K)
  o_mat <- o_mat / rowSums(o_mat); colnames(o_mat) <- nms

  p_agg <- as.numeric(t(w) %*% p_mat); names(p_agg) <- nms
  o_agg <- as.numeric(t(w) %*% o_mat); names(o_agg) <- nms

  dist_l1 <- vapply(seq_len(D), function(d) {
    ObservedRepresentation(PopShares = p_mat[d, ], BodyShares = o_mat[d, ], metric = "L1")
  }, numeric(1))
  dist_l2 <- vapply(seq_len(D), function(d) {
    ObservedRepresentation(PopShares = p_mat[d, ], BodyShares = o_mat[d, ], metric = "L2")
  }, numeric(1))
  nat_l1 <- ObservedRepresentation(PopShares = p_agg, BodyShares = o_agg, metric = "L1")
  nat_l2 <- ObservedRepresentation(PopShares = p_agg, BodyShares = o_agg, metric = "L2")

  assert_true(nat_l1 + 1e-13 >= sum(w * dist_l1), "national_roseRep_ge_weighted_district_roseRep")
  delta_mat <- p_mat - o_mat
  delta_agg <- matrix(p_agg - o_agg, nrow = D, ncol = K, byrow = TRUE)
  expected_l2_gap <- 0.5 * sum(colSums(w * (delta_mat - delta_agg)^2))
  assert_close(nat_l2 - sum(w * dist_l2), expected_l2_gap, 1e-13,
               "national_sqRep_exact_variance_gap_and_jensen")
}

# Sign-aligned equality check vs 2-district SMD cancellation counterexample
p_canc <- c("A" = 0.5, "B" = 0.5)
r_d1 <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 1, "B" = 0))
r_d2 <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 0, "B" = 1))
r_nat_canc <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 0.5, "B" = 0.5))
assert_close(0.5 * r_d1 + 0.5 * r_d2, 0.5, 1e-14, "cross_district_cancellation district avg = 1/2")
assert_close(r_nat_canc, 1.0, 1e-14, "cross_district_cancellation national = 1")

r_aligned_1 <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 0.8, "B" = 0.2))
r_aligned_2 <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 0.6, "B" = 0.4))
r_aligned_nat <- ObservedRepresentation(PopShares = p_canc, BodyShares = c("A" = 0.7, "B" = 0.3))
assert_close(r_aligned_nat, 0.5 * r_aligned_1 + 0.5 * r_aligned_2, 1e-14,
             "national_roseRep_eq_weighted_iff_no_sign_cancellation equality when signs align")

# ExpectedDistrictRepresentation Propositions 1-4
for (conc in c(0.5, 2.0, 10.0)) {
  for (D in c(1L, 10L, 75L)) {
    ed_rand <- ExpectedDistrictRepresentation(PopShares = p3, concentration = conc,
                                              nDistricts = D, selectionRule = "random")
    e_single_l2 <- ExpectedRepresentation(PopShares = p3, BodyN = D, metric = "L2")
    bridge_formula <- 1 - (conc / (conc + 1)) * (1 - e_single_l2)
    assert_close(ed_rand, bridge_formula, 1e-14, "districtRandom_prop1_prop2_and_bridge exact bridge")
    assert_true(e_single_l2 < ed_rand && ed_rand < 1, "districtRandom between single-body L2 and 1")
    assert_true(ed_rand >= 1 - 1 / (2 * D) - 1e-14, "districtRandom Proposition 2 O(1/D) bound")
  }
  assert_close(
    ExpectedDistrictRepresentation(PopShares = p3, concentration = conc,
                                   nDistricts = Inf, selectionRule = "random"),
    1.0, 1e-14, "districtRandom D=Inf limit = 1"
  )
}

# Propositions 3 & 4 (K = 2 exact Beta closed form)
p_aff <- c(0.3, 0.7); conc_aff <- 4.0; D_aff <- 12L
alpha_aff <- conc_aff * p_aff
pi_aff <- 1 - pbeta(0.5, alpha_aff, rev(alpha_aff))
mu_aff <- p_aff * (1 - pbeta(0.5, alpha_aff + 1, rev(alpha_aff)))
ed_aff_fin <- ExpectedDistrictRepresentation(PopShares = p_aff, concentration = conc_aff,
                                             nDistricts = D_aff, selectionRule = "affinity")
ed_aff_inf <- ExpectedDistrictRepresentation(PopShares = p_aff, concentration = conc_aff,
                                             nDistricts = Inf, selectionRule = "affinity")
diag_resid <- sum(p_aff * (1 - p_aff) / (conc_aff + 1) -
                    2 * (mu_aff - p_aff * pi_aff) + pi_aff * (1 - pi_aff))
assert_close(ed_aff_fin, ed_aff_inf - diag_resid / (2 * D_aff), 1e-14,
             "districtAffinity_prop3_and_prop4 exact 1/(2D) decomposition")
assert_true(ed_aff_inf < 1 - 1e-6,
            "districtAffinity_asymmetric_limit_lt_one_counterexample < 1")
assert_close(
  ExpectedDistrictRepresentation(PopShares = c(0.5, 0.5), concentration = 4.0,
                                 nDistricts = Inf, selectionRule = "affinity"),
  1.0, 1e-14, "districtAffinity symmetric K=2 limit = 1"
)

# Independent K = 2 Beta numerical quadrature oracle (independent of stats::pbeta)
quad_pi <- c(
  stats::integrate(function(x) dbeta(x, alpha_aff[1], alpha_aff[2]), 0.5, 1,
                   rel.tol = 1e-12)$value,
  stats::integrate(function(x) dbeta(x, alpha_aff[2], alpha_aff[1]), 0.5, 1,
                   rel.tol = 1e-12)$value
)
quad_mu <- c(
  stats::integrate(function(x) x * dbeta(x, alpha_aff[1], alpha_aff[2]), 0.5, 1,
                   rel.tol = 1e-12)$value,
  stats::integrate(function(x) x * dbeta(x, alpha_aff[2], alpha_aff[1]), 0.5, 1,
                   rel.tol = 1e-12)$value
)
assert_close(quad_pi, pi_aff, 1e-10, "K=2 Beta numerical quadrature pi vs pbeta")
assert_close(quad_mu, mu_aff, 1e-10, "K=2 Beta numerical quadrature mu vs shifted-Beta identity")
quad_inf <- 1 - 0.5 * sum((p_aff - quad_pi)^2)
quad_A <- p_aff^2 + p_aff * (1 - p_aff) / ((conc_aff + 1) * D_aff)
quad_B <- 2 * quad_mu / D_aff + 2 * (D_aff - 1) * p_aff * quad_pi / D_aff
quad_C <- quad_pi / D_aff + (D_aff - 1) * quad_pi^2 / D_aff
quad_fin <- 1 - 0.5 * sum(quad_A - quad_B + quad_C)
assert_close(ed_aff_inf, quad_inf, 1e-10,
             "ExpectedDistrictRepresentation K=2 affinity D=Inf vs independent Beta quadrature")
assert_close(ed_aff_fin, quad_fin, 1e-10,
             "ExpectedDistrictRepresentation K=2 affinity finite D vs independent Beta quadrature")

# Independent raw Dirichlet-district Monte Carlo simulator (K = 2 and K = 3, random & affinity)
simulate_raw_dirichlet_districts <- function(p, conc, D, rule, n_sim) {
  K <- length(p)
  alpha <- conc * p
  mean(replicate(n_sim, {
    g_draws <- matrix(rgamma(D * K, shape = rep(alpha, each = D)), nrow = D, ncol = K)
    P <- g_draws / rowSums(g_draws)
    if (rule == "random") {
      winners <- vapply(seq_len(D), function(d) sample.int(K, 1L, prob = P[d, ]), integer(1))
    } else {
      winners <- max.col(P, ties.method = "first")
    }
    G <- tabulate(winners, nbins = K) / D
    1 - 0.5 * sum((colMeans(P) - G)^2)
  }))
}

set.seed(202601L)
sim_k2_rand <- simulate_raw_dirichlet_districts(p_aff, conc_aff, D_aff, "random", 4000L)
assert_close(
  ExpectedDistrictRepresentation(p_aff, conc_aff, D_aff, selectionRule = "random"),
  sim_k2_rand, 4e-3, "K=2 random finite D vs raw Dirichlet-district simulator"
)

set.seed(202602L)
sim_k2_aff <- simulate_raw_dirichlet_districts(p_aff, conc_aff, D_aff, "affinity", 4000L)
assert_close(ed_aff_fin, sim_k2_aff, 4e-3,
             "K=2 affinity finite D vs raw Dirichlet-district simulator")

# K > 2 (K = 3 asymmetric and symmetric, finite D and D = Inf)
p_k3_asym <- c(0.2, 0.3, 0.5); conc_k3 <- 5.0; D_k3 <- 15L
set.seed(202603L)
sim_k3_rand <- simulate_raw_dirichlet_districts(p_k3_asym, conc_k3, D_k3, "random", 4000L)
assert_close(
  ExpectedDistrictRepresentation(p_k3_asym, conc_k3, D_k3, selectionRule = "random"),
  sim_k3_rand, 4e-3, "K=3 asymmetric random finite D vs raw Dirichlet-district simulator"
)

set.seed(202604L)
sim_k3_aff_fin <- simulate_raw_dirichlet_districts(p_k3_asym, conc_k3, D_k3, "affinity", 4000L)
set.seed(202605L)
ed_k3_aff_fin <- ExpectedDistrictRepresentation(p_k3_asym, conc_k3, D_k3,
                                                selectionRule = "affinity", nMonte = 60000L)
assert_close(ed_k3_aff_fin, sim_k3_aff_fin, 4e-3,
             "K=3 asymmetric affinity finite D vs raw Dirichlet-district simulator")

# Independent K = 3 D = Inf oracle from fresh 80,000 single-district Dirichlet plurality draws
set.seed(202606L)
indep_g3 <- matrix(rgamma(80000L * 3L, shape = rep(conc_k3 * p_k3_asym, each = 80000L)),
                   nrow = 80000L, ncol = 3L)
indep_P3 <- indep_g3 / rowSums(indep_g3)
indep_pi3 <- tabulate(max.col(indep_P3, ties.method = "first"), nbins = 3L) / 80000L
indep_k3_inf <- 1 - 0.5 * sum((p_k3_asym - indep_pi3)^2)
set.seed(202607L)
ed_k3_aff_inf <- ExpectedDistrictRepresentation(p_k3_asym, conc_k3, Inf,
                                                selectionRule = "affinity", nMonte = 80000L)
assert_close(ed_k3_aff_inf, indep_k3_inf, 3e-3,
             "K=3 asymmetric affinity D=Inf vs independent Dirichlet plurality oracle")
assert_true(ed_k3_aff_inf < 1 - 0.01,
            "K=3 asymmetric affinity D=Inf strictly below 1")

# K = 3 symmetric groups c(1, 1, 1)/3
p_k3_sym <- c(1, 1, 1) / 3
set.seed(202608L)
sim_k3_sym_fin <- simulate_raw_dirichlet_districts(p_k3_sym, 6.0, D_k3, "affinity", 4000L)
set.seed(202609L)
ed_k3_sym_fin <- ExpectedDistrictRepresentation(p_k3_sym, 6.0, D_k3,
                                                selectionRule = "affinity", nMonte = 60000L)
assert_close(ed_k3_sym_fin, sim_k3_sym_fin, 4e-3,
             "K=3 symmetric affinity finite D vs raw Dirichlet-district simulator")
set.seed(202610L)
ed_k3_sym_inf <- ExpectedDistrictRepresentation(p_k3_sym, 6.0, Inf,
                                                selectionRule = "affinity", nMonte = 80000L)
assert_close(ed_k3_sym_inf, 1.0, 1e-3,
             "K=3 symmetric affinity D=Inf converges to 1")

# K = 1 single-group boundary (DistrictRep.R:136)
assert_close(
  ExpectedDistrictRepresentation(PopShares = c(1), concentration = 2.0,
                                 nDistricts = 10L, selectionRule = "random"),
  1.0, 1e-14, "K=1 ExpectedDistrictRepresentation random = 1"
)
assert_close(
  ExpectedDistrictRepresentation(PopShares = c(1), concentration = 2.0,
                                 nDistricts = 10L, selectionRule = "affinity", a = -2, b = 5),
  5.0, 1e-14, "K=1 ExpectedDistrictRepresentation affinity custom (a, b) = b"
)

# Repaired tiny- & extreme-concentration behavior in DistrictRep.R
# (districtAffinity_repaired_nonneg_decomposition_soundness & districtAffinity_termA_alpha0_sq_cancellation)
repaired_conc160_d5 <- ExpectedDistrictRepresentation(p_aff, concentration = 1e-160,
                                                      nDistricts = 5L, selectionRule = "affinity")
repaired_conc160_d10 <- ExpectedDistrictRepresentation(p_aff, concentration = 1e-160,
                                                       nDistricts = 10L, selectionRule = "affinity")
assert_true(is.finite(repaired_conc160_d5) && repaired_conc160_d5 <= 1.0,
            "Repaired DistrictRep.R concentration=1e-160 D=5 stays <= 1.0")
assert_close(repaired_conc160_d5, 1.0, 1e-14,
             "Repaired DistrictRep.R concentration=1e-160 D=5 = 1.0")
assert_true(is.finite(repaired_conc160_d10) && repaired_conc160_d10 <= 1.0,
            "Repaired DistrictRep.R concentration=1e-160 D=10 stays <= 1.0")
assert_close(repaired_conc160_d10, 1.0, 1e-14,
             "Repaired DistrictRep.R concentration=1e-160 D=10 = 1.0")

repaired_conc300_aff_fin <- ExpectedDistrictRepresentation(p_aff, concentration = 1e-300,
                                                           nDistricts = 10L, selectionRule = "affinity")
repaired_conc300_aff_inf <- ExpectedDistrictRepresentation(p_aff, concentration = 1e-300,
                                                           nDistricts = Inf, selectionRule = "affinity")
repaired_conc300_rand_fin <- ExpectedDistrictRepresentation(p_aff, concentration = 1e-300,
                                                            nDistricts = 10L, selectionRule = "random")
tiny_subnormal <- .Machine$double.xmin * .Machine$double.eps
repaired_subnormal_aff <- ExpectedDistrictRepresentation(p_aff, concentration = tiny_subnormal,
                                                         nDistricts = 10L, selectionRule = "affinity")
repaired_conc18_raw_loss <- ExpectedDistrictRepresentation(c(0.34, 0.66), concentration = 1e-18,
                                                           nDistricts = 2L, selectionRule = "affinity",
                                                           a = 1, b = 0)
set.seed(202611L)
repaired_conc300_k3 <- ExpectedDistrictRepresentation(p_k3_asym, concentration = 1e-300,
                                                      nDistricts = 10L, selectionRule = "affinity",
                                                      nMonte = 200L)
set.seed(202612L)
repaired_near_tie_k3 <- ExpectedDistrictRepresentation(c(0.4, 0.399999, 0.200001),
                                                       concentration = 1e20, nDistricts = Inf,
                                                       selectionRule = "affinity", nMonte = 2000L)
assert_true(is.finite(repaired_conc300_aff_fin) && repaired_conc300_aff_fin <= 1.0,
            "Repaired DistrictRep.R concentration=1e-300 finite-D affinity is finite and <= 1.0")
assert_close(repaired_conc300_aff_fin, 1.0, 1e-14,
             "Repaired DistrictRep.R concentration=1e-300 finite-D affinity = 1.0")
assert_close(repaired_conc300_aff_inf, 1.0, 1e-14,
             "DistrictRep.R concentration=1e-300 D=Inf affinity = 1.0")
assert_close(repaired_conc300_rand_fin, 1.0, 1e-14,
             "DistrictRep.R concentration=1e-300 finite-D random = 1.0")
assert_close(repaired_subnormal_aff, 1.0, 1e-14,
             "Repaired DistrictRep.R min-subnormal finite-D affinity = 1.0")
assert_true(is.finite(repaired_conc18_raw_loss) && repaired_conc18_raw_loss > 0,
            "Repaired DistrictRep.R concentration=1e-18 raw expected squared deviation > 0")
assert_close(repaired_conc300_k3, 1.0, 1e-14,
             "Repaired DistrictRep.R K=3 concentration=1e-300 finite-D affinity = 1.0")
assert_close(repaired_near_tie_k3, 0.7200002, 1e-5,
             "Repaired DistrictRep.R K=3 strict plurality winner near-tie = 0.7200002")

# Explicit negative-control contrast: legacy uncancelled alpha0^2 expression at 1e-300 is 0/0 = NaN
legacy_alpha300 <- 1e-300 * p_aff
legacy_A300 <- p_aff^2 + legacy_alpha300 * (1e-300 - legacy_alpha300) / ((1e-300)^2 * (1e-300 + 1) * 10)
assert_true(all(is.nan(legacy_A300)),
            "legacy uncancelled alpha0^2 formula contrast underflows to 0/0 = NaN at 1e-300")

# Exact rational benchmark quantities for expanded BRIDGE_JSON cross-check in Python
comp_l1_bench <- CompareRepresentation(BodyMemberCharacteristics1 = b1,
                                       BodyMemberCharacteristics2 = body_chars,
                                       PopShares = pop_bench, metric = "L1")
comp_l2_bench <- CompareRepresentation(BodyMemberCharacteristics1 = b1,
                                       BodyMemberCharacteristics2 = body_chars,
                                       PopShares = pop_bench, metric = "L2")
edist_rand_bench <- ExpectedDistrictRepresentation(PopShares = p3, concentration = 2.0,
                                                   nDistricts = 10L, selectionRule = "random")

# Emit machine-readable JSON receipt for Python exact-Fraction cross-check
cat(sprintf(
  paste0(
    "BRIDGE_JSON:{",
    "\"checks\":%d,",
    "\"obs_l1\":%.15f,\"obs_l2\":%.15f,",
    "\"exp_l1\":%.15f,\"exp_l2\":%.15f,",
    "\"rel_l1\":%.15f,\"rel_l2\":%.15f,\"rel_pct\":%.15f,\"rel_pos_a\":%.15f,",
    "\"comp_l1\":%.15f,\"comp_l2\":%.15f,",
    "\"grp_shortfall\":[%.15f,%.15f],",
    "\"grp_shortfall_ratio\":[%.15f,%.15f],",
    "\"edist_rand\":%.15f,",
    "\"neg_body_l1\":%.15f,\"neg_diluted\":%.15f,\"neg_size_bias_l1\":%.15f,",
    "\"repaired_unnamed_isna\":%s,",
    "\"repaired_conc160_d5\":%.15f,\"repaired_conc300_aff_fin\":%.15f,",
    "\"repaired_conc18_raw_pos\":%s",
    "}\n"
  ),
  check_count, obs_l1_bench, obs_l2_bench,
  exp_l1_bench, exp_l2_bench,
  rel_raw_l1, rel_raw_l2, rel_raw_pct, rel_raw_pos_a,
  comp_l1_bench, comp_l2_bench,
  gr_bench$Shortfall[1], gr_bench$Shortfall[2],
  gr_bench$ShortfallRatio[1], gr_bench$ShortfallRatio[2],
  edist_rand_bench,
  neg1_l1, neg2_diluted, null_bias_l1,
  if (is.na(repaired_unnamed_obs) && is.na(repaired_unnamed_grp)) "true" else "false",
  repaired_conc160_d5, repaired_conc300_aff_fin,
  if (is.finite(repaired_conc18_raw_loss) && repaired_conc18_raw_loss > 0) "true" else "false"
))
cat(sprintf("PASS  live R differential bridge verified %d assertions across all 8 R files.\n", check_count))
