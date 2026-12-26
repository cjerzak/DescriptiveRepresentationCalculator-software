#!/usr/bin/env python3
"""Live Python + R differential bridge runner for DescRepVerify.

Invokes `/usr/local/bin/Rscript --vanilla bridge/verify_bridges.R`, which directly
sources all 8 real R source files in `DescriptiveRepresentationCalculator/R/`, and
cross-checks the emitted live R evaluations across ALL deterministic package surfaces
(`ObservedRepresentation`, `ExpectedRepresentation`, `RelativeRepresentation`,
`CompareRepresentation`, `GroupRepresentation`, and `ExpectedDistrictRepresentation`)
against exact arbitrary-precision rational arithmetic (`fractions.Fraction`) matching
the Lean 4 specifications.
"""

from __future__ import annotations

import json
import math
import os
import shutil
import subprocess
import sys
from fractions import Fraction
from pathlib import Path


def exact_binom_mad(n: int, p: Fraction) -> Fraction:
    total = Fraction(0, 1)
    for j in range(n + 1):
        pmf = math.comb(n, j) * (p ** j) * ((1 - p) ** (n - j))
        total += abs(Fraction(j, n) - p) * pmf
    return total


def main() -> None:
    here = Path(__file__).resolve().parent
    r_script = here / "verify_bridges.R"
    rscript_bin = os.environ.get("RSCRIPT") or (
        "/usr/local/bin/Rscript"
        if Path("/usr/local/bin/Rscript").is_file()
        else shutil.which("Rscript")
    )
    if not rscript_bin:
        raise SystemExit("ERROR: Rscript executable not found")

    proc = subprocess.run(
        [rscript_bin, "--vanilla", str(r_script)],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc.stdout:
        sys.stdout.write(proc.stdout)
    if proc.stderr:
        sys.stderr.write(proc.stderr)
    if proc.returncode != 0:
        raise SystemExit(f"ERROR: verify_bridges.R failed with exit code {proc.returncode}")

    receipt = None
    for line in proc.stdout.splitlines():
        if line.startswith("BRIDGE_JSON:"):
            receipt = json.loads(line[len("BRIDGE_JSON:") :])
            break
    if receipt is None:
        raise SystemExit("ERROR: verify_bridges.R did not emit BRIDGE_JSON receipt")

    # Independent exact rational verification in Python against Lean theorems
    p_bench = [Fraction(4, 5), Fraction(1, 5)]
    o_bench = [Fraction(8, 9), Fraction(1, 9)]
    o_b1 = [Fraction(3, 4), Fraction(1, 4)]  # b1 = c("A", "B", "A", "A")
    p3 = [Fraction(1, 4), Fraction(2, 4), Fraction(1, 4)]

    dev_obs_l1 = sum(abs(pk - ok) for pk, ok in zip(p_bench, o_bench))
    dev_obs_l2 = sum((pk - ok) ** 2 for pk, ok in zip(p_bench, o_bench))
    dev_exp_l1 = sum(exact_binom_mad(9, pk) for pk in p_bench)
    dev_exp_l2 = sum(pk * (1 - pk) for pk in p_bench) / 9

    exact_obs_l1 = 1 - Fraction(1, 2) * dev_obs_l1
    exact_obs_l2 = 1 - Fraction(1, 2) * dev_obs_l2
    exact_exp_l1 = 1 - Fraction(1, 2) * dev_exp_l1
    exact_exp_l2 = 1 - Fraction(1, 2) * dev_exp_l2

    # RelativeRepresentation(..., standardize = FALSE) across default & custom (a, b)
    exact_rel_l1 = exact_obs_l1 - exact_exp_l1
    exact_rel_l2 = exact_obs_l2 - exact_exp_l2
    exact_rel_pct = Fraction(-50, 1) * (dev_obs_l1 - dev_exp_l1)
    exact_rel_pos_a = Fraction(2, 1) * (dev_obs_l1 - dev_exp_l1)

    # CompareRepresentation (b1 vs body_chars against pop_bench)
    exact_obs_b1_l1 = 1 - Fraction(1, 2) * sum(abs(pk - ok) for pk, ok in zip(p_bench, o_b1))
    exact_obs_b1_l2 = 1 - Fraction(1, 2) * sum((pk - ok) ** 2 for pk, ok in zip(p_bench, o_b1))
    exact_comp_l1 = exact_obs_b1_l1 - exact_obs_l1
    exact_comp_l2 = exact_obs_b1_l2 - exact_obs_l2

    # GroupRepresentation (Shortfall and ShortfallRatio)
    exact_shortfall = [pk - ok for pk, ok in zip(p_bench, o_bench)]
    exact_shortfall_ratio = [(pk - ok) / pk for pk, ok in zip(p_bench, o_bench)]

    # ExpectedDistrictRepresentation(..., selectionRule = "random") for p3, conc=2, D=10
    conc = Fraction(2, 1)
    d_dist = Fraction(10, 1)
    exact_edist_rand = 1 - Fraction(1, 2) * sum(
        (conc * pk) * (conc - conc * pk) / (d_dist * conc * (conc + 1)) for pk in p3
    )

    assert exact_obs_l1 == Fraction(41, 45)
    assert exact_obs_l2 == Fraction(2009, 2025)
    assert exact_exp_l1 == Fraction(8717049, 9765625)
    assert exact_exp_l2 == Fraction(221, 225)
    assert exact_edist_rand == Fraction(47, 48)

    checks = [
        ("obs_l1", receipt["obs_l1"], float(exact_obs_l1)),
        ("obs_l2", receipt["obs_l2"], float(exact_obs_l2)),
        ("exp_l1", receipt["exp_l1"], float(exact_exp_l1)),
        ("exp_l2", receipt["exp_l2"], float(exact_exp_l2)),
        ("rel_l1", receipt["rel_l1"], float(exact_rel_l1)),
        ("rel_l2", receipt["rel_l2"], float(exact_rel_l2)),
        ("rel_pct", receipt["rel_pct"], float(exact_rel_pct)),
        ("rel_pos_a", receipt["rel_pos_a"], float(exact_rel_pos_a)),
        ("comp_l1", receipt["comp_l1"], float(exact_comp_l1)),
        ("comp_l2", receipt["comp_l2"], float(exact_comp_l2)),
        ("grp_shortfall[0]", receipt["grp_shortfall"][0], float(exact_shortfall[0])),
        ("grp_shortfall[1]", receipt["grp_shortfall"][1], float(exact_shortfall[1])),
        ("grp_shortfall_ratio[0]", receipt["grp_shortfall_ratio"][0], float(exact_shortfall_ratio[0])),
        ("grp_shortfall_ratio[1]", receipt["grp_shortfall_ratio"][1], float(exact_shortfall_ratio[1])),
        ("edist_rand", receipt["edist_rand"], float(exact_edist_rand)),
        ("neg_body_l1", receipt["neg_body_l1"], -1.0),
        ("neg_diluted", receipt["neg_diluted"], 0.75),
        ("neg_size_bias_l1", receipt["neg_size_bias_l1"], -0.25),
        ("repaired_conc160_d5", receipt["repaired_conc160_d5"], 1.0),
        ("repaired_conc300_aff_fin", receipt["repaired_conc300_aff_fin"], 1.0),
    ]
    for label, actual, expected in checks:
        if abs(actual - expected) > 1e-12:
            raise SystemExit(
                f"ERROR: Python rational cross-check mismatch on {label}: {actual} vs {expected}"
            )

    if receipt["repaired_unnamed_isna"] is not True:
        raise SystemExit(
            "ERROR: Expected unnamed PopShares + raw BodyMemberCharacteristics to warn and return NA"
        )
    if receipt["repaired_conc18_raw_pos"] is not True:
        raise SystemExit(
            "ERROR: Expected strictly positive raw expected squared deviation at conc=1e-18"
        )

    print(
        f"PASS  Python exact-Fraction cross-check matched live R across {len(checks) + 2} rational/boundary receipts ({receipt['checks']} total R assertions)."
    )


if __name__ == "__main__":
    main()
