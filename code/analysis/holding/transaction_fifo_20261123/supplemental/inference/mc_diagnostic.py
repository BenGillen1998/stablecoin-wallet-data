"""Approximate simulation-error diagnostics for simultaneous bootstrap bands.

Import ``row_resampling_diagnostic(point, draws)`` after validating the complete
45-column paired holding bootstrap: 20 variant-minus-baseline category contrasts,
then 25 coefficient levels, in the order used by summarize_holding.py.

CLI: python mc_diagnostic.py INPUT.npz OUTPUT.json [--repeats 400]
INPUT.npz needs arrays ``point`` (45,) and ``draws`` (B,45). Optional --targets
accepts a JSON list of column specifications for other simultaneous families.

This resamples whole rows of already fitted bootstrap output. It estimates Monte
Carlo variability of the estimated SDs AND critical cutoff without refitting any
model. It is not another sampling-confidence interval, an exact stopping rule,
or a correction for bootstrap/model misspecification.
"""
from __future__ import annotations

import argparse
from collections import Counter
import hashlib
import json
import math
from pathlib import Path
import sys

import numpy as np

PARENT = Path(__file__).resolve().parent  # P5 copy: the shared inference module sits beside this file as stability_inference.py
if str(PARENT) not in sys.path:
    sys.path.insert(0, str(PARENT))
from stability_inference import FAMILY_ALPHA, maximum_standardized_bands

ROLES = ["Centralized exchange", "Market maker", "DeFi protocol", "Bridge", "Other (labeled)"]
VARIANTS = ["baseline", "imputed", "exclude_top5", "loglogistic", "weibull"]


def holding_targets():
    """Primary factor-1.2 decisions plus coefficient signs, in engine order."""
    return ([{"label": f"difference:{v}:{c}", "kind": "difference",
              "margin": math.log(1.2)}
             for v in VARIANTS[1:] for c in ROLES] +
            [{"label": f"level:{v}:{c}", "kind": "level", "benchmark": 0.0}
             for v in VARIANTS for c in ROLES])


def _validate_targets(targets, columns):
    if len(targets) != columns:
        raise ValueError("One target specification is required per matrix column")
    labels = []
    for target in targets:
        labels.append(target["label"])
        if target["kind"] == "difference":
            if not math.isfinite(float(target["margin"])) or target["margin"] <= 0:
                raise ValueError("Difference margins must be positive and finite")
        elif target["kind"] == "level":
            if not math.isfinite(float(target.get("benchmark", 0.0))):
                raise ValueError("Nonfinite level benchmark")
        else:
            raise ValueError("Target kind must be 'difference' or 'level'")
    if len(set(labels)) != len(labels):
        raise ValueError("Target labels must be unique")


def _decision(lower, upper, target):
    if math.isnan(lower) or math.isnan(upper) or lower > upper:
        raise ValueError("Invalid diagnostic interval")
    if target["kind"] == "difference":
        # Fixed-SD rank envelopes can be unbounded for a small B. Such bounds
        # remain informative for some directional decisions; do not discard them.
        margin = target["margin"]
        if lower > -margin and upper < margin:
            return "equivalent"
        if lower > margin:
            return "material_increase"
        if upper < -margin:
            return "material_decrease"
        return "inconclusive"
    benchmark = target.get("benchmark", 0.0)
    if lower > benchmark:
        return "above"
    if upper < benchmark:
        return "below"
    return "inconclusive"


def _core(point, draws, alpha):
    """Recompute BOTH the scales and the critical value from the supplied rows."""
    sd = draws.std(axis=0, ddof=1)
    if np.any(~np.isfinite(sd)) or np.any(sd <= 0):
        raise ValueError("A Monte Carlo resample has nonpositive/nonfinite SD; no resample dropped")
    maximum = np.max(np.abs((draws - point) / sd), axis=1)
    q = float(np.quantile(maximum, 1 - alpha, method="linear"))
    width = q * sd
    return q, point - width, point + width


def row_resampling_diagnostic(point, draws, *, targets=None, repeats=400,
                              seed=20261105, alpha=FAMILY_ALPHA,
                              diagnostic_level=0.95):
    """Return JSON-safe diagnostics; any working decision variation triggers review.

    The outer/inner intervals use coordinate-wise central Monte Carlo endpoint
    quantiles. They are approximate diagnostic envelopes, not joint 95% sampling
    bands. Both these envelopes AND the engine's fixed-SD binomial-rank envelopes
    must preserve each original decision for ``all_working_decisions_mc_stable``.
    """
    point = np.asarray(point, dtype=float)
    draws = np.asarray(draws, dtype=float)
    if draws.ndim != 2 or point.shape != (draws.shape[1],):
        raise ValueError("Point vector and draw matrix dimensions disagree")
    if len(draws) < 100 or not np.isfinite(point).all() or not np.isfinite(draws).all():
        raise ValueError("At least 100 complete, finite joint bootstrap rows are required")
    if not 0 < alpha < 1 or not 0 < diagnostic_level < 1 or repeats < 100:
        raise ValueError("Invalid alpha, diagnostic level, or Monte Carlo repeat count")
    if targets is None:
        targets = holding_targets()
    _validate_targets(targets, draws.shape[1])

    original = maximum_standardized_bands(point, draws, alpha=alpha)
    q0, lower0, upper0 = _core(point, draws, alpha)
    np.testing.assert_allclose(lower0, original["lower"], rtol=0, atol=1e-14)
    np.testing.assert_allclose(upper0, original["upper"], rtol=0, atol=1e-14)
    rng = np.random.default_rng(seed)
    q_draws = np.empty(repeats)
    lower = np.empty((repeats, len(point)))
    upper = np.empty_like(lower)
    first_row_indices = None
    for r in range(repeats):
        indices = rng.integers(0, len(draws), size=len(draws))
        if r == 0:
            first_row_indices = indices
        # Joint row resampling preserves the dependence across all 45 quantities.
        q_draws[r], lower[r], upper[r] = _core(point, draws[indices], alpha)

    tail = (1 - diagnostic_level) / 2
    lower_q = np.quantile(lower, [tail, 1 - tail], axis=0)
    upper_q = np.quantile(upper, [tail, 1 - tail], axis=0)
    records = []
    for j, target in enumerate(targets):
        original_decision = _decision(lower0[j], upper0[j], target)
        outer = _decision(lower_q[0, j], upper_q[1, j], target)
        inner = _decision(lower_q[1, j], upper_q[0, j], target)
        fixed_wide = _decision(original["lower_mc_wide"][j],
                               original["upper_mc_wide"][j], target)
        fixed_narrow = _decision(original["lower_mc_narrow"][j],
                                 original["upper_mc_narrow"][j], target)
        counts = Counter(_decision(lower[r, j], upper[r, j], target)
                         for r in range(repeats))
        rows_stable = outer == inner == original_decision
        fixed_stable = fixed_wide == fixed_narrow == original_decision
        records.append({
            **target, "point": float(point[j]),
            "lower": float(lower0[j]), "upper": float(upper0[j]),
            "decision": original_decision,
            "lower_endpoint_mc_lower": float(lower_q[0, j]),
            "lower_endpoint_mc_upper": float(lower_q[1, j]),
            "upper_endpoint_mc_lower": float(upper_q[0, j]),
            "upper_endpoint_mc_upper": float(upper_q[1, j]),
            "row_resampling_outer_decision": outer,
            "row_resampling_inner_decision": inner,
            "row_resampling_decision_counts": dict(sorted(counts.items())),
            "row_resampling_agreement_fraction": counts[original_decision] / repeats,
            "row_resampling_mc_stable": rows_stable,
            "fixed_scale_outer_decision": fixed_wide,
            "fixed_scale_inner_decision": fixed_narrow,
            "fixed_scale_mc_stable": fixed_stable,
            "working_decision_mc_stable": rows_stable and fixed_stable,
        })
    unstable = [r["label"] for r in records if not r["working_decision_mc_stable"]]
    return {
        "status": "approximate_monte_carlo_diagnostic",
        "bootstrap_rows": len(draws), "family_quantities": len(point),
        "family_alpha": alpha, "diagnostic_repeats": repeats,
        "diagnostic_seed": seed, "endpoint_diagnostic_level": diagnostic_level,
        "original_critical_value": q0,
        "critical_value_mc_quantiles": {
            str(p): float(np.quantile(q_draws, p)) for p in (tail, 0.5, 1-tail)},
        "first_resample_indices_sha256": hashlib.sha256(first_row_indices.tobytes()).hexdigest(),
        "point_array_sha256": hashlib.sha256(point.tobytes()).hexdigest(),
        "draw_array_sha256": hashlib.sha256(draws.tobytes()).hexdigest(),
        "numpy_version": np.__version__,
        "script_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "all_working_decisions_mc_stable": not unstable,
        "unstable_working_decisions": unstable,
        "fixed_scale_binomial_diagnostic": original["q_mc"],
        "no_monte_carlo_resamples_discarded": True,
        "interpretation": (
            "Row-resampling captures simulation variability in both estimated scales and cutoff. "
            "Endpoint envelopes are approximate Monte Carlo diagnostics, not sampling confidence "
            "intervals or exact sequential guarantees. Decision frequencies are not p-values. "
            "An announced 2000-to-5000 precision escalation must retain every original draw; "
            "unresolved decisions at the maximum must remain Monte Carlo inconclusive."),
        "targets": records,
    }


def main():
    ap = argparse.ArgumentParser(__doc__)
    ap.add_argument("input", type=Path)
    ap.add_argument("output", type=Path)
    ap.add_argument("--targets", type=Path)
    ap.add_argument("--repeats", type=int, default=400)
    ap.add_argument("--seed", type=int, default=20261105)
    args = ap.parse_args()
    with np.load(args.input, allow_pickle=False) as z:
        point, draws = z["point"], z["draws"]
    targets = json.loads(args.targets.read_text(encoding="utf-8")) if args.targets else None
    result = row_resampling_diagnostic(point, draws, targets=targets,
                                       repeats=args.repeats, seed=args.seed)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(json.dumps(result, indent=2), encoding="utf-8")
    print(json.dumps({k: result[k] for k in (
        "bootstrap_rows", "family_quantities", "all_working_decisions_mc_stable",
        "unstable_working_decisions")}, indent=2))


if __name__ == "__main__":
    main()
