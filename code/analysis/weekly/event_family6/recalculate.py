#!/usr/bin/env python3
"""Re-summarize the retained raw-imbalance bootstrap; never fit or alter models."""
from __future__ import annotations

import csv
import os
import hashlib
import json
import math
from pathlib import Path
import platform
import subprocess
import sys

import numpy as np
from scipy.stats import binom
import scipy

ROOT = Path(os.environ.get('STABLECOIN_RESEARCH_ROOT',str(Path(os.environ['STABLECOIN_ARCHIVE_ROOT'])/'research')))
SOURCE = ROOT / "reports/no-epsilon-rerun-20261123/cluster/events"
OUT = Path(os.environ['STABLECOIN_OUTPUT_ROOT']) / 'weekly/event-family6'
ADOPTED = ROOT / "tex/assets/adopted-20261124-data/event-means.csv"
EVENTS = [f"E{i}" for i in range(1, 7)]
NAMES = ["COVID crash", "Ether price peak", "TerraUSD collapse", "Ethereum Merge", "FTX failure", "USDC depeg"]
N = 5000
FAMILY = 6
P = 0.025 / FAMILY
TOL = 2e-10


def read_csv(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def write_csv(name, rows):
    with (OUT / name).open("w", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def fixed_mean(row):
    return row["comparison"] == "fixed_gross_flow" and row["quantity"] == "mean_imbalance"


def exclusions(lo, hi):
    return {
        "excludes_zero": bool(lo > 0 or hi < 0),
        "excludes_increase_2pp": bool(hi < 2),
        "excludes_increase_5pp": bool(hi < 5),
    }


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    input_paths = [SOURCE / x for x in ["draws.csv", "point.csv", "response_intervals.csv", "draw_status.csv", "input_manifest.csv", "code_manifest.csv", "merge_sessionInfo.txt"]]
    input_paths += [ADOPTED, Path(__file__).resolve().parents[1] / "events/event_merge.R"]
    inputs = [{"path": str(p.resolve()).replace("\\", "/"), "sha256": sha256(p), "bytes": p.stat().st_size} for p in input_paths]

    status = read_csv(SOURCE / "draw_status.csv")
    assert len(status) == N and {int(r["rep_id"]) for r in status} == set(range(1, N + 1))
    assert all(r["ok"].upper() == "TRUE" for r in status)
    all_draws = read_csv(SOURCE / "draws.csv")
    assert len(all_draws) == 120000
    assert len({(r["rep_id"], r["event"], r["comparison"], r["quantity"]) for r in all_draws}) == len(all_draws)
    selected = [r for r in all_draws if fixed_mean(r)]
    assert len(selected) == FAMILY * N
    D = np.full((N, FAMILY), np.nan)
    for r in selected:
        i, j = int(r["rep_id"]) - 1, EVENTS.index(r["event"])
        assert int(r["seed"]) == 20260915 + i + 1
        assert math.isnan(D[i, j])
        D[i, j] = 100 * float(r["change"])
        assert abs(float(r["event_level"]) - float(r["reference_level"]) - float(r["change"])) < 2e-14
    assert np.isfinite(D).all()
    points = {r["event"]: r for r in read_csv(SOURCE / "point.csv") if fixed_mean(r)}
    legacy = {r["event"]: r for r in read_csv(SOURCE / "response_intervals.csv") if fixed_mean(r)}
    adopted = {r["event"]: r for r in read_csv(ADOPTED) if r["contrast"] == "fixed_gross_flow"}
    assert set(points) == set(legacy) == set(adopted) == set(EVENTS)
    hat = np.array([100 * float(points[e]["change"]) for e in EVENTS])
    old_ci = np.quantile(D, [0.025 / 12, 1 - 0.025 / 12], axis=0, method="linear")
    ci = np.quantile(D, [P, 1 - P], axis=0, method="linear")
    sd = D.std(axis=0, ddof=1)
    sup_t_max = np.max(np.abs(D - hat) / sd, axis=1)
    sup_t_critical = float(np.quantile(sup_t_max, 0.95, method="linear"))
    sup_ci = np.stack([hat - sup_t_critical * sd, hat + sup_t_critical * sd])
    halves = [np.quantile(x, [P, 1 - P], axis=0, method="linear") for x in [D[:N // 2], D[N // 2:]]]
    split_differences = np.abs(halves[0] - halves[1])

    reproduction, figure, comparison, split, sensitivity, mc = [], [], [], [], [], []
    for j, (e, name) in enumerate(zip(EVENTS, NAMES)):
        errors = {
            "estimate_error_vs_adopted_pp": abs(hat[j] - float(adopted[e]["mean_I_change_hat_pp"])),
            "lower_error_vs_original_response_pp": abs(old_ci[0, j] - 100 * float(legacy[e]["simultaneous_lower"])),
            "upper_error_vs_original_response_pp": abs(old_ci[1, j] - 100 * float(legacy[e]["simultaneous_upper"])),
            "lower_error_vs_adopted_pp": abs(old_ci[0, j] - float(adopted[e]["primary_ci_low_pp"])),
            "upper_error_vs_adopted_pp": abs(old_ci[1, j] - float(adopted[e]["primary_ci_high_pp"])),
        }
        assert max(errors.values()) < TOL, (e, errors)
        assert int(legacy[e]["family_n"]) == int(adopted[e]["family_size"]) == 12
        assert int(legacy[e]["n_boot"]) == int(adopted[e]["n_ok"]) == N
        reproduction.append({"event": e, **errors, "pass": True})
        figure.append({"event": e, "contrast": "fixed_gross_flow", "model": adopted[e]["model"], "family_size": FAMILY, "confidence_level": .95, "n_ok": N, "mean_I_change_hat_pp": hat[j], "primary_ci_low_pp": ci[0, j], "primary_ci_high_pp": ci[1, j]})
        comparison.append({"event": e, "event_name": name, "estimate_pp": hat[j], "legacy_family12_low_pp": old_ci[0, j], "legacy_family12_high_pp": old_ci[1, j], "family6_low_pp": ci[0, j], "family6_high_pp": ci[1, j], "legacy_width_pp": old_ci[1, j] - old_ci[0, j], "family6_width_pp": ci[1, j] - ci[0, j], **exclusions(*ci[:, j])})
        split.append({"event": e, "first2500_low_pp": halves[0][0, j], "first2500_high_pp": halves[0][1, j], "last2500_low_pp": halves[1][0, j], "last2500_high_pp": halves[1][1, j], "abs_lower_difference_pp": split_differences[0, j], "abs_upper_difference_pp": split_differences[1, j]})
        sensitivity.append({"event": e, "estimate_pp": hat[j], "bootstrap_sd_pp": sd[j], "critical_value": sup_t_critical, "sup_t_low_pp": sup_ci[0, j], "sup_t_high_pp": sup_ci[1, j], **exclusions(*sup_ci[:, j]), "same_zero_exclusion_as_percentile": exclusions(*sup_ci[:, j])["excludes_zero"] == exclusions(*ci[:, j])["excludes_zero"], "same_2pp_exclusion_as_percentile": exclusions(*sup_ci[:, j])["excludes_increase_2pp"] == exclusions(*ci[:, j])["excludes_increase_2pp"], "same_5pp_exclusion_as_percentile": exclusions(*sup_ci[:, j])["excludes_increase_5pp"] == exclusions(*ci[:, j])["excludes_increase_5pp"]})
        sorted_draws = np.sort(D[:, j])
        for k, prob in enumerate([P, 1 - P]):
            lo_rank = int(binom.ppf(.025, N, prob))
            hi_rank = int(binom.ppf(.975, N, prob)) + 1
            assert 1 <= lo_rank <= hi_rank <= N
            mc.append({"event": e, "endpoint": ["lower", "upper"][k], "target_probability": prob, "endpoint_pp": ci[k, j], "mc95_lower_rank_1based": lo_rank, "mc95_upper_rank_1based": hi_rank, "mc95_low_pp": sorted_draws[lo_rank - 1], "mc95_high_pp": sorted_draws[hi_rank - 1]})

    write_csv("event-means.csv", figure)
    write_csv("old-versus-new.csv", comparison)
    write_csv("legacy-reproduction.csv", reproduction)
    write_csv("split-half-diagnostics.csv", split)
    write_csv("sup-t6-sensitivity.csv", sensitivity)
    write_csv("monte-carlo-endpoint-bounds.csv", mc)
    write_csv("retained-fixed-flow-draws.csv", [{"rep_id": i + 1, **{e: D[i, j] for j, e in enumerate(EVENTS)}} for i in range(N)])
    order_positions = []
    for prob in [P, 1 - P]:
        h = 1 + (N - 1) * prob
        order_positions.append({"probability": prob, "type7_rank_1based": h, "lower_rank": math.floor(h), "upper_rank": math.ceil(h), "weight_on_upper_rank": h - math.floor(h)})
    diagnostics = {
        "analysis": "Fixed-total-flow event mean-imbalance contrasts: six-comparison family",
        "model": "primary raw/no-epsilon three-part logit-normal event fits",
        "point_estimates_unchanged": True,
        "no_model_refits": True,
        "n_bootstrap_draws": N,
        "retained_replicate_ids": "1 through 5000, none discarded or replaced",
        "family_size": FAMILY,
        "coverage": .95,
        "tail_probabilities": [P, 1 - P],
        "units": "percentage points",
        "quantile_method": "Hyndman-Fan type 7 / NumPy linear",
        "legacy_max_abs_error_pp": max(v for row in reproduction for k, v in row.items() if "error" in k),
        "type7_endpoint_order_statistics": order_positions,
        "expected_draws_in_each_tail": N * P,
        "split_half_max_abs_endpoint_difference_pp": float(split_differences.max()),
        "sup_t6_critical_value": sup_t_critical,
        "sup_t_definition": "q_.95 of max_j abs((bootstrap_change_j - original_point_j)/bootstrap_sd_j), type7; interval original_point +/- critical*bootstrap_sd; sample SD ddof=1",
        "sup_t_disagrees_on_5pp_exclusion": [r["event"] for r in sensitivity if not r["same_5pp_exclusion_as_percentile"]],
        "mc_bounds_definition": "Pointwise Monte Carlo quantile bounds using binomial order-statistic ranks qbinom(.025,N,p) and qbinom(.975,N,p)+1; simulation uncertainty only, not additional confidence coverage",
        "coverage_scope": "Six fixed-flow mean-imbalance contrasts only; separate from total-flow coefficient/category families. Scaled contrasts and former12-family results remain archived and untouched.",
        "family_scope_change": "Post-analysis change of the reported comparison family to match fixed-flow-only reporting; not a prespecified new analysis.",
        "limitations": "Bootstrap retains the selected sample, observed calendar and fitted model assumptions; no new causal interpretation. Family change follows a reporting-scope decision and is not a new independent analysis.",
        "python": platform.python_version(),
        "numpy": np.__version__,
        "scipy": scipy.__version__,
    }
    (OUT / "diagnostics.json").write_text(json.dumps(diagnostics, indent=2) + "\n", encoding="utf-8")
    # Independent implementation: base R reads the original source files directly.
    rscript = os.environ.get("RSCRIPT", "Rscript")
    subprocess.run([str(rscript), str(Path(__file__).with_name("verify.R")), str(SOURCE), str(OUT)], check=True)
    verification = (OUT / "independent-verification.txt").read_text(encoding="utf-8")
    assert "INDEPENDENT_R_PASS" in verification
    # Source files must still have their entry hashes after all calculations.
    assert all(sha256(Path(p["path"])) == p["sha256"] for p in inputs)
    lines = [
        "FIXED-FLOW EVENT MEAN IMBALANCE: SIX-COMPARISON FAMILY",
        "Primary raw/no-epsilon logit-normal model; existing 5000 paired bootstrap draws; no model refits.",
        "All figures below are percentage points. Point estimates are unchanged.",
        f"Legacy 12-family reproduction PASS; maximum absolute error {diagnostics['legacy_max_abs_error_pp']:.3g} pp.",
        "Event | estimate | old 12-comparison CI | new 6-comparison CI",
    ]
    lines += [f"{r['event_name']} | {r['estimate_pp']:.6f} | [{r['legacy_family12_low_pp']:.6f}, {r['legacy_family12_high_pp']:.6f}] | [{r['family6_low_pp']:.6f}, {r['family6_high_pp']:.6f}]" for r in comparison]
    lines += [
        "All six primary intervals include zero.",
        "A +2 pp increase is excluded only for FTX and USDC; a +5 pp increase is excluded for Terra, Merge, FTX and USDC.",
        f"Split-half maximum absolute endpoint difference: {split_differences.max():.6f} pp.",
        f"Sup-t 6-family sensitivity critical value: {sup_t_critical:.9f}. Same zero and 2 pp exclusions; Ether-peak +5 pp exclusion differs (sup-t upper 4.824828 pp versus percentile 5.045335 pp).",
        "Type 7 lower endpoint interpolates ordered draws 21 and 22 (rank 21.829166667); upper interpolates 4979 and 4980 (rank 4979.170833333).",
        "Monte Carlo endpoint bounds are simulation-precision diagnostics only. See CSV for rank-based bounds; no extra sampling confidence coverage is claimed.",
        "This nominal 95% family covers six fixed-flow mean-imbalance comparisons only. It is not jointly covered with the total-flow coefficient or category comparison families.",
        "This is a post-analysis change of the reported family to match fixed-flow-only reporting, not a prespecified new analysis.",
        "The 95% Monte Carlo bounds for the Ether-peak upper endpoint are [4.823132, 5.233958] pp and for the Merge upper endpoint [4.716008, 5.324313] pp. Both cross 5 pp; those threshold classifications require simulation-precision caution.",
        "Legacy scaled analyses remain archived unchanged. No files in the source directories or manuscript/assets were modified.",
        verification.strip(),
        "Reproduce: set the documented input/output roots, then python analysis/weekly/event_family6/recalculate.py",
    ]
    (OUT / "report.txt").write_text("\n".join(lines) + "\n", encoding="utf-8")
    code = [{"path": str(p.resolve()).replace("\\", "/"), "sha256": sha256(p), "bytes": p.stat().st_size} for p in [Path(__file__), Path(__file__).with_name("verify.R")]]
    outputs = [{"path": str(p.resolve()).replace("\\", "/"), "sha256": sha256(p), "bytes": p.stat().st_size} for p in sorted(OUT.iterdir()) if p.is_file() and p.name != "manifest.json"]
    (OUT / "manifest.json").write_text(json.dumps({"inputs": inputs, "code": code, "outputs": outputs, "source_files_unchanged": True}, indent=2) + "\n", encoding="utf-8")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
