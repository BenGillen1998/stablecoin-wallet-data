"""P5 paired observed-share stability families on corrected data (claude_tasks.md, P5). No model fitting.

    py -3.12 observed_shares.py holding WALLET_DEPARTURE_COUNTS.csv POINT_OBSERVED.csv OUT_DIR
    py -3.12 observed_shares.py weekly  SAME_ROSTER_WALLET_COUNTS.csv OUT_DIR

Family H (holding): share of all recorded inflow departing within seven days, baseline and with the fixed corrected top five
excluded (identities fixed, never reselected), and the difference. Family W (weekly): share of stablecoin-active observations with
I < 0.1, baseline and without epsilon recoding, on the same corrected roster, and the difference. Each family has 3 quantities and
error probability 0.05/3; Bonferroni percentile tails 0.05/(3*2*3). 20,000 paired whole-wallet draws within category, seed 20261104,
batch 250. `resample`, `interval` and `decisions` are copied verbatim from code/stability_20261104/weekly/bootstrap_observed.py
(sha256 recorded in provenance); `quantile_mc_interval` comes from the copied stability inference module.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import sys
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "inference"))
from stability_inference import quantile_mc_interval  # noqa: E402

PLAN = dict(alpha=0.05, global_families=3, family_size=3, replicates=20000, seed=20261104, batch_size=250,
            margin_grid_pp=[1, 2, 5], primary_margin_pp=2, level_benchmark=0.5)


def sha256(path: Path) -> str:
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


# ---- verbatim from code/stability_20261104/weekly/bootstrap_observed.py --------------------------------------------------------
def resample(n, k, strata, replicates, seed, batch_size, first_check_atol=1e-15):
    rng = np.random.default_rng(seed)
    draws = np.empty((replicates, n.shape[1]), dtype=float)
    first_weights = None
    for start in range(0, replicates, batch_size):
        b = min(batch_size, replicates - start)
        weights = np.zeros((b, n.shape[0]), dtype=np.int64)
        for ids in strata:
            weights[:, ids] = rng.multinomial(len(ids), np.full(len(ids), 1 / len(ids)), size=b)
            if not np.all(weights[:, ids].sum(axis=1) == len(ids)):
                raise AssertionError("Stratum sizes not preserved")
        ns, ks = weights @ n, weights @ k
        if np.any(ns <= 0):
            raise ValueError("A prescribed draw has no active observations; no draws were dropped")
        draws[start:start+b] = ks / ns
        if first_weights is None:
            first_weights = weights[0].copy()
            # Independently expand one sampled complete-wallet dataset.
            idx = np.repeat(np.arange(len(n)), first_weights)
            expanded = k[idx].sum(axis=0) / n[idx].sum(axis=0)
            np.testing.assert_allclose(expanded, draws[0], rtol=0, atol=first_check_atol)
    return draws, first_weights


def interval(x, tail):
    return np.quantile(x, [tail, 1-tail], method="linear")


def decisions(point, lo, hi, margins):
    return {str(m): ("equivalent" if lo > -m and hi < m else
                    "meaningful_increase" if lo > m else
                    "meaningful_decrease" if hi < -m else "inconclusive") for m in margins}
# ---- end verbatim ------------------------------------------------------------------------------------------------------------


def read_csv(path):
    with Path(path).open(encoding="utf-8-sig", newline="") as f:
        return [r for r in csv.DictReader(line for line in f if not line.startswith("#"))]


def write_csv(path, rows):
    with Path(path).open("w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        w.writerows(rows)


def endpoint_diagnostics(values, tail):
    lo, hi = interval(values, tail)
    mlo, mhi = quantile_mc_interval(values, tail), quantile_mc_interval(values, 1 - tail)
    half = len(values) // 2
    halves = [interval(x, tail) for x in (values[:half], values[half:])]
    return dict(lower=float(lo), upper=float(hi), lower_mc_wide=mlo["lower"], upper_mc_wide=mhi["upper"],
                lower_mc_narrow=mlo["upper"], upper_mc_narrow=mhi["lower"],
                split_half_max_endpoint_difference=float(np.max(np.abs(halves[0] - halves[1]))))


def run_family(name, variants, labels, wallets, roles, n, k, out, provenance, points_expected=None, scale=100.0):
    strata = [np.flatnonzero(roles == g) for g in sorted(set(roles))]
    points = k.sum(axis=0) / n.sum(axis=0)
    if points_expected is not None:
        np.testing.assert_allclose(points, points_expected, rtol=0, atol=1e-12)
    atol = 1e-12 if name == "holding" else 1e-15  # dollar sums: summation-order roundoff (certified holding precedent)
    shares, first = resample(n, k, strata, PLAN["replicates"], PLAN["seed"], PLAN["batch_size"], first_check_atol=atol)
    diff = scale * (shares[:, 1] - shares[:, 0])
    tail = PLAN["alpha"] / (PLAN["global_families"] * 2 * PLAN["family_size"])
    levels, contrasts, mc = [], [], {}
    for j, v in enumerate(variants):
        d = endpoint_diagnostics(shares[:, j], tail)
        mc["level_" + v] = d
        levels.append(dict(family=name, variant=v, label=labels[v], share=points[j], percent=scale*points[j],
                           lower_percent=scale*d["lower"], upper_percent=scale*d["upper"],
                           lower_exceeds_half=bool(d["lower"] > PLAN["level_benchmark"]),
                           lower_exceeds_half_mc_wide=bool(d["lower_mc_wide"] > PLAN["level_benchmark"]),
                           lower_percent_mc_wide=scale*d["lower_mc_wide"],
                           split_half_max_endpoint_difference_pp=scale*d["split_half_max_endpoint_difference"],
                           denominator_total=float(n[:, j].sum()), numerator_total=float(k[:, j].sum()),
                           retained_wallets=int(np.count_nonzero(n[:, j])), sampling_wallets=len(wallets),
                           family_quantities=PLAN["family_size"], tail_probability=tail, replicates=len(shares)))
    d = endpoint_diagnostics(diff, tail)
    mc["difference"] = d
    point = scale * (points[1] - points[0])
    row = dict(family=name, variant=variants[1], label=labels[variants[1]], baseline_percent=scale*points[0],
               variant_percent=scale*points[1], difference_pp=point, lower_pp=d["lower"], upper_pp=d["upper"],
               required_margin_pp=max(abs(d["lower"]), abs(d["upper"])),
               lower_mc_wide_pp=d["lower_mc_wide"], upper_mc_wide_pp=d["upper_mc_wide"],
               lower_mc_narrow_pp=d["lower_mc_narrow"], upper_mc_narrow_pp=d["upper_mc_narrow"],
               split_half_max_endpoint_difference_pp=d["split_half_max_endpoint_difference"],
               family_quantities=PLAN["family_size"], tail_probability=tail, global_families=PLAN["global_families"],
               replicates=len(shares), fitted_model_refitted=False)
    dec = decisions(point, d["lower"], d["upper"], PLAN["margin_grid_pp"])
    wide = decisions(point, d["lower_mc_wide"], d["upper_mc_wide"], PLAN["margin_grid_pp"])
    narrow = decisions(point, d["lower_mc_narrow"], d["upper_mc_narrow"], PLAN["margin_grid_pp"])
    for m, r in dec.items():
        row[f"decision_margin_{m}pp"] = r
        row[f"decision_mc_stable_margin_{m}pp"] = r == wide[m] == narrow[m]
    contrasts.append(row)
    out.mkdir(parents=True, exist_ok=True)
    write_csv(out / f"{name}_share_levels.csv", levels)
    write_csv(out / f"{name}_share_difference.csv", contrasts)
    np.savez_compressed(out / f"{name}_paired_draws.npz", shares=shares, difference_pp=diff, variants=np.array(variants),
                        wallets=np.array(wallets), first_wallet_multiplicities=first)
    provenance.update(dict(family=name, plan=PLAN, points=dict(zip(variants, map(float, points))), monte_carlo=mc,
                           category_sizes={str(roles[ids[0]]): len(ids) for ids in strata},
                           script_sha256=sha256(Path(__file__)),
                           inference_sha256=sha256(HERE.parent / "inference" / "stability_inference.py"),
                           verbatim_source="code/stability_20261104/weekly/bootstrap_observed.py (resample, interval, decisions)",
                           all_prescribed_draws_retained=True, first_expanded_wallet_draw="PASS"))
    (out / f"{name}_provenance.json").write_text(json.dumps(provenance, indent=2, default=str), encoding="utf-8")
    print(json.dumps(dict(family=name, points=provenance["points"], difference=row["difference_pp"],
                          interval=[row["lower_pp"], row["upper_pp"]], decision_2pp=row["decision_margin_2pp"]), indent=2))


def holding(args):
    rows = sorted(read_csv(args.counts), key=lambda r: r["wallet"])
    wallets = [r["wallet"].lower() for r in rows]
    if len(wallets) != len(set(wallets)) or len(wallets) != 642:
        raise AssertionError("Expected 642 distinct corrected recorded-inflow wallets")
    roles = np.array([r["category"] for r in rows])
    num = np.array([float(r["baseline_num"]) for r in rows])
    den = np.array([float(r["baseline_den"]) for r in rows])
    flag = np.array([r["excluded_top5"].strip().upper() == "TRUE" for r in rows])
    if flag.sum() != 5 or np.any(den <= 0) or np.any(num < 0) or np.any(num > den * (1 + 1e-10)):
        raise ValueError("Invalid holding counts or top-five flags")
    if abs(den.sum() / 5769549661919.94 - 1) > 1e-9:
        raise AssertionError("Recorded inflow does not reproduce T4 P7")
    po = {r["quantity"]: float(r["value"]) for r in read_csv(args.point_observed)}
    n = np.column_stack([den, den * (~flag)])
    k = np.column_stack([num, num * (~flag)])
    expected = [po["share_7d_baseline"], po["share_7d_excluding_corrected_top5"]]
    np.testing.assert_allclose(expected, [.97863857313775, .966562778752377], rtol=0, atol=1e-9)
    prov = dict(input_counts=str(Path(args.counts).resolve()), input_sha256=sha256(args.counts),
                point_observed=str(Path(args.point_observed).resolve()), point_observed_sha256=sha256(args.point_observed),
                top5=[w for w, f in zip(wallets, flag) if f])
    run_family("holding", ["baseline", "exclude_top5"],
               {"baseline": "all recorded inflow, departing within 7 days",
                "exclude_top5": "excluding the fixed corrected five largest recipients"},
               wallets, roles, n, k, Path(args.out), prov, points_expected=expected)


P1_COUNTS_MD5 = "d72d9db2b4474c0b941b7c2dbe00f369"  # p1_cohorts/exports/same_roster_wallet_counts.csv (P1 report, 2026-11-07 17:34)


def weekly(args):
    text = Path(args.counts).read_text(encoding="utf-8-sig")
    if hashlib.md5(Path(args.counts).read_bytes()).hexdigest() != P1_COUNTS_MD5:
        raise AssertionError("P1's same-roster export is not the pinned file")
    rows = read_csv(args.counts)
    # P1's export: the stability exporter's long format (variant, wallet, role, n_active, n_near, scope); variants baseline and
    # no_epsilon on the same 1,000 wallets and the same active weeks (definitions in its # header lines)
    by = {}
    for r in rows:
        v, w = r["variant"], r["wallet"].lower()
        if w in by.setdefault(v, {}):
            raise ValueError(f"Duplicate variant/wallet {v}/{w}")
        by[v][w] = (r["role"], int(r["n_active"]), int(r["n_near"]))
    if set(by) != {"baseline", "no_epsilon"}:
        raise ValueError(f"Expected variants baseline and no_epsilon: {sorted(by)}")
    wallets = sorted(by["baseline"])
    if len(wallets) != 1000 or sorted(by["no_epsilon"]) != wallets:
        raise AssertionError("Expected the same 1,000-wallet corrected roster in both variants")
    if any(by["baseline"][w][:2] != by["no_epsilon"][w][:2] for w in wallets):
        raise AssertionError("Roles or active-week counts differ between variants (not a same-roster pairing)")
    roles = np.array([by["baseline"][w][0] for w in wallets])
    act = np.array([by["baseline"][w][1] for w in wallets])
    kb = np.array([by["baseline"][w][2] for w in wallets])
    kn = np.array([by["no_epsilon"][w][2] for w in wallets])
    if act.sum() != 49617 or np.any(kb > act) or np.any(kn > act) or np.any(kb < 0) or np.any(kn < 0):
        raise AssertionError("Corrected active-week total is not 49,617 or counts are invalid")
    if kb.sum() != 34839 or kn.sum() != 34811:
        raise AssertionError("Near counts do not reproduce P1's report (34,839 and 34,811)")
    n = np.column_stack([act, act])
    k = np.column_stack([kb, kn])
    prov = dict(input_counts=str(Path(args.counts).resolve()), input_sha256=sha256(args.counts),
                input_header=[line for line in text.splitlines() if line.startswith("#")])
    run_family("weekly", ["baseline", "no_epsilon"],
               {"baseline": "recoded I < 0.1 (M_S), stablecoin-active observations",
                "no_epsilon": "unrecoded I < 0.1 (M_S_raw), same roster and observations"},
               wallets, roles, n, k, Path(args.out), prov)


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    sub = ap.add_subparsers(dest="cmd", required=True)
    h = sub.add_parser("holding")
    h.add_argument("counts")
    h.add_argument("point_observed")
    h.add_argument("out")
    w = sub.add_parser("weekly")
    w.add_argument("counts")
    w.add_argument("out")
    a = ap.parse_args()
    holding(a) if a.cmd == "holding" else weekly(a)


if __name__ == "__main__":
    main()
