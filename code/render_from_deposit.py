#!/usr/bin/env python3
"""Render the eight paper figures from the public stablecoin wallet deposit.

Run python code/render_from_deposit.py --output build/figures from the checkout.
Figures 1 and 6 are schematics. Figure 8 uses the deposited event estimates
and confidence limits. This command does not refit models.
"""

import argparse
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd


HERE = Path(__file__).resolve().parent
ROOT = HERE.parent


def read(name):
    return pd.read_csv(ROOT / name, float_precision="round_trip")


def weekly_inputs(folder, roster):
    """Construct the weekly distributions and calendar series for Figures 2, 3 and 5."""
    weeks = read("weekly/weekly.csv").join(roster, on="wallet_id", validate="m:1")
    if weeks.category.isna().any() or weeks.duplicated(["wallet_id", "week_start"]).any():
        raise ValueError("Expected one row per wallet-week, with a known category.")

    # Each imbalance is missing when the corresponding asset is inactive.
    ether = weeks.ether_imbalance.notna()
    active = weeks.stablecoin_imbalance.notna()
    flow = weeks.stablecoin_in_usd + weeks.stablecoin_out_usd
    # Check the counts used in the original Figure 2 activity schematic.
    counts = (len(weeks), (ether | active).sum(), (ether ^ active).sum(),
              ether.sum(), active.sum())
    if counts != (122511, 112603, 64024, 111565, 49617) or not active.equals(flow > 0):
        raise ValueError("The panel does not match the Figure 2 activity counts.")

    # The small histogram uses half-log10-dollar bins, pooling the two tails.
    cuts = np.arange(1.5, 10, 0.5)
    bins = np.searchsorted(cuts, np.log10(flow[active]), side="right")
    pd.DataFrame({
        "role": "All", "bin_index": np.arange(1, len(cuts) + 2),
        "weeks": np.bincount(bins, minlength=len(cuts) + 1),
    }).to_csv(folder / "near_offsetting_by_gross_flow.csv", index=False)

    imbalance = weeks.stablecoin_imbalance.dropna()
    interior = imbalance[(imbalance > 0) & (imbalance < 1)]
    hist, edges = np.histogram(interior, bins=np.arange(51) / 50)
    pd.DataFrame({
        "role": "All", "lo": np.r_[0, edges[:-1], 1], "hi": np.r_[0, edges[1:], 1],
        "weeks": np.r_[imbalance.eq(0).sum(), hist, imbalance.eq(1).sum()],
    }).to_csv(folder / "imbalance_histogram.csv", index=False)

    # Figure 3 used an intermediate CSV with 15 significant digits. Match that
    # export before binning here only. At full precision, one Ether week moves
    # below 0.1 and 15 Ether weeks move below 1. Stablecoin counts are unchanged.
    rows = []
    for asset in ("Ether", "Stablecoin"):
        values = weeks[asset.lower() + "_imbalance"].dropna().map(lambda x: float(f"{x:.15g}"))
        for label, mask in [
            ("I = 0", values == 0), ("0 < I < 0.1", (values > 0) & (values < 0.1)),
            ("I >= 0.1", values >= 0.1), ("I = 1", values == 1),
        ]:
            rows.append(dict(asset=asset, binning="endpoint" if label == "I = 1" else "three bins",
                             bin=label, wallet_weeks=mask.sum(), denominator_count=len(values)))
    pd.DataFrame(rows).to_csv(folder / "imbalance_bins.csv", index=False)
    read("weekly/flow_bins.csv").rename(columns={
        "exactly_offsetting": "I_zero", "low_positive": "I_low",
        "high_interior": "I_middle", "one_sided": "I_one",
    }).to_csv(folder / "weekly-imbalance-by-flow-rank.csv", index=False)

    # Figure 5 is a complete category-by-week grid, including empty cells.
    calendar = pd.MultiIndex.from_product(
        [roster.category.unique(), sorted(weeks.week_start.unique())],
        names=["wallet_category", "week_start"],
    )
    panel = weeks.assign(active=active, flow=flow, balanced=weeks.stablecoin_imbalance < 0.1)
    grouped = panel.groupby(["category", "week_start"]).agg(
        eligible_wallets=("wallet_id", "size"), stablecoin_active_wallets=("active", "sum"),
        stablecoin_gross_flow_usd=("flow", "sum"), near_offsetting_wallets=("balanced", "sum"),
    )
    grouped.reindex(calendar, fill_value=0).to_csv(folder / "weekly-observed.csv")


def holding_inputs(folder, roster):
    """Pool dollars for the duration histogram, composition and timing plots."""
    amounts = read("holding/by_wallet.csv").join(roster, on="wallet_id", validate="1:1")
    if amounts.category.isna().any():
        raise ValueError("Missing category for an inflow recipient.")
    histogram = read("holding/positive_duration_histogram.csv")
    pooled = histogram.groupby(["log10_hours_lo", "log10_hours_hi"], as_index=False)[
        ["completed_usd", "censored_usd"]
    ].sum()
    pooled.assign(group="ALL").to_csv(folder / "duration_histogram_log10.csv", index=False)

    # The plot uses only the sums of these two fields over all arrival months.
    # Supply one aggregate row, excluding unallocated amounts from the denominator.
    pd.DataFrame([{
        "checked_inflow_usd": (amounts.inflow_usd - amounts.unallocated_usd).sum(),
        "same_block_usd": amounts.immediate_usd.sum(),
    }]).to_csv(folder / "same_block_share_by_arrival_month.csv", index=False)

    counts = roster.groupby("category").size().rename("addresses")
    counts.loc["All"] = len(roster)
    counts.rename_axis("wallet_role").to_csv(folder / "category-counts.csv")

    # Use all recorded inflow for each category, including outstanding amounts.
    sums = amounts.groupby("category")[["inflow_usd", "within_24h_usd", "within_7d_usd"]].sum()
    sums.loc["All"] = sums.sum()
    timing = pd.DataFrame({
        "inflow_usd_billion": sums.inflow_usd / 1e9,
        "within_24h_pct_all_inflow": 100 * sums.within_24h_usd / sums.inflow_usd,
        "within_7days_pct_all_inflow": 100 * sums.within_7d_usd / sums.inflow_usd,
    }).rename_axis("wallet_role")
    timing[["inflow_usd_billion"]].to_csv(folder / "composition-role-timing.csv")
    timing.to_csv(folder / "role-timing.csv")


def event_inputs(folder):
    """Translate Figure 8's deposited intervals to the renderer's column names."""
    events = read("results/market_events.csv")
    pd.DataFrame({
        "event": events.event_id, "contrast": "fixed_gross_flow", "model": "three-part logit-normal",
        "family_size": events.imbalance_family_size, "confidence_level": 0.95,
        "n_ok": events.imbalance_bootstrap_draws, "mean_I_change_hat_pp": events.imbalance_change_pp,
        "primary_ci_low_pp": events.imbalance_lower_pp, "primary_ci_high_pp": events.imbalance_upper_pp,
    }).to_csv(folder / "event-means.csv", index=False)
    # The drawing code accepts percent changes and converts them back to ratios.
    pd.DataFrame({
        "event": events.event_id, "family_size": events.flow_family_size, "confidence_level": 0.95,
        "n_ok": events.flow_bootstrap_draws, "interval_method": "sup-t over twenty-four event coefficients",
        "mean_flow_change_pct": 100 * (events.flow_ratio - 1),
        "ci_low_pct": 100 * (events.flow_ratio_lower - 1),
        "ci_high_pct": 100 * (events.flow_ratio_upper - 1),
    }).to_csv(folder / "event-flows.csv", index=False)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=ROOT / "build" / "figures",
                        help="Destination for figure PDFs (default: build/figures in the checkout)")
    parser.add_argument("--figures", nargs="+", choices=list("12345678"), default=list("12345678"),
                        help="One or more figure numbers (default: all eight)")
    args = parser.parse_args()
    with TemporaryDirectory() as temporary:
        folder = Path(temporary) / "figure_inputs"
        folder.mkdir()
        if set(args.figures).intersection("23457"):
            roster = read("weekly/wallets.csv").set_index("wallet_id", verify_integrity=True)
            # Original plotting code uses these internal keys for category colors.
            roster["category"] = roster.category.replace({
                "Centralized exchange": "Centralised exchange", "Other identified": "Other labelled",
            })
            if set(args.figures).intersection("235"):
                weekly_inputs(folder, roster)
            if set(args.figures).intersection("247"):
                holding_inputs(folder, roster)
        if "8" in args.figures:
            event_inputs(folder)
        subprocess.run([sys.executable, str(HERE / "figures" / "render.py"),
                        "--data-root", temporary, "--output", str(args.output.resolve()),
                        "--figures", *args.figures], check=True)


if __name__ == "__main__":
    main()
