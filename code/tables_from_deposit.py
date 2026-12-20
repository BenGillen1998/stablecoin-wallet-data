"""Build the six paper tables as CSV files using the public deposit.

Tables 1 and 2 use observed data. Table 3 and the robustness tables use the
deposited model outputs. Run verify.py to check bootstrap inference separately.
"""
import argparse
import csv
from collections import Counter
from math import floor, fsum, log10
from pathlib import Path
from statistics import median

ROOT = Path(__file__).resolve().parents[1]
GROUPS = ["Centralized exchange", "Market maker", "DeFi/token contracts",
          "Bridge", "Other identified", "Unidentified"]
NONBRIDGE = [g for g in GROUPS if g != "Bridge"]


def read(name):
    with (ROOT / (name + ".csv")).open(encoding="utf-8", newline="") as f:
        yield from csv.DictReader(f)


def table1():
    weeks, periods = set(), set()
    counts = Counter()
    flows, imbalance = [], []
    for row in read("weekly/weekly"):
        weeks.add(row["week_start"])
        periods.add(row["period_id"])
        eth = row["ether_imbalance"] != ""
        stable = row["stablecoin_imbalance"] != ""
        counts[eth, stable] += 1
        if stable:
            flows.append(float(row["stablecoin_in_usd"]) + float(row["stablecoin_out_usd"]))
            imbalance.append(float(row["stablecoin_imbalance"]))
    n = sum(counts.values())
    inactive = counts[False, False]
    active = n - inactive
    yield ["Measure", "Value", "Denominator (wallet-weeks)"]
    yield ["Calendar weeks", len(weeks), ""]
    yield ["Wallet observation periods", len(periods), ""]
    yield ["Weekly observations", n, ""]
    yield ["Active (%)", f"{100 * active/n:.1f}", n]
    yield ["Inactive (%)", f"{100 * inactive/n:.1f}", n]
    for label, key in [("Ether only", (True, False)), ("Ether and stablecoins", (True, True)),
                       ("Stablecoins only", (False, True))]:
        yield [label + " (%)", f"{100 * counts[key]/active:.1f}", active]
    ns = len(flows)
    yield ["Mean total flow (USD million)", f"{fsum(flows)/ns/1e6:.0f}", ns]
    yield ["Median imbalance", f"{median(imbalance):.3f}", ns]
    yield ["Exactly offsetting flows (%)", f"{100 * imbalance.count(0)/ns:.1f}", ns]
    yield ["One-sided flows (%)", f"{100 * imbalance.count(1)/ns:.1f}", ns]


def table2():
    wallets = list(read("holding/by_wallet"))

    def total(field):
        return fsum(float(row[field]) for row in wallets)

    inflow = total("inflow_usd")
    yield ["Measure", "Value"]
    yield ["All recorded inflow (USD billion)", f"{inflow/1e9:.1f}"]
    for label, field in [("Same-block departures", "immediate_usd"),
                         ("Departures after the arrival block", "later_departure_usd"),
                         ("Within 24 hours", "within_24h_usd"),
                         ("Within 7 days", "within_7d_usd"),
                         ("Held at observation end", "censored_usd")]:
        yield [label + " (%)", f"{100 * total(field)/inflow:.1f}"]


def display(value, unit):
    x = float(value)
    if unit == "percentage_points":
        return f"{x:.1f}"
    if unit != "ratio" or x <= 0:
        raise ValueError((x, unit))
    if x < .001 or x >= 1000:
        return f"{x:.1e}"
    decimals = 1 - floor(log10(x))
    return f"{round(x, decimals):.{max(0, decimals)}f}"


def table3():
    outcomes = ["mean_total_flow", "balanced_probability",
                "immediate_departure_probability", "median_positive_holding_time"]
    rows = {(r["category_a"], r["outcome"]): r
            for r in read("results/category_comparisons") if r["category_b"] == "Bridge"}
    yield ["Category vs Bridge", "Statistic", "Total flow (ratio)", "Balanced (pp)",
           "Immediate departure (pp)", "Median positive holding time (ratio)"]
    for group in NONBRIDGE:
        estimates, intervals = [], []
        for outcome in outcomes:
            r = rows[group, outcome]
            p = float(r["adjusted_p"])
            stars = "**" if p < .01 else "*" if p < .05 else ""
            point, lo, hi = (display(r[k], r["unit"]) for k in ("estimate", "lower", "upper"))
            estimates.append(point + stars)
            intervals.append(f"[{lo}, {hi}]")
        yield [group, "Estimate", *estimates]
        yield [group, "Simultaneous 95% CI", *intervals]


def robustness(name, groups, fields):
    by_spec = {}
    for row in read("results/" + name + "_robustness"):
        key = (row["panel"], row["specification"])
        values = by_spec.setdefault(key, {})
        if row["category"] in values or row.get("reference", "Bridge") != "Bridge":
            raise ValueError(row)
        values[row["category"]] = row
    yield ["Panel", "Specification", *(f"{label} - {g}" for label, _, _ in fields for g in groups)]
    for key, values in by_spec.items():
        if set(values) != set(groups):
            raise ValueError(key)
        yield [*key, *(format(float(values[g][field]), fmt)
                       for _, field, fmt in fields for g in groups)]


def contracts():
    order = "USDC USDT DAI BUSD USDe TUSD FDUSD USDP FRAX crvUSD sUSD GUSD LUSD MIM PYUSD GHO DOLA USDD alUSD WETH"
    yield ["Token", "Ethereum contract"]
    for r in sorted(read("token_contracts"), key=lambda x: order.split().index(x["symbol"])):
        yield [r["symbol"], r["token_address"]]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", required=True, type=Path, help="New output directory")
    out = parser.parse_args().output
    out.mkdir(parents=True, exist_ok=False)
    b1 = robustness("weekly", GROUPS + ["All"], [("Balanced (%)", "balanced_pct", ".1f")])
    b2 = robustness("holding", NONBRIDGE, [
        ("Immediate departure vs Bridge (pp)", "immediate_difference_pp", ".1f"),
        ("Positive log median ratio vs Bridge", "positive_log_median_ratio", ".2f")])
    for key, rows in [("1", table1()), ("2", table2()), ("3", table3()),
                      ("B1", b1), ("B2", b2), ("S1.1", contracts())]:
        path = out / f"table_{key}.csv"
        with path.open("x", encoding="utf-8", newline="") as f:
            csv.writer(f).writerows(rows)
        print(path)


if __name__ == "__main__":
    main()
