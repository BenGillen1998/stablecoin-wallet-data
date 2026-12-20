"""Check the deposited CSVs using Python 3.10+ and the standard library."""
import csv
import hashlib
from collections import Counter, defaultdict
from datetime import date, timedelta
from math import exp, fsum, isclose
from pathlib import Path
from statistics import mean, median, stdev

ROOT = Path(__file__).resolve().parent


def require(condition, message):
    if not condition:
        raise ValueError(message)


def same(actual, target, label, absolute=1e-8):
    require(isclose(actual, target, rel_tol=1e-10, abs_tol=absolute),
            f"{label}: found {actual}, expected {target}")


def read(name):
    with (ROOT / (name + ".csv")).open(encoding="utf-8", newline="") as stream:
        yield from csv.DictReader(stream)


def check_files():
    checks = (ROOT / "SHA256SUMS").read_text(encoding="ascii").splitlines()
    for line in checks:
        digest, name = line.split("  ", 1)
        require(hashlib.sha256((ROOT / name).read_bytes()).hexdigest() == digest, name)
    print(f"Verified {len(checks)} file checksums.")


def weekly():
    roster = {r["wallet_id"]: r["category"] for r in read("weekly/wallets")}
    require(len(roster) == 1000 and len(set(roster.values())) == 6, "wallet roster")
    calendar = [r["week_start"] for r in read("weekly/calendar")]
    require(calendar == [(date(2020, 1, 6) + timedelta(weeks=i)).isoformat()
                         for i in range(260)], "calendar")
    weeks = {day: i for i, day in enumerate(calendar)}
    seen = set()
    periods = {}
    flags = Counter()
    active_by_week = Counter()
    flows = []
    balance = defaultdict(list)
    for record in read("weekly/weekly"):
        wallet, day = record["wallet_id"], record["week_start"]
        require((wallet, day) not in seen, "duplicated wallet-week")
        seen.add((wallet, day))
        origin = (wallet, weeks[day] - int(record["age_weeks"]))
        require(periods.setdefault(record["period_id"], origin) == origin, "period age")
        active = []
        for asset in ("ether", "stablecoin"):
            amount_in = float(record[asset + "_in_usd"])
            amount_out = float(record[asset + "_out_usd"])
            ratio = record[asset + "_imbalance"]
            total = amount_in + amount_out
            active.append(total > 0)
            if total == 0:
                require(ratio == "", "undefined ratio should be blank")
                continue
            x = float(ratio)
            same(x, abs(amount_in - amount_out) / total, "imbalance", 1e-14)
            if asset == "stablecoin":
                active_by_week[day] += 1
                balance[roster[wallet]].append(x)
                flows.append((total, x))
        flags[tuple(active)] += 1
    require(len(seen) == 122511 and len(periods) == 1163, "weekly panel dimensions")
    require(flags == {(False, False): 9908, (True, False): 62986,
                      (True, True): 48579, (False, True): 1038}, "participation")
    values = [x for total, x in flows]
    balance["All"] = values
    require((len(values), values.count(0), values.count(1)) == (49617, 4427, 4514),
            "Table 1 endpoints")
    require(round(mean(total for total, _ in flows) / 1e6) == 232, "mean total flow")
    require(round(median(values), 3) == 0.023, "median weekly imbalance")
    count = sum(x < .1 for x in values)
    require(count == 34811, "balanced weeks")
    print(f"Table 1: {len(seen):,} wallet-weeks, {count:,}/{len(values):,} balanced "
          f"among stablecoin-active weeks ({100 * count / len(values):.1f}%).")

    flows.sort()
    start = 0
    for row in read("weekly/flow_bins"):
        stop = start + int(row["observations"])
        part = flows[start:stop]
        same(part[0][0], float(row["flow_min_usd"]), "bin minimum")
        same(part[-1][0], float(row["flow_max_usd"]), "bin maximum")
        for column, condition in [("exactly_offsetting", lambda x: x == 0),
                                  ("low_positive", lambda x: 0 < x < .1),
                                  ("high_interior", lambda x: .1 <= x < 1),
                                  ("one_sided", lambda x: x == 1)]:
            require(sum(condition(x) for _, x in part) == int(row[column]), column)
        start = stop
    require(start == len(flows), "Figure 3 bins")
    print("Figure 3: reproduced the four imbalance counts in every total-flow group.")
    return roster, active_by_week, balance


def holding(roster):
    wallets = list(read("holding/by_wallet"))
    tokens = list(read("holding/by_token"))
    months = list(read("holding/by_month"))
    bins = list(read("holding/positive_duration_histogram"))
    contracts = list(read("token_contracts"))
    require(len({r["wallet_id"] for r in wallets}) == len(wallets) == 642, "recipients")
    require(len(contracts) == 22 and len(months) == 60 and len(tokens) == 19, "coverage")
    require({r["symbol"] for r in contracts if r["is_weth"] == "FALSE"} ==
            {r["token"] for r in tokens}, "token identifiers")

    def total(rows, key):
        return fsum(float(r[key + "_usd"]) for r in rows)

    for row in wallets:
        explained = sum(float(row[key + "_usd"]) for key in
                        ["immediate", "later_departure", "censored", "unallocated"])
        require(abs(explained - float(row["inflow_usd"])) < .01, "wallet accounting")
    inflow = total(wallets, "inflow")
    for key in ("inflow", "immediate", "later_departure", "censored",
                "within_1h", "within_24h", "within_7d"):
        require(abs(total(wallets, key) - total(tokens, key)) < .1, key)
    for key in ("inflow", "same_transaction", "immediate"):
        require(abs(total(wallets, key) - total(months, key)) < .1, key)
    require(abs(total(bins, "completed") - total(wallets, "later_departure")) < .1,
            "positive completed dollars")
    require(abs(total(bins, "censored") - total(wallets, "censored")) < .1, "censored dollars")
    percentages = [100 * total(wallets, field) / inflow for field in
                   ("immediate", "later_departure", "within_24h", "within_7d", "censored")]
    require([round(p, 1) for p in percentages] == [25.0, 74.9, 76.3, 97.9, .1],
            "Table 2 shares")
    print(f"Table 2: {inflow / 1e9:,.1f} billion USD received. Departure shares "
          f"{percentages[0]:.1f}% in the arrival block, {percentages[2]:.1f}% by 24 h, "
          f"{percentages[3]:.1f}% by 7 days.")
    print("Figures 4 and 7: category, wallet count, inflow share, out by 24 h, out by 7 days")
    for category, n in sorted(Counter(roster.values()).items()):
        group = [r for r in wallets if roster[r["wallet_id"]] == category]
        received = total(group, "inflow")
        print(f"  {category:22} {n:3}   {received / inflow:6.2%}  "
              f"{total(group, 'within_24h') / received:6.2%}  "
              f"{total(group, 'within_7d') / received:6.2%}")


def comparisons(balance):
    draws = defaultdict(lambda: defaultdict(dict))
    for r in read("results/category_bootstrap"):
        draws[r["outcome"]][int(r["draw_id"])][r["category"]] = float(r["value"])
    estimates = list(read("results/category_comparisons"))
    require(len(estimates) == 60 and len(draws) == 4, "Table 3 dimensions")
    bridge = {}
    for outcome, data in draws.items():
        pairs = [r for r in estimates if r["outcome"] == outcome]
        require(len(pairs) == 15 and len(data) == 501, "category pairs and draws")

        def differences(draw):
            return [draw[r["category_a"]] - draw[r["category_b"]] for r in pairs]

        point = differences(data[0])
        samples = [differences(d) for i, d in data.items() if i]
        sd = list(map(stdev, zip(*samples)))
        maxima = [max(abs(v - p) / s for v, p, s in zip(row, point, sd)) for row in samples]
        cutoff = sorted(maxima)[475]
        for r, p, s in zip(pairs, point, sd):
            for k, x in [("estimate", p), ("lower", p - cutoff*s), ("upper", p + cutoff*s)]:
                y = exp(x) if r["unit"] == "ratio" else max(-100, min(100, 100*x))
                same(y, float(r[k]), outcome + " " + k)
            adjusted = (1 + sum(t >= abs(p/s) for t in maxima)) / 501
            same(adjusted, float(r["adjusted_p"]), "adjusted p")
            if r["category_b"] == "Bridge":
                bridge[outcome, r["category_a"]] = float(r["estimate"])
    require(len(bridge) == 20, "Table 3 bridge comparisons")
    for r in read("results/holding_robustness"):
        if r["panel"] == "Baseline":
            c = r["category"]
            same(float(r["immediate_difference_pp"]),
                 bridge["immediate_departure_probability", c], "B.2 immediate")
            same(exp(float(r["positive_log_median_ratio"])),
                 bridge["median_positive_holding_time", c], "B.2 positive")
    for r in read("results/weekly_robustness"):
        c = r["category"]
        if r["panel"] == "Baseline" or r["specification"].startswith("Balance definition"):
            threshold = float(r["imbalance_threshold"])
            expected = mean(x < threshold for x in balance[c]) * 100
            same(expected, float(r["balanced_pct"]), "B.1 observed balance")
        if r["specification"].startswith("Logit-normal") and c != "All":
            # Independent fitted exports differ by less than 0.000001 percentage point.
            same(100*draws["balanced_probability"][0][c], float(r["balanced_pct"]),
                 "B.1 fitted balance", absolute=1e-6)
    print("Table 3: all 60 pairwise estimates, intervals and adjusted p-values reproduced.")
    print("Tables B.1 and B.2: checked baselines and alternative balance cutoffs.")


def events(by_week):
    flows = list(read("results/event_flow_bootstrap"))
    changes = list(read("results/event_imbalance_bootstrap"))
    for r in read("results/market_events"):
        event = r["event_id"]
        n = sum(v for k, v in by_week.items() if r["first_monday"] <= k <= r["last_monday"])
        require(n == int(r["active_wallet_weeks"]), "event window count")
        sd = stdev(float(row[event]) for row in flows)
        same(sd, float(r["log_flow_bootstrap_sd"]), event + " standard deviation")
        sample = sorted(float(row[event]) for row in changes)
        require(len(sample) == 5000 and len(flows) == 500, "event draws")
        for col, sign in [("lower", -1), ("upper", 1)]:
            factor = exp(sign * sd * float(r["flow_critical_value"]))
            same(float(r["flow_ratio"])*factor, float(r["flow_ratio_" + col]), event)
            q = .025 / 6 if sign == -1 else 1 - .025 / 6
            position = (len(sample) - 1) * q
            i = int(position)
            limit = sample[i] + (position - i) * (sample[i + 1] - sample[i])
            same(limit, float(r["imbalance_" + col + "_pp"]), event + " imbalance")
    print("Figure 8: checked all windows and both sets of intervals "
          "using the supplied total-flow critical value.")


if __name__ == "__main__":
    check_files()
    roster, active_by_week, balance = weekly()
    holding(roster)
    comparisons(balance)
    events(active_by_week)
