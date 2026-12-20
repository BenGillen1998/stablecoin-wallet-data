"""Illustrative receipts and allocations, not empirical data.

Amounts are USD millions of USDC; hours run from the first illustrated arrival.
All four arrivals are observed within the 34-hour illustration, with inflow of
120 and outflow of 95. The separate weekly-example exports retain inflow of
100 and outflow of 95 for draw_weekly_cascade.py.
The second outflow combines immediate turnover and older inventory. A later
orange receipt remains held while older purple and blue amounts depart.
"""
from dataclasses import dataclass


@dataclass(frozen=True)
class Receipt:
    key: str
    amount: int
    hour: int
    block: str
    transaction: str


@dataclass(frozen=True)
class Outflow:
    key: str
    amount: int
    hour: int
    block: str
    transaction: str


RECEIPTS = (
    Receipt('O', 20, 0, 'block-0', 'tx-O'),
    Receipt('A', 60, 10, 'block-10', 'tx-A'),
    Receipt('B', 30, 16, 'block-16', 'tx-B'),
    Receipt('C', 10, 19, 'block-19', 'tx-C'),
)
OUTFLOWS = (
    Outflow('out-1', 40, 10, 'block-10', 'tx-A'),
    Outflow('out-2', 40, 16, 'block-16', 'tx-B'),
    Outflow('out-3', 15, 22, 'block-22', 'tx-D'),
)
FOLLOWUP_HOURS = 34


def reconstruct():
    """Allocate each outflow: same transaction, then FIFO.

    All receipts within a block precede its illustrated outflow. Return records
    (receipt, destination, amount, elapsed hours, censored), in matching order.
    """
    remaining = {r.key: r.amount for r in RECEIPTS}
    records = []
    for out in OUTFLOWS:
        eligible = [r for r in RECEIPTS if r.hour <= out.hour and remaining[r.key]]
        eligible.sort(key=lambda r: (
            0 if r.transaction == out.transaction else 1,
            r.hour, RECEIPTS.index(r),
        ))
        need = out.amount
        for receipt in eligible:
            amount = min(need, remaining[receipt.key])
            if amount:
                records.append((receipt.key, out.key, amount,
                                out.hour - receipt.hour, False))
                remaining[receipt.key] -= amount
                need -= amount
            if not need:
                break
        assert need == 0, f'Unfunded outflow: {out.key}'
    for receipt in RECEIPTS:
        if remaining[receipt.key]:
            records.append((receipt.key, 'held', remaining[receipt.key],
                            FOLLOWUP_HOURS - receipt.hour, True))
    return tuple(records)


ALLOCATIONS = reconstruct()
OLDER_LOT = sum(r.amount for r in RECEIPTS if r.hour < 0)
ILLUSTRATED_IN = sum(r.amount for r in RECEIPTS)
ILLUSTRATED_OUT = sum(o.amount for o in OUTFLOWS)
REMAINING = sum(a[2] for a in ALLOCATIONS if a[4])

# The separate weekly example keeps its own totals; it does not sum this timeline.
WEEKLY_IN = 100
WEEKLY_OUT = 95
GROSS_FLOW = WEEKLY_IN + WEEKLY_OUT
NET_INFLOW = WEEKLY_IN - WEEKLY_OUT
IMBALANCE = NET_INFLOW / GROSS_FLOW

# The drawing takes every amount and duration from these verified records.
assert ALLOCATIONS == (
    ('A', 'out-1', 40, 0, False),
    ('B', 'out-2', 30, 0, False),
    ('O', 'out-2', 10, 16, False),
    ('O', 'out-3', 10, 22, False),
    ('A', 'out-3', 5, 12, False),
    ('A', 'held', 15, 24, True),
    ('C', 'held', 10, 15, True),
)
assert (WEEKLY_IN, WEEKLY_OUT, GROSS_FLOW, NET_INFLOW, IMBALANCE) == (100, 95, 195, 5, 5 / 195)
assert (OLDER_LOT, ILLUSTRATED_IN, ILLUSTRATED_OUT, REMAINING) == (0, 120, 95, 25)
assert ILLUSTRATED_IN == ILLUSTRATED_OUT + REMAINING
assert all(0 <= r.hour <= FOLLOWUP_HOURS for r in RECEIPTS)
assert all(0 <= o.hour <= FOLLOWUP_HOURS for o in OUTFLOWS)
for receipt in RECEIPTS:
    assert sum(a[2] for a in ALLOCATIONS if a[0] == receipt.key) == receipt.amount
for out in OUTFLOWS:
    assert sum(a[2] for a in ALLOCATIONS if a[1] == out.key) == out.amount
assert sum(a[2] * a[3] for a in ALLOCATIONS) == 950
assert sum(a[2] * a[3] for a in ALLOCATIONS) == (
    sum(r.amount * (FOLLOWUP_HOURS - r.hour) for r in RECEIPTS)
    - sum(o.amount * (FOLLOWUP_HOURS - o.hour) for o in OUTFLOWS)
)
