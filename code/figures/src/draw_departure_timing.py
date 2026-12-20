#!/usr/bin/env python3
"""Descriptive holding times by category using transaction-first FIFO exports in adopted-20261124-data/role-timing.csv. Each segment uses all recorded category inflow; the remainder includes later departures and incomplete follow-up. No new model fitting or inference."""
from __future__ import annotations

import argparse
import csv
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.patches import Patch
import numpy as np

from empirical_figure_style import apply_style, INK, MUTED, GRID, ROLE_ORDER, ROLE_LABELS, TIMING_COLOURS, HATCH_GREY

ROOT = Path(__file__).resolve().parent
ALIASES = {'DeFi and token contracts': 'DeFi/token contracts', 'Other identified': 'Other labelled'}
# Timing, rather than wallet category, determines the fill in this display.


def load_rows(source: Path) -> list[dict[str, str]]:
    with source.open(newline='') as stream:
        rows = list(csv.DictReader(stream))
    indexed: dict[str, dict[str, str]] = {}
    for row in rows:
        role = ALIASES.get(row['wallet_role'], row['wallet_role'])
        if role == 'All':
            continue
        if role in indexed:
            raise ValueError(f'Duplicate wallet category: {role}')
        day = float(row['within_24h_pct_all_inflow'])
        week = float(row['within_7days_pct_all_inflow'])
        if not 0 <= day <= week <= 100:
            raise ValueError(f'Invalid cumulative departure percentages: {role}')
        indexed[role] = row
    if set(indexed) != set(ROLE_ORDER):
        raise ValueError('Expected exactly the six shared wallet categories.')
    return [indexed[role] for role in ROLE_ORDER]


def draw(output: Path, source: Path, preview: Path | None = None) -> None:
    apply_style()
    rows = load_rows(source)
    day = np.array([float(r['within_24h_pct_all_inflow']) for r in rows])
    week = np.array([float(r['within_7days_pct_all_inflow']) for r in rows])
    segments = (day, week - day, 100 - week)
    if not np.allclose(np.sum(segments, axis=0), 100):
        raise ValueError('Timing segments must sum to 100% within each category.')

    fig = plt.figure(figsize=(6.5, 3.1))
    ax = fig.add_axes([.255, .29, .725, .49])
    y = np.arange(len(rows))
    left = np.zeros(len(rows))
    for j, (width, colour) in enumerate(zip(segments, TIMING_COLOURS)):
        ax.barh(y, width, left=left, height=.60, color=colour,
                edgecolor=HATCH_GREY if j == 2 else 'white', linewidth=.55, zorder=3,
                hatch='///' if j == 2 else None)
        left += width
    # A fine perimeter keeps pale final segments visible in print.
    ax.barh(y, 100, height=.60, facecolor='none', edgecolor=HATCH_GREY,
            linewidth=.45, zorder=4)
    ax.set_xlim(0, 100)
    ax.set_ylim(len(rows) - .55, -.55)
    ax.set_yticks(y, labels=[ROLE_LABELS[role] for role in ROLE_ORDER])
    ax.tick_params(axis='y', length=0, pad=7)
    ax.set_xticks([0, 25, 50, 75, 100])
    ax.tick_params(axis='x', length=3, pad=4)
    ax.set_xlabel('Share of stablecoin inflow (%)', fontsize=8.5,
                  labelpad=5)
    ax.grid(axis='x', color=GRID, linewidth=.5, zorder=0)
    ax.set_axisbelow(True)
    for side in ('top', 'right', 'left'):
        ax.spines[side].set_visible(False)
    ax.spines['bottom'].set_color(MUTED)
    ax.spines['bottom'].set_linewidth(.6)

    handles = [
        Patch(facecolor=TIMING_COLOURS[0], edgecolor='none',
              label='Within 24 hours'),
        Patch(facecolor=TIMING_COLOURS[1], edgecolor='none',
              label='After 24 hours, within 7 days'),
        Patch(facecolor=TIMING_COLOURS[2], edgecolor=HATCH_GREY, linewidth=.45,
              hatch='///', label='Remainder'),
    ]
    fig.legend(handles=handles, loc='lower left', bbox_to_anchor=(.25, .005),
               ncol=1, fontsize=8.1, handlelength=1.5, handleheight=.8,
               handletextpad=.65, labelspacing=.38, borderaxespad=0)
    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, bbox_inches='tight', pad_inches=.04, metadata={
        'Title': 'Stablecoin holding times by wallet category',
        'Subject': 'Within-category corrected all-inflow accounting shares; not survival estimates',
        'Creator': 'assets/draw_departure_timing.py (Matplotlib)',
        'CreationDate': None, 'ModDate': None,
    })
    if preview is not None:
        preview.parent.mkdir(parents=True, exist_ok=True)
        fig.savefig(preview, dpi=180, bbox_inches='tight', pad_inches=.04)
    plt.close(fig)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--source', type=Path,
                        default=ROOT / 'adopted-20261124-data' / 'role-timing.csv')
    parser.add_argument('--output', type=Path,
                        default=ROOT / 'fig_departure_timing.pdf')
    parser.add_argument('--preview', type=Path)
    args = parser.parse_args()
    draw(args.output, args.source, args.preview)
    print(args.output)


if __name__ == '__main__':
    main()
