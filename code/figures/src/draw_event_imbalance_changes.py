#!/usr/bin/env python3
"""Event changes in mean imbalance and conditional mean total flow.

Imbalance holds total flow fixed and uses Bonferroni intervals across the six
reported event contrasts, recalculated from the existing 5,000 draws. Total flow uses the existing
500-draw sup-t intervals across twenty-four event coefficients, transformed from
mean ratios to percentage changes. Coverage is separate across panels.
This script changes presentation only; it does not refit either model.
Use --relative for percentage changes in mean imbalance, with intervals derived
from paired event/reference means in every bootstrap sample.
Use --flow-ratio for conditional mean total-flow ratios (event/baseline).
"""
from __future__ import annotations

import argparse
import csv
import math
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.ticker import FixedLocator

from empirical_figure_style import apply_style, BLUE, INK, MUTED, RULE

ASSET_DIR = Path(__file__).resolve().parent
EVENTS = ('E1', 'E2', 'E3', 'E4', 'E5', 'E6')
LABELS = ('COVID crash\nMar 2020',
          'Ether price peak\nNov 2021',
          'TerraUSD collapse\nMay 2022',
          'Ethereum Merge\nSep 2022',
          'FTX failure\nNov 2022',
          'USDC depeg\nMar 2023')


def load(path: Path, relative: bool = False) -> list[dict]:
    with path.open(encoding='utf-8', newline='') as stream:
        records = list(csv.DictReader(line for line in stream if not line.startswith('#')))
    selected = [row for row in records if row['contrast'] == 'fixed_gross_flow']
    if len(records) != 6 or len(selected) != 6 or {row['event'] for row in selected} != set(EVENTS):
        raise ValueError('Expected only the six fixed-flow event contrasts; legacy mixed families are not accepted.')
    by_event = {row['event']: row for row in selected}
    rows = []
    for event, label in zip(EVENTS, LABELS):
        source = by_event[event]
        if source.get('model') != 'three-part logit-normal':
            raise ValueError('The event figure requires the adopted logit-normal event predictions.')
        if (int(source['family_size']) != 6 or float(source['confidence_level']) != .95
                or int(source['n_ok']) != 5000):
            raise ValueError('Unexpected interval family, confidence level, or bootstrap count.')
        if relative:
            if source.get('measure') != 'relative_change_in_mean_imbalance':
                raise ValueError('Relative changes require paired-mean bootstrap percentage intervals.')
            if not 0 < float(source['baseline_mean_I']) < 1:
                raise ValueError('The fitted baseline mean must be strictly positive.')
            estimate = float(source['mean_I_relative_change_pct'])
            lower = float(source['primary_ci_low_pct'])
            upper = float(source['primary_ci_high_pct'])
        else:
            estimate = float(source['mean_I_change_hat_pp'])
            lower = float(source['primary_ci_low_pp'])
            upper = float(source['primary_ci_high_pp'])
        if not all(math.isfinite(v) for v in (estimate, lower, upper)) or not lower <= estimate <= upper:
            raise ValueError('Invalid estimate or interval: ' + event)
        rows.append({'event': event, 'label': label, 'estimate': estimate,
                     'lower': lower, 'upper': upper})
    return rows


def load_flow(path: Path, ratio: bool = False) -> list[dict]:
    with path.open(encoding='utf-8', newline='') as stream:
        records = list(csv.DictReader(line for line in stream if not line.startswith('#')))
    if len(records) != 6 or {row['event'] for row in records} != set(EVENTS):
        raise ValueError('Expected one total-flow comparison for each event.')
    by_event = {row['event']: row for row in records}
    rows = []
    for event, label in zip(EVENTS, LABELS):
        source = by_event[event]
        if (int(source['family_size']) != 24 or float(source['confidence_level']) != .95
                or int(source['n_ok']) != 500
                or source['interval_method'] != 'sup-t over twenty-four event coefficients'):
            raise ValueError('Unexpected total-flow interval provenance.')
        estimate = float(source['mean_flow_change_pct'])
        lower, upper = float(source['ci_low_pct']), float(source['ci_high_pct'])
        if not all(math.isfinite(v) for v in (estimate, lower, upper)) or not -100 < lower <= estimate <= upper:
            raise ValueError('Invalid total-flow estimate or interval: ' + event)
        if ratio:
            estimate, lower, upper = (1 + value / 100 for value in (estimate, lower, upper))
        rows.append({'event': event, 'label': label, 'estimate': estimate,
                     'lower': lower, 'upper': upper})
    return rows


def draw(output: Path, source: Path, flow_source: Path,
         flow_first: bool = True, explicit_baseline_labels: bool = False,
         relative: bool = False, flow_ratio: bool = False):
    imbalance, flow = load(source, relative), load_flow(flow_source, flow_ratio)
    apply_style()
    fig, axes = plt.subplots(1, 2, figsize=(6.5, 3.65), sharey=True)
    fig.subplots_adjust(left=.235, right=.985, bottom=.16, top=.84, wspace=.28)
    imbalance_axis = ('%', (-35,30), [-30,-15,0,15,30]) if relative else ('percentage points', (-9,8), [-8,-4,0,4,8])
    panels=[(imbalance,'Mean imbalance',*imbalance_axis),
            (flow,'Total flow','%',(.5,3.5) if flow_ratio else (-50,240),
             [1,2,3] if flow_ratio else [0,100,200])]
    if flow_first:
        panels.reverse()
    for ax, letter, (rows, name, unit, limits, ticks) in zip(axes,'ab',panels):
        title=f'({letter}) {name}'
        if name == 'Total flow' and flow_ratio:
            unit = 'Mean ratio (event/baseline)' if explicit_baseline_labels else 'Mean ratio'
        elif name == 'Mean imbalance' and flow_ratio and not relative:
            unit = 'Difference (percentage points)'
        else:
            unit=(f'Change from fitted baseline\n({unit})' if explicit_baseline_labels
                  else f'Change ({unit})')
        ax.set_title(title, loc='left', fontsize=9.5, pad=24, color=INK)
        ax.set_xlim(*limits)
        ax.set_ylim(5.5, -.5)
        ax.xaxis.set_major_locator(FixedLocator(ticks))
        ax.tick_params(axis='x', length=3, pad=4, labelsize=8.5)
        ax.tick_params(axis='y', length=0, pad=9, labelsize=8)
        for side in ('top', 'right', 'left'):
            ax.spines[side].set_visible(False)
        ax.spines['bottom'].set_color(RULE)
        ax.axvline(1 if name == 'Total flow' and flow_ratio else 0,
                   color=MUTED, linewidth=.75, zorder=1)
        for y, row in enumerate(rows):
            estimate = row['estimate']
            ax.errorbar(estimate, y,
                        xerr=[[estimate-row['lower']], [row['upper']-estimate]],
                        fmt='o', color=BLUE, ecolor=INK, markersize=4.5,
                        elinewidth=1.0, capsize=3, capthick=.8, zorder=3)
        ax.set_xlabel(unit, fontsize=8.5, labelpad=7, color=INK)
    axes[0].set_yticks(range(6), LABELS)
    axes[1].tick_params(axis='y', labelleft=False)
    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, bbox_inches='tight', pad_inches=.04, metadata={
        'Title': 'Flows around market events: ' + ('total-flow ratios and ' if flow_ratio else '')
                 + ('percentage changes in imbalance' if relative else 'fixed-total-flow imbalance differences'),
        'Subject': '95% simultaneous intervals: 24 total-flow coefficients and six fixed-flow imbalance contrasts; no refitting',
        'Creator': 'assets/draw_event_imbalance_changes.py',
        'CreationDate': None, 'ModDate': None})
    plt.close(fig)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--source', type=Path)
    parser.add_argument('--output', type=Path)
    parser.add_argument('--relative', action='store_true',
                        help='Show percentage change in mean imbalance with paired-bootstrap intervals.')
    parser.add_argument('--flow-ratio', action='store_true',
                        help='Show total-flow mean ratios (event/baseline), with a reference line at one.')
    parser.add_argument('--flow-source', type=Path,
                        default=ASSET_DIR / 'adopted-20261124-data/event-flows.csv')
    parser.add_argument('--flow-first', action=argparse.BooleanOptionalAction, default=True,
                        help='Show total flow before imbalance, matching the paper and deck (default).')
    parser.add_argument('--explicit-baseline-labels', action='store_true',
                        help='Retain the deck labels: change from fitted baseline.')
    args = parser.parse_args()
    if args.source is None:
        args.source = ASSET_DIR / ('event-relative-change-20261208/event-means-relative.csv' if args.relative
                                   else 'event-fixed-flow-family6-20261207/event-means.csv')
    if args.output is None:
        if args.flow_ratio:
            args.output = ASSET_DIR / ('fig_event_flow_ratio_relative_imbalance_changes.pdf' if args.relative
                                       else 'fig_event_flow_ratio_imbalance_changes.pdf')
        else:
            args.output = ASSET_DIR / ('fig_event_imbalance_relative_changes.pdf' if args.relative
                                       else 'fig_event_imbalance_changes.pdf')
    draw(args.output, args.source, args.flow_source,
         args.flow_first, args.explicit_baseline_labels, args.relative, args.flow_ratio)
    print(args.output)


if __name__ == '__main__':
    main()
