#!/usr/bin/env python3
"""Validate and orient Table 3 category comparisons with bridges across four outcomes.

This presentation adapter selects the bridge comparisons from the existing
60-row pairwise report. It neither fits models nor recalculates inference.
Every displayed interval and adjusted p-value retains its original family of
all 15 category pairs within that outcome, using all 500 existing paired draws.
The immediate-departure panel is standardized from the dollar-weighted logistic model.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import itertools
import math
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import FixedLocator, FuncFormatter, NullLocator

from empirical_figure_style import apply_style, ROLE_ORDER, ROLE_LABELS, BLUE, INK, MUTED, RULE

ASSET_DIR = Path(__file__).resolve().parent
ROOT = ASSET_DIR.parent.parent
SOURCE = ASSET_DIR / 'adopted-20261124-data/pairwise_comparisons.csv'
CATEGORIES = tuple(ROLE_LABELS[name] for name in ROLE_ORDER)
DISPLAY_CATEGORIES = tuple(name for name in CATEGORIES if name != 'Bridge')
METRICS = ('total_flow', 'balanced_probability', 'same_block', 'holding_time')
RATIO_METRICS = {'total_flow', 'holding_time'}
INTERVAL_METHOD = 'centered bootstrap maximum absolute standardized deviation'


def flag(value: str) -> bool:
    if value not in {'True', 'False'}:
        raise ValueError(f'Invalid boolean: {value}')
    return value == 'True'


def validate_source(rows: list[dict]) -> None:
    """Reject missing pairs, narrowed families, invalid intervals or stale flags."""
    expected_pairs = {frozenset(pair) for pair in itertools.combinations(CATEGORIES, 2)}
    if len(rows) != 60 or {row['metric'] for row in rows} != set(METRICS):
        raise ValueError('Source must retain all 60 comparisons across four outcomes.')
    for metric in METRICS:
        family = [row for row in rows if row['metric'] == metric]
        pairs = {frozenset((r['category_a'], r['category_b'])) for r in family}
        if len(family) != 15 or pairs != expected_pairs:
            raise ValueError(f'{metric}: source must contain all 15 unique category pairs.')
        if len({r['critical_value'] for r in family}) != 1:
            raise ValueError(f'{metric}: inconsistent simultaneous critical values.')
        for row in family:
            if int(row['family_size']) != 15 or int(row['n_draws']) != 500:
                raise ValueError('Original 15-comparison/500-draw inference is required.')
            quantity = 'ratio A/B' if metric in RATIO_METRICS else 'difference A-B (percentage points)'
            if row['quantity'] != quantity:
                raise ValueError(f'{metric}: unexpected contrast scale.')
            estimate, lower, upper = (float(row[k]) for k in ('estimate', 'lower', 'upper'))
            raw_lower, raw_upper = (float(row[k]) for k in ('lower_unclipped', 'upper_unclipped'))
            if not all(math.isfinite(x) for x in (estimate, lower, upper, raw_lower, raw_upper)):
                raise ValueError('Nonfinite source contrast.')
            if not lower <= estimate <= upper or not raw_lower <= estimate <= raw_upper:
                raise ValueError('Invalid source interval.')
            if metric in RATIO_METRICS and lower <= 0:
                raise ValueError('Ratio intervals must be positive.')
            if metric not in RATIO_METRICS and (lower < -100 or upper > 100):
                raise ValueError('Displayed probability differences must be within [-100, 100].')
            p = float(row['adjusted_p'])
            mc_lower, mc_upper = (float(row[k]) for k in ('p_mc_lower', 'p_mc_upper'))
            if not 1 / 501 <= p <= 1 or not 0 <= mc_lower <= p <= mc_upper <= 1:
                raise ValueError('Invalid adjusted p-value or Monte Carlo interval.')
            null = 1 if metric in RATIO_METRICS else 0
            if flag(row['significant']) != (p <= .05) or (p <= .05) != (upper < null or lower > null):
                raise ValueError('Source significance and simultaneous interval disagree.')
            if flag(row['monte_carlo_borderline']) != (mc_lower <= .05 <= mc_upper):
                raise ValueError('Source Monte Carlo flag disagrees with its interval.')


def load(source_path: Path) -> list[dict]:
    """Orient bridge contrasts; preserve exact original inferential metadata."""
    with source_path.open(newline='', encoding='utf-8-sig') as stream:
        source_rows = list(csv.DictReader(stream))
    validate_source(source_rows)
    source_hash = hashlib.sha256(source_path.read_bytes()).hexdigest()
    try:
        source_name = source_path.resolve().relative_to(ROOT).as_posix()
    except ValueError:
        source_name = str(source_path.resolve())
    output = []
    for metric in METRICS:
        for category in DISPLAY_CATEGORIES:
            matches = [r for r in source_rows if r['metric'] == metric and
                       {r['category_a'], r['category_b']} == {category, 'Bridge'}]
            if len(matches) != 1:
                raise ValueError(f'Expected one {metric}: {category}/Bridge comparison.')
            original = matches[0]
            reversed_pair = original['category_a'] == 'Bridge'
            row = dict(original)
            # Keep an explicit, byte-precision record of each original field.
            row.update({f'source_{key}': value for key, value in original.items()})
            row.update(category_a=category, category_b='Bridge', reference='Bridge',
                       source_pair_reversed=reversed_pair, source_csv=source_name,
                       source_sha256=source_hash,
                       interval_family_id=f'{metric}:all-15-category-pairs',
                       interval_method=INTERVAL_METHOD, confidence_level=.95,
                       displayed_family_size=5, family_scope='separate within each outcome',
                       estimand_status='model fitted')
            if reversed_pair:
                for low_key, high_key in (('lower', 'upper'), ('lower_unclipped', 'upper_unclipped')):
                    low, high = float(original[low_key]), float(original[high_key])
                    row[low_key], row[high_key] = ((1 / high, 1 / low) if metric in RATIO_METRICS
                                                 else (-high, -low))
                estimate = float(original['estimate'])
                row['estimate'] = 1 / estimate if metric in RATIO_METRICS else -estimate
                # All analysis contrasts live on an additive scale, including log ratios.
                row['analysis_lower'] = -float(original['analysis_upper'])
                row['analysis_upper'] = -float(original['analysis_lower'])
                for key in ('analysis_estimate', 'bootstrap_mean', 'standardized_bootstrap_bias', 'bootstrap_skewness'):
                    row[key] = -float(original[key])
                row['direction'] = {'Higher': 'Lower', 'Lower': 'Higher', 'Not resolved': 'Not resolved'}[original['direction']]
            null = 1 if metric in RATIO_METRICS else 0
            lo, est, hi = (float(row[key]) for key in ('lower', 'estimate', 'upper'))
            if not lo <= est <= hi or flag(row['significant']) != (hi < null or lo > null):
                raise ValueError('Oriented interval validation failed.')
            output.append(row)
    return output


def export_rows(rows: list[dict], output: Path) -> None:
    output.parent.mkdir(parents=True, exist_ok=True)
    with output.open('w', newline='', encoding='utf-8') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def significance_label(row: dict) -> str:
    p = float(row['adjusted_p'])
    stars = '**' if p < .01 else '*' if p < .05 else ''
    return f'${stars}$' if stars else ''
