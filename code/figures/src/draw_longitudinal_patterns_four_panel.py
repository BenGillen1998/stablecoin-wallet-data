"""Reproduce the current three-panel observed weekly stablecoin figure.

Recovered from build/import-eth-glmm-2026-10-25/before-import.zip on 2026-10-29.
This remains the maintained source despite its historical four_panel filename.
The current figure shows participation, total flow, and balance. Use the explicit
--include-direction option only to reproduce the former fourth panel.

Run from the repository root (an output path must be chosen explicitly):
    python tex/assets/draw_longitudinal_patterns_four_panel.py \
        --output tex/build/longitudinal-three-panel/fig_longitudinal_patterns.pdf

The default input is the P0 corrected weekly-observed.csv, copied to
corrected-data/p0/table-data/. --source may override it with the same schema.

Required CSV columns (one row per week and wallet category):
    week_start: ISO date YYYY-MM-DD; successive dates must be seven days apart.
    wallet_category: one of figure_style.ROLE_ORDER (see --help).
    eligible_wallets: addresses observed and eligible in that calendar week.
    stablecoin_active_wallets: eligible addresses with positive stablecoin total
        flow during the week, using the manuscript's transfer filters.
    stablecoin_gross_flow_usd: sum of stablecoin receipts plus departures for
        those active addresses, in USD; count each wallet-week once.
    near_offsetting_wallets: active addresses with the manuscript's flow
        imbalance I < 0.1, using the same filters and eligibility as above.
Optional direction columns, required only with --include-direction:
    direction_eligible_wallets: active addresses with I > epsilon, the weeks
        that enter the direction component.
    net_inflow_wallets: those direction-eligible addresses with D = 1.

Use the manuscript's category assignments and a common weekly calendar. All six
categories must occur in every week. A truly empty category-week has explicit
zero counts and zero total flow; missing rows are errors, never imputed zeros.
Do not include an 'All' row. Categories must be disjoint within each week.

Panels show active / eligible (%), total flow / active (USD million, log scale),
and balanced / active (%). The optional fourth panel shows
net inflow / direction-eligible (%) with 50% marked as the reference.
The pooled series heads the legend.
The pooled curves are ratios of sums, not averages of category percentages.
Zero denominators give gaps. These are descriptive observations: no smoothing,
model predictions, standard errors, confidence intervals or fabricated data.
Total flow includes both receipts and departures and is not unique settlement
value. The script cannot verify how the supplied aggregates were constructed.
"""
from __future__ import annotations

import argparse
import csv
from dataclasses import dataclass
from datetime import date, timedelta
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.dates as mdates
from matplotlib.lines import Line2D
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter
import numpy as np

from empirical_figure_style import (
    apply_style, style_axes, MUTED, ROLE_ORDER, ROLE_LABELS, ROLE_STYLE,
)

ROOT = Path(__file__).resolve().parent
DEFAULT_SOURCE = ROOT / 'adopted-20261124-data' / 'weekly-observed.csv'
REQUIRED_COLUMNS = (
    'week_start', 'wallet_category', 'eligible_wallets',
    'stablecoin_active_wallets', 'stablecoin_gross_flow_usd',
    'near_offsetting_wallets',
)
DIRECTION_COLUMNS = ('direction_eligible_wallets', 'net_inflow_wallets')
ALIASES = {'DeFi and token contracts': 'DeFi/token contracts'}


@dataclass
class WeeklyPanel:
    weeks: tuple[date, ...]
    eligible: np.ndarray
    active: np.ndarray
    gross: np.ndarray
    near_offsetting: np.ndarray
    direction_eligible: np.ndarray | None = None
    net_inflow: np.ndarray | None = None


def _nonnegative_number(value: str, field: str, line: int,
                        *, integer: bool = False) -> float:
    try:
        number = float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f'Line {line}: {field} must be numeric.') from exc
    if not np.isfinite(number) or number < 0:
        raise ValueError(f'Line {line}: {field} must be finite and nonnegative.')
    if integer and not number.is_integer():
        raise ValueError(f'Line {line}: {field} must be an integer count.')
    return number


def load_panel(source: Path) -> WeeklyPanel:
    """Read and validate a complete category-by-week aggregate panel."""
    records = {}
    with source.open(newline='', encoding='utf-8-sig') as handle:
        reader = csv.DictReader(handle)
        missing = set(REQUIRED_COLUMNS) - set(reader.fieldnames or ())
        if missing:
            raise ValueError('Missing CSV columns: ' + ', '.join(sorted(missing)))
        if len(reader.fieldnames) != len(set(reader.fieldnames)):
            raise ValueError('CSV column names must be unique.')
        present = set(DIRECTION_COLUMNS) & set(reader.fieldnames)
        if present and present != set(DIRECTION_COLUMNS):
            raise ValueError('If supplied, both direction columns are required: '
                             + ', '.join(DIRECTION_COLUMNS))
        has_direction = bool(present)
        for line, row in enumerate(reader, start=2):
            if None in row:
                raise ValueError(f'Line {line}: more values than CSV columns.')
            if any(row[field] is None for field in REQUIRED_COLUMNS):
                raise ValueError(f'Line {line}: missing required field value.')
            week_text = row['week_start'].strip()
            try:
                week = date.fromisoformat(week_text)
            except ValueError as exc:
                raise ValueError(f'Line {line}: week_start must be YYYY-MM-DD.') from exc
            if week.isoformat() != week_text:
                raise ValueError(f'Line {line}: week_start must be YYYY-MM-DD.')
            category = row['wallet_category'].strip()
            category = ALIASES.get(category, category)
            if category not in ROLE_ORDER:
                raise ValueError(
                    f'Line {line}: unknown category {category!r}; use the six '
                    'manuscript categories and omit pooled/All rows.')
            key = (week, category)
            if key in records:
                raise ValueError(f'Line {line}: duplicate week/category {key}.')
            eligible = _nonnegative_number(
                row['eligible_wallets'], 'eligible_wallets', line, integer=True)
            active = _nonnegative_number(
                row['stablecoin_active_wallets'], 'stablecoin_active_wallets',
                line, integer=True)
            gross = _nonnegative_number(
                row['stablecoin_gross_flow_usd'], 'stablecoin_gross_flow_usd', line)
            near = _nonnegative_number(
                row['near_offsetting_wallets'], 'near_offsetting_wallets',
                line, integer=True)
            if not near <= active <= eligible:
                raise ValueError(
                    f'Line {line}: require near_offsetting_wallets <= '
                    'stablecoin_active_wallets <= eligible_wallets.')
            if (active == 0 and gross != 0) or (active > 0 and gross <= 0):
                raise ValueError(
                    f'Line {line}: total flow must be zero when no address is '
                    'stablecoin-active and positive when any address is active.')
            if has_direction:
                direction = _nonnegative_number(
                    row['direction_eligible_wallets'],
                    'direction_eligible_wallets', line, integer=True)
                inflow = _nonnegative_number(
                    row['net_inflow_wallets'], 'net_inflow_wallets', line,
                    integer=True)
                if not inflow <= direction <= active:
                    raise ValueError(
                        f'Line {line}: require net_inflow_wallets <= '
                        'direction_eligible_wallets <= stablecoin_active_wallets.')
            else:
                direction = inflow = np.nan
            records[key] = (eligible, active, gross, near, direction, inflow)

    if not records:
        raise ValueError('The CSV contains no observed category-weeks.')
    weeks = tuple(sorted({week for week, _ in records}))
    for earlier, later in zip(weeks, weeks[1:]):
        if later - earlier != timedelta(days=7):
            raise ValueError(
                f'Incomplete or inconsistent weekly calendar between {earlier} '
                f'and {later}; supply every seven-day interval.')
    for week in weeks:
        missing_categories = [category for category in ROLE_ORDER
                              if (week, category) not in records]
        if missing_categories:
            raise ValueError(
                f'{week}: missing category rows: {", ".join(missing_categories)}. '
                'Export explicit zeros only for genuinely empty category-weeks.')
    values = np.array([[records[(week, category)] for category in ROLE_ORDER]
                       for week in weeks], dtype=float)
    panel = WeeklyPanel(weeks, values[:, :, 0], values[:, :, 1],
                        values[:, :, 2], values[:, :, 3])
    if has_direction:
        panel.direction_eligible = values[:, :, 4]
        panel.net_inflow = values[:, :, 5]
    return panel


def ratio(numerator: np.ndarray, denominator: np.ndarray) -> np.ndarray:
    """Return NaN for undefined ratios so lines break at empty populations."""
    return np.divide(numerator, denominator,
                     out=np.full_like(numerator, np.nan, dtype=float),
                     where=denominator > 0)


def summaries(panel: WeeklyPanel) -> tuple[list[np.ndarray], list[np.ndarray]]:
    """Return category and count-weighted pooled curves in displayed units."""
    category = [100 * ratio(panel.active, panel.eligible),
                ratio(panel.gross, panel.active) / 1e6,
                100 * ratio(panel.near_offsetting, panel.active)]
    eligible, active, gross, near = [values.sum(axis=1) for values in
                                    (panel.eligible, panel.active, panel.gross,
                                     panel.near_offsetting)]
    pooled = [100 * ratio(active, eligible), ratio(gross, active) / 1e6,
              100 * ratio(near, active)]
    if panel.direction_eligible is not None:
        category.append(100 * ratio(panel.net_inflow, panel.direction_eligible))
        pooled.append(100 * ratio(panel.net_inflow.sum(axis=1),
                                  panel.direction_eligible.sum(axis=1)))
    return category, pooled


def draw(panel: WeeklyPanel, output: Path, *, include_direction: bool = False) -> None:
    if include_direction and (panel.direction_eligible is None or panel.net_inflow is None):
        raise ValueError('--include-direction requires direction counts.')
    apply_style()
    category, pooled = summaries(panel)
    if not include_direction:
        category, pooled = category[:3], pooled[:3]
    n_panels = len(category)
    fig, axes = plt.subplots(n_panels, 1, figsize=(6.5, 1.7 * n_panels),
                             sharex=True)
    fig.subplots_adjust(left=.12, right=.985, bottom=.08,
                        top=.80 if n_panels == 3 else .845, hspace=.46)
    titles = [
        '(a) Stablecoin-active share',
        '(b) Total flow per stablecoin-active address',
        r'(c) Balanced flows among stablecoin-active addresses ($I<0.1$)',
        r'(d) Share of wallets with positive net inflow ($D=1$)',
    ]
    ylabels = ['% of eligible', 'USD million\n(log scale)', '% of stablecoin-\nactive',
               '% of direction-\neligible wallets']
    marker = '.' if len(panel.weeks) <= 12 else None
    for index, ax in enumerate(axes):
        style_axes(ax, grid_axis='y')
        ax.set_title(titles[index], loc='left', fontsize=9, pad=6)
        ax.set_ylabel(ylabels[index], fontsize=8.5)
        ax.tick_params(labelsize=8)
        for column, name in enumerate(ROLE_ORDER):
            ax.plot(panel.weeks, category[index][:, column],
                    color=ROLE_STYLE[name][0], lw=.8, alpha=.58,
                    marker=marker, markersize=2.3, zorder=2)
        ax.plot(panel.weeks, pooled[index], color='#111111', lw=1.7,
                marker=marker, markersize=3, zorder=4)
        if index in (0, 2, 3):
            ax.set_ylim(-2, 102)
            ax.set_yticks([0, 50, 100])
        if index == 3:
            ax.axhline(50, color=MUTED, lw=.8, linestyle='--', zorder=3)
    axes[1].set_yscale('log')
    axes[1].yaxis.set_major_formatter(
        FuncFormatter(lambda value, _: f'{value:g}'))
    if not np.any(np.isfinite(category[1])):
        axes[1].set_ylim(.01, 1)
        axes[1].text(.5, .5, 'No stablecoin-active addresses',
                     ha='center', va='center', color=MUTED,
                     transform=axes[1].transAxes)
    time_ax = axes[-1]
    locator = mdates.AutoDateLocator(minticks=3, maxticks=6)
    time_ax.xaxis.set_major_locator(locator)
    time_ax.xaxis.set_major_formatter(mdates.ConciseDateFormatter(locator))
    if len(panel.weeks) == 1:
        time_ax.set_xlim(panel.weeks[0] - timedelta(days=3),
                          panel.weeks[0] + timedelta(days=3))
    else:
        time_ax.set_xlim(panel.weeks[0], panel.weeks[-1])
    handles = [Line2D([], [], color=ROLE_STYLE[name][0], lw=1.5, label=ROLE_LABELS[name])
               for name in ROLE_ORDER]
    pooled_handle = Line2D([], [], color='#111111', lw=1.8,
                           label='All categories (pooled)')
    top_anchor, row_anchor = ((.995, .948) if n_panels == 3
                              else (.995, .962))
    fig.legend(handles=[pooled_handle], loc='upper center',
               bbox_to_anchor=(.54, top_anchor), fontsize=8,
               handlelength=2, borderaxespad=0)
    # Matplotlib fills legend columns first; arrange two rows in reading order.
    handles = [handles[index] for index in (0, 3, 1, 4, 2, 5)]
    fig.legend(handles=handles, loc='upper center',
               bbox_to_anchor=(.54, row_anchor),
               ncol=3, fontsize=8, columnspacing=1.1, handlelength=2,
               labelspacing=.45)
    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, bbox_inches='tight', pad_inches=.04)
    plt.close(fig)


def main() -> None:
    parser = argparse.ArgumentParser(
        description='Reproduce the three observed weekly panels; no data are generated or fitted.',
        epilog='Required columns: ' + ', '.join(REQUIRED_COLUMNS)
               + '. Categories: ' + '; '.join(ROLE_ORDER)
               + '. Supply every category in every week; do not include All rows. '
               'See the module docstring for definitions and denominator rules.')
    parser.add_argument('--source', type=Path,
                        default=DEFAULT_SOURCE,
                        help='Observed aggregate CSV (default: raw-imbalance longitudinal export).')
    parser.add_argument('--output', type=Path,
                        required=True,
                        help='Output figure path; choose a staging location for review before replacing the live PDF.')
    parser.add_argument('--include-direction', action='store_true',
                        help='Also draw the former net-inflow-direction panel; requires both direction columns.')
    args = parser.parse_args()
    if not args.source.is_file():
        parser.error(f'Observed data are not available at {args.source}. '
                     'Ask Ben to export the columns listed in --help; '
                     'no placeholder or simulated figure has been written.')
    try:
        panel = load_panel(args.source)
    except (OSError, ValueError) as exc:
        parser.error(str(exc))
    if args.output.resolve() == args.source.resolve():
        parser.error('--output must not overwrite the source CSV.')
    draw(panel, args.output, include_direction=args.include_direction)
    print(f'Wrote {args.output}: {len(panel.weeks)} weeks, '
          f'{len(ROLE_ORDER)} categories, '
          f'{4 if args.include_direction else 3} panels. '
          'Pooled curves use ratios of sums; zero denominators produce gaps.')


if __name__ == '__main__':
    main()
