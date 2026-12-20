"""Compare category shares of selected addresses and corrected recorded stablecoin inflow. Inputs are frozen in corrected-data/; category counts are unaffected by transfer multiplicity repairs."""
from __future__ import annotations

import csv
import argparse
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import numpy as np

from empirical_figure_style import apply_style, INK, MUTED, GRID, ROLE_ORDER, ROLE_STYLE, ROLE_LABELS

ROOT = Path(__file__).resolve().parent
ALIASES = {'DeFi and token contracts': 'DeFi/token contracts'}


def read_rows(filename):
    with (ROOT / 'corrected-data' / filename).open(newline='') as handle:
        return {ALIASES.get(row['wallet_role'], row['wallet_role']): row
                for row in csv.DictReader(handle)}


def draw(output=None):
    apply_style()
    counts = read_rows('category-counts.csv')
    inflow = read_rows('role-timing.csv')
    total_addresses = int(counts['All']['addresses'])
    total_inflow = float(inflow['All']['inflow_usd_billion'])
    address_values = np.array([int(counts[role]['addresses'])
                               for role in ROLE_ORDER])
    inflow_values = np.array([float(inflow[role]['inflow_usd_billion'])
                              for role in ROLE_ORDER])
    if address_values.sum() != total_addresses:
        raise ValueError('The category counts do not sum to the cohort size.')
    shares = [100 * address_values / total_addresses,
              100 * inflow_values / total_inflow]

    fig, axes = plt.subplots(1, 2, figsize=(6.5, 2.4), sharey=True)
    fig.subplots_adjust(left=.255, right=.985, bottom=.17, top=.77,
                        wspace=.14)
    y = np.arange(len(ROLE_ORDER))
    colours = [ROLE_STYLE[role][0] for role in ROLE_ORDER]

    titles = ['(a) Sample composition', '(b) Stablecoin inflow']
    for panel, (ax, values) in enumerate(zip(axes, shares)):
        ax.barh(y, values, height=.58, color=colours, zorder=3)
        ax.set_xlim(0, 60)
        ax.set_ylim(len(ROLE_ORDER) - .5, -.5)
        ax.set_xticks([0, 20, 40, 60])
        ax.set_xticklabels(['0', '20', '40', '60%'])
        ax.set_yticks(y)
        ax.set_yticklabels([ROLE_LABELS[role] for role in ROLE_ORDER] if panel == 0 else [])
        ax.tick_params(axis='y', length=0, pad=7)
        ax.grid(axis='x', color=GRID, lw=.6, zorder=0)
        ax.set_axisbelow(True)
        for side in ('top', 'right', 'left'):
            ax.spines[side].set_visible(False)
        ax.spines['bottom'].set_color(MUTED)
        ax.spines['bottom'].set_linewidth(.6)
        ax.text(0, 1.22, titles[panel], transform=ax.transAxes,
                fontsize=8.8, fontweight='semibold', va='bottom', color=INK)
        for yi, value in zip(y, values):
            if value > 48:
                x, alignment, colour = value - 1.6, 'right', 'white'
            else:
                x, alignment, colour = value + 1.5, 'left', INK
            ax.text(x, yi, f'{value:.1f}%', ha=alignment, va='center',
                    fontsize=8.5, color=colour, zorder=4)

    # sharey propagates tick-label changes; set the shared labels once, then
    # suppress the right-hand rendering without altering the common locator.
    axes[0].set_yticklabels([ROLE_LABELS[role] for role in ROLE_ORDER])
    axes[1].tick_params(axis='y', labelleft=False)

    output = Path(output) if output is not None else ROOT / 'fig_category_dollars.pdf'
    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, bbox_inches='tight', pad_inches=.035,
                metadata={'Title': 'Wallet-category shares of addresses and stablecoin inflow',
                          'Subject': 'Descriptive shares using corrected recorded category inflow',
                          'Creator': 'Matplotlib'})
    plt.close(fig)
    for role, address, dollars, address_share, inflow_share in zip(
            ROLE_ORDER, address_values, inflow_values, *shares):
        print(f'{role}: {address} addresses ({address_share:.1f}%); '
              f'USD {dollars:,.0f} bn ({inflow_share:.4f}%, displayed {inflow_share:.1f}%)')
    print(f'Inflow denominator: USD {total_inflow:,.0f} bn; '
          f'sum of rounded category amounts: USD {inflow_values.sum():,.0f} bn.')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, default=ROOT/'fig_category_dollars.pdf')
    draw(parser.parse_args().output)
