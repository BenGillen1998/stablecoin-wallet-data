"""Show two observed weekly patterns using reported manuscript summaries.

Panel (a) uses exact counts from the three-bin and separately reported I=1
rows of the P0 corrected imbalance_bins.csv export, copied to
corrected-data/p0/table-data/. Subtracting I=1 from I>=.1 partitions flow
imbalance I into I=0, 0<I<.1, .1<=I<1, and I=1. The study's
raw ratio has no epsilon recoding; zero denotes equal filtered inflow and outflow.
Each stacked bar partitions all equally weighted active observations for its
asset into four categories summing to 100 percent. An observation is one
wallet in one week with transfers in the specified asset.

Panel (b) uses weekly-imbalance-by-flow-rank.csv. All 49,617 stablecoin-active
wallet-weeks are divided into twenty approximately equal-count bins of total
flow. Identical flow values remain together; each bin contains 2,480 or 2,481
observations. Each stack shows the same four imbalance categories as panel (a),
as percentages within its bin. The caption gives observed dollar ranges.

Usage: python assets/draw_weekly_patterns.py [--output /tmp/weekly-patterns.pdf]
"""
from __future__ import annotations

import argparse
import csv
from pathlib import Path

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.patches import Patch
from matplotlib.ticker import PercentFormatter
import numpy as np

from empirical_figure_style import apply_style, style_axes, INK, IMBALANCE_COLOURS, HATCH_GREY

ROOT = Path(__file__).resolve().parent
DATA = ROOT / 'adopted-20261124-data'


def draw(output: Path, preview: Path = None) -> None:
    with (DATA / 'weekly-imbalance-by-flow-rank.csv').open(
            newline='', encoding='utf-8-sig') as handle:
        rows = list(csv.DictReader(line for line in handle if not line.startswith('#')))
    if [int(r['bin']) for r in rows] != list(range(1,21)):
        raise ValueError('Expected twenty ordered total-flow bins.')
    bin_n = np.array([int(r['observations']) for r in rows])
    bin_counts = np.array([[int(r[c]) for c in ('I_zero','I_low','I_middle','I_one')] for r in rows])
    if (bin_n.sum() != 49617 or not np.isin(bin_n,[2480,2481]).all()
            or not np.array_equal(bin_counts.sum(axis=1),bin_n) or (bin_counts < 0).any()):
        raise ValueError('Flow bins must partition all 49,617 active wallet-weeks.')

    apply_style()
    # Serif mathematical I has visible serifs and cannot be mistaken for l.
    plt.rcParams['mathtext.fontset'] = 'stix'
    fig = plt.figure(figsize=(6.5, 3.55))
    ax_m = fig.add_axes([.035, .37, .405, .53])
    ax_q = fig.add_axes([.54, .37, .435, .53])
    fig.text(.035,.955,'(a) Pooled weekly imbalance',fontsize=9.3,fontweight='semibold',va='top')
    fig.text(.54,.955,'(b) Imbalance by total stablecoin flow',fontsize=9.3,fontweight='semibold',va='top')

    # Four mutually exclusive bins with identical thresholds for both assets.
    # Load the corrected counts directly, so labels cannot silently go stale.
    with (DATA / 'imbalance_bins.csv').open(newline='', encoding='utf-8-sig') as handle:
        bin_rows = list(csv.DictReader(line for line in handle
                                      if not line.startswith('#')))
    summaries = []
    for source_asset, display_asset in [('Stablecoin', 'Stablecoins'), ('Ether', 'Ether')]:
        selected = [r for r in bin_rows if r['asset'] == source_asset
                    and r['binning'].startswith('three bins')]
        if [r['bin'] for r in selected] != ['I = 0', '0 < I < 0.1', 'I >= 0.1']:
            raise ValueError(f'Expected three ordered imbalance bins for {source_asset}.')
        endpoint = [r for r in bin_rows if r['asset'] == source_asset
                    and r['bin'] == 'I = 1']
        if len(endpoint) != 1:
            raise ValueError(f'Expected one exact I=1 count for {source_asset}.')
        denominators = {int(r['denominator_count']) for r in selected + endpoint}
        if len(denominators) != 1:
            raise ValueError('Each asset must have one common observation denominator.')
        counts = [int(r['wallet_weeks']) for r in selected]
        one_sided = int(endpoint[0]['wallet_weeks'])
        counts = counts[:2] + [counts[2] - one_sided, one_sided]
        summaries.append((display_asset, denominators.pop(), counts))
    colours = IMBALANCE_COLOURS[:2] + (HATCH_GREY, INK)
    if not np.array_equal(bin_counts.sum(axis=0),summaries[0][2]):
        raise ValueError('Panels must give the same pooled stablecoin category counts.')
    # Every vertical bar is a within-bin distribution, not a dollar-weighted share.
    x = np.arange(2.5,100,5)
    bottom = np.zeros(20)
    for j,colour in enumerate(colours):
        share = 100*bin_counts[:,j]/bin_n
        ax_q.bar(x,share,bottom=bottom,width=4.8,color=colour,linewidth=0)
        bottom += share
    assert np.allclose(bottom,100)
    ax_q.set_xlim(0,100)
    ax_q.set_ylim(0,100)
    ax_q.set_xticks(np.arange(0,101,20))
    ax_q.set_xlabel('Total stablecoin flow percentile', fontsize=8.2, labelpad=5, color=INK)
    ax_q.set_yticks(np.arange(0,101,20))
    ax_q.yaxis.set_major_formatter(PercentFormatter(100,decimals=0))
    ax_q.tick_params(labelsize=7.5)
    style_axes(ax_q)
    for y, (asset, n, counts) in zip((1.25, .25), summaries):
        if sum(counts) != n or any(count < 0 for count in counts):
            raise ValueError('Imbalance bins must partition weekly observations.')
        shares = 100*np.array(counts)/n
        ax_m.text(0, y+.27, f'{asset}: {n:,} observations', va='bottom',
                  fontsize=8.2, color=INK)
        left = 0
        for j, (share, colour) in enumerate(zip(shares, colours)):
            ax_m.barh(y, share, left=left, height=.34, color=colour,
                      edgecolor='white', linewidth=.6, zorder=3)
            ax_m.text(left+share/2, y, f'{share:.1f}%', va='center', ha='center',
                      color='white' if j in (0, 3) else INK,
                      fontsize=6.0 if j in (0, 3) else 7.5, zorder=4)
            left += share
        assert np.isclose(left, 100)
        combined = shares[:2].sum()
        bracket_y = y-.24
        ax_m.plot([0, 0, combined, combined],
                  [bracket_y+.025, bracket_y, bracket_y, bracket_y+.025],
                  color=INK, lw=.65, clip_on=False)
        ax_m.text(combined/2, bracket_y-.045,
                  f'{combined:.1f}% with ' + r'$I<0.1$',
                  ha='center', va='top', fontsize=7.8, color=INK)
    ax_m.set_xlim(0, 100)
    ax_m.set_ylim(-.5, 1.85)
    ax_m.set_xticks([])
    ax_m.set_yticks([])
    style_axes(ax_m)
    ax_m.spines['left'].set_visible(False)
    ax_m.spines['bottom'].set_visible(False)
    labels = [r'$I=0$: Offsetting flows',
              r'$0<I<0.1$',
              r'$0.1\leq I<1$',
              r'$I=1$: One-sided flow']
    fig.legend([Patch(facecolor=c) for c in colours], labels,
               loc='upper center', bbox_to_anchor=(.5, .22), borderaxespad=0,
               fontsize=8, handlelength=1.3, handletextpad=.5,
               columnspacing=2, ncol=4)

    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, bbox_inches='tight', pad_inches=.04, metadata={
        'Title': 'Observed weekly stablecoin transfers and imbalance',
        'Subject': 'Pooled weekly imbalance and within-bin distributions across twenty total-flow quantile bins',
        'Creator': 'assets/draw_weekly_patterns.py (Matplotlib)',
        'CreationDate': None, 'ModDate': None})
    if preview is not None:
        preview.parent.mkdir(parents=True, exist_ok=True)
        fig.savefig(preview, dpi=240, bbox_inches='tight', pad_inches=.04)
    plt.close(fig)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, default=ROOT/'fig_weekly_patterns.pdf')
    parser.add_argument('--preview', type=Path)
    args = parser.parse_args()
    draw(args.output, args.preview)
    print(args.output)
