"""Shared print styling for the manuscript's vector figures.

Design choices follow the supplied Gourab_Papers examples: readable labels,
consistent group encodings, purposeful panels, and restrained uncertainty marks.
This module supplies presentation only; it contains no analytical data.
"""
from __future__ import annotations

import matplotlib

INK = '#233445'
MUTED = '#5E6D79'
RULE = '#CBD4DC'
GRID = '#E7ECF0'
BLUE = '#2166A0'
TEAL = '#16857A'
AMBER = '#B66A26'
PALE_BLUE = '#EEF4F9'
PALE_TEAL = '#EDF6F4'
PALE_AMBER = '#FAF3EA'
PALE_GREY = '#F4F6F8'

# Shared encodings for the conceptual figures and their empirical counterparts.
IN = BLUE
OUT = AMBER
OBSERVED_LINE = '-'
UNOBSERVED_LINE = (0, (3, 2))
POINT_MASS = INK
CONTINUOUS_FILL = '#B9D2E5'
OLDER_LOT_FILL = '#D8DDE2'
OLDER_LOT_HATCH = '///'
CENSOR_MARKER = '>'  # Always drawn with a white face (open arrowhead).
ROLE_ORDER = ('Centralised exchange', 'Market maker', 'DeFi/token contracts',
              'Bridge', 'Other labelled', 'Unidentified')

# Keep source-data keys stable while using the manuscript's reader-facing names.
ROLE_LABELS = {role: role for role in ROLE_ORDER}
ROLE_LABELS['Centralised exchange'] = 'Centralized exchange'
ROLE_LABELS['Other labelled'] = 'Other identified'

ROLE_STYLE = {
    'Bridge': ('#0072B2', 'o'),
    'Centralised exchange': ('#D55E00', 's'),
    'DeFi/token contracts': ('#009E73', '^'),
    'Market maker': ('#9D5790', 'D'),
    'Other labelled': ('#927400', 'v'),
    'Unidentified': ('#596773', 'o'),
}


def apply_style():
    """Set sizes for figures placed at a final width of 6.5 inches."""
    matplotlib.rcParams.update({
        'font.family': 'DejaVu Sans',
        'font.size': 9,
        'mathtext.fontset': 'dejavusans',
        'axes.labelsize': 9,
        'axes.titlesize': 10,
        'axes.titleweight': 'semibold',
        'axes.labelcolor': INK,
        'axes.edgecolor': MUTED,
        'axes.linewidth': .65,
        'text.color': INK,
        'xtick.color': MUTED,
        'ytick.color': MUTED,
        'xtick.labelsize': 8.5,
        'ytick.labelsize': 8.5,
        'xtick.major.size': 3,
        'ytick.major.size': 3,
        'xtick.major.width': .65,
        'ytick.major.width': .65,
        'legend.fontsize': 8.5,
        'legend.frameon': False,
        'axes.unicode_minus': True,
        'pdf.fonttype': 42,
        'ps.fonttype': 42,
        'savefig.facecolor': 'white',
    })


def style_axes(ax, *, grid_axis=None):
    for side in ('top', 'right'):
        ax.spines[side].set_visible(False)
    for side in ('left', 'bottom'):
        ax.spines[side].set_color(MUTED)
        ax.spines[side].set_linewidth(.65)
    if grid_axis:
        ax.grid(axis=grid_axis, color=GRID, linewidth=.6)
        ax.set_axisbelow(True)
