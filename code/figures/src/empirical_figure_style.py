"""Restrained statistical-figure palette, excluding conceptual Figures 1 and 6.

Blue and black are supported by the supplied applied-statistics figures:
Lin (JRSS-A), Figure 5; Banerjee and Mukherjee, Figures 2 and 6.
Keep the established six role hues where multiple categories overlap.
The original figure_style module remains unchanged for Figures 1 and 6.
This module changes presentation only, never data, limits, or labels.
"""
from __future__ import annotations

import matplotlib
from figure_style import (
    TEAL, AMBER, PALE_BLUE, PALE_TEAL, PALE_AMBER,
    ROLE_ORDER, ROLE_LABELS, ROLE_STYLE,
    OBSERVED_LINE, UNOBSERVED_LINE, OLDER_LOT_FILL, OLDER_LOT_HATCH,
    CENSOR_MARKER,
    apply_style as _original_apply_style,
)

BLUE = '#2166A0'
INK = '#111111'
MUTED = '#555555'
RULE = '#CCCCCC'
GRID = '#E6E6E6'
PALE_GREY = '#F2F2F2'
CONTINUOUS_FILL = '#B9D2E5'
CHARCOAL = '#444444'
HATCH_GREY = '#AAAAAA'
IN = BLUE
OUT = CHARCOAL
POINT_MASS = INK
IMBALANCE_COLOURS = (BLUE, CONTINUOUS_FILL, CHARCOAL)
TIMING_COLOURS = (BLUE, CONTINUOUS_FILL, PALE_GREY)


def apply_style():
    """Preserve all shared typography and geometry; neutralize plot furniture."""
    _original_apply_style()
    matplotlib.rcParams.update({
        'axes.labelcolor': INK,
        'axes.edgecolor': MUTED,
        'text.color': INK,
        'xtick.color': MUTED,
        'ytick.color': MUTED,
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
