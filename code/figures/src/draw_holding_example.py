#!/usr/bin/env python3
"""Draw a chronological, receipt-colored wallet-flow example.

Amounts and allocations come from wallet_example.py, not empirical data.
Widths are proportional to dollars. Event groups are chronological but spaced
schematically; events within each labeled time group share its timestamp.
"""
from pathlib import Path
import argparse
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.path import Path as MplPath
from matplotlib.patches import PathPatch, Rectangle, Polygon
from figure_style import apply_style, INK, MUTED, RULE, BLUE, TEAL, AMBER, PALE_BLUE
from wallet_example import RECEIPTS, OUTFLOWS, ALLOCATIONS, REMAINING, FOLLOWUP_HOURS

COLORS = {'O': '#8B649B', 'A': BLUE, 'B': TEAL, 'C': AMBER}
SCALE = .012  # Inches of band width per illustrative USD million.


def draw(output, preview=None):
    apply_style()
    fig = plt.figure(figsize=(6.5, 4.35))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set(xlim=(0, 6.5), ylim=(0, 4.35), aspect='equal')
    ax.axis('off')
    receipts = {r.key: r for r in RECEIPTS}

    def allocated(origin, destination):
        return sum(a[2] for a in ALLOCATIONS
                   if a[0] == origin and a[1] == destination)

    def text(x, y, label, size=8.2, **kwargs):
        return ax.text(x, y, label, fontsize=size,
                       color=kwargs.pop('color', INK),
                       va=kwargs.pop('va', 'center'), parse_math=False, **kwargs)

    def band(origin, start, end, bottom, amount):
        ax.add_patch(Rectangle((start, bottom), end-start, amount*SCALE,
                              facecolor=COLORS[origin], edgecolor='white',
                              linewidth=.35, zorder=2))

    def duration_labels(x, y, destination):
        """Describe each portion in words, distinguishing held from departed."""
        rows = [a for a in ALLOCATIONS if a[1] == destination]
        for i, (origin, _, amount, elapsed, censored) in enumerate(rows):
            if censored:
                label = f'${amount}m held for > {elapsed} h'
            elif elapsed == 0:
                label = f'${amount}m in same\ntransaction'
            else:
                label = f'${amount}m after {elapsed} h'
            text(x, y + (.5*(len(rows)-1)-i)*(.23 if destination == 'held' else .36),
                 label, 7.8,
                 color=COLORS[origin], ha='center', fontweight='semibold')

    def inflow(origin, join, bottom, radius=.12):
        """A proportional inlet turns from upward to rightward movement."""
        width = receipts[origin].amount*SCALE
        lower = .98
        cy = bottom-radius
        outer = radius+width
        left, right = join-outer, join-radius
        k = 4*(2**.5-1)/3
        vertices = [(left, lower), (left, cy),
                    (left, cy+k*outer), (join-k*outer, bottom+width),
                    (join, bottom+width), (join, bottom),
                    (join-k*radius, bottom), (right, cy+k*radius),
                    (right, cy), (right, lower), (left, lower)]
        codes = [MplPath.MOVETO, MplPath.LINETO] + [MplPath.CURVE4]*3 + [MplPath.LINETO] + [MplPath.CURVE4]*3 + [MplPath.LINETO, MplPath.CLOSEPOLY]
        ax.add_patch(PathPatch(MplPath(vertices, codes),
                              facecolor=COLORS[origin], edgecolor='white',
                              linewidth=.35, zorder=2))
        # A white direction cue stays inside the inlet.
        center = (left+right)/2
        half = min(.055, width*.28)
        ax.plot([center-half, center, center+half], [1.105, 1.17, 1.105],
                color='white', lw=.9, zorder=3)
        text(center, .79, f'USDC\n${receipts[origin].amount}m', 8.2,
             ha='center', color=COLORS[origin], fontweight='semibold',
             linespacing=1.05)
        return left, right

    def departure(key, start, bottom, components, radius=.15, straight_origin=None):
        """Turn contiguous amount bands upward, keeping their source colors.

        Components are in bottom-to-top layout order, not allocation priority.
        A same-time receipt can continue vertically beside the curved older
        amounts. White outlines distinguish crossings from a junction.
        """
        expected = {a[0]: a[2] for a in ALLOCATIONS if a[1] == key}
        drawn = dict(components)
        straight_amount = 0
        if straight_origin:
            straight_amount = allocated(straight_origin, key)
            assert straight_amount == receipts[straight_origin].amount
            assert all(a[3] == 0 for a in ALLOCATIONS
                       if a[0] == straight_origin and a[1] == key)
            drawn[straight_origin] = straight_amount
        assert drawn == expected
        curved_total = sum(amount for _, amount in components)*SCALE
        total = curved_total+straight_amount*SCALE
        cy = bottom+curved_total+radius
        shaft_left, shaft_right = start+radius, start+radius+total
        center = (shaft_left+shaft_right)/2
        shoulder, tip = 3.15, 3.34
        k = 4*(2**.5-1)/3
        offset = 0
        for origin, amount in components:
            width = amount*SCALE
            outer = curved_total+radius-offset
            inner = outer-width
            low = bottom+offset
            vertices = [(start, low), (start+k*outer, low),
                        (start+outer, cy-k*outer), (start+outer, cy),
                        (start+outer, shoulder), (start+inner, shoulder),
                        (start+inner, cy), (start+inner, cy-k*inner),
                        (start+k*inner, low+width), (start, low+width),
                        (start, low)]
            codes = [MplPath.MOVETO] + [MplPath.CURVE4]*3 + [MplPath.LINETO]*3 + [MplPath.CURVE4]*3 + [MplPath.CLOSEPOLY]
            ax.add_patch(PathPatch(MplPath(vertices, codes),
                                  facecolor=COLORS[origin], edgecolor='white',
                                  linewidth=.7, zorder=4))
            # Each color occupies its proportional share of the arrowhead base.
            head_left = shaft_left-.045 + (inner-radius)/total*(total+.09)
            head_right = shaft_left-.045 + (outer-radius)/total*(total+.09)
            ax.add_patch(Polygon([(head_left, shoulder), (head_right, shoulder),
                                  (center, tip)], facecolor=COLORS[origin],
                                 edgecolor='white', linewidth=.25, zorder=5))
            offset += width
        assert abs(offset-curved_total) < 1e-10
        if straight_origin:
            left = shaft_left+curved_total
            width = straight_amount*SCALE
            ax.add_patch(Rectangle((left, .98), width, shoulder-.98,
                                  facecolor=COLORS[straight_origin], edgecolor='white',
                                  linewidth=.7, zorder=4))
            head_left = shaft_left-.045+curved_total/total*(total+.09)
            ax.add_patch(Polygon([(head_left, shoulder),
                                  (shaft_right+.045, shoulder), (center, tip)],
                                 facecolor=COLORS[straight_origin], edgecolor='white',
                                 linewidth=.25, zorder=5))
            inlet_center = left+width/2
            ax.plot([inlet_center-.055, inlet_center, inlet_center+.055],
                    [1.105, 1.17, 1.105], color='white', lw=.9, zorder=5)
            text(inlet_center, .79, f'USDC\n${straight_amount}m', 8.2,
                 ha='center', color=COLORS[straight_origin], fontweight='semibold',
                 linespacing=1.05)
        return center

    def immediate_split(origin, destination, left, retained_bottom, radius=.15):
        """One vertical receipt: immediate value continues straight upward.

        The retained portion peels off to the right. A single outline keeps
        the incoming amount visually intact until these two portions split.
        """
        amount = receipts[origin].amount
        departing = allocated(origin, destination)
        retained = amount-departing
        assert 0 < departing < amount
        assert all(a[3] == 0 for a in ALLOCATIONS if a[1] == destination)
        out_width, held_width = departing*SCALE, retained*SCALE
        shaft_right = left+out_width
        stem_right = left+amount*SCALE
        join = stem_right+radius
        center = left+out_width/2
        lower, shoulder, tip = .98, 3.15, 3.34
        cy = retained_bottom-radius
        outer = radius+held_width
        k = 4*(2**.5-1)/3
        vertices = [(left, lower), (left, shoulder),
                    (left-.045, shoulder), (center, tip),
                    (shaft_right+.045, shoulder), (shaft_right, shoulder),
                    (shaft_right, cy),
                    (shaft_right, cy+k*outer), (join-k*outer, retained_bottom+held_width),
                    (join, retained_bottom+held_width), (join, retained_bottom),
                    (join-k*radius, retained_bottom), (stem_right, cy+k*radius),
                    (stem_right, cy), (stem_right, lower), (left, lower)]
        codes = ([MplPath.MOVETO] + [MplPath.LINETO]*6 +
                 [MplPath.CURVE4]*3 + [MplPath.LINETO] +
                 [MplPath.CURVE4]*3 + [MplPath.LINETO, MplPath.CLOSEPOLY])
        ax.add_patch(PathPatch(MplPath(vertices, codes),
                              facecolor=COLORS[origin], edgecolor='white',
                              linewidth=.7, zorder=4))
        inlet_center = (left+stem_right)/2
        ax.plot([inlet_center-.055, inlet_center, inlet_center+.055],
                [1.105, 1.17, 1.105], color='white', lw=.9, zorder=5)
        text(inlet_center, .79, f'USDC\n${amount}m', 8.2,
             ha='center', color=COLORS[origin], fontweight='semibold',
             linespacing=1.05)
        return (left, stem_right), join, center

    ax.add_patch(Rectangle((.03, 1.30), 6.40, 1.67,
                          facecolor=PALE_BLUE, edgecolor=MUTED, linewidth=.65,
                          zorder=0))

    # Purple arrives at 0 h; blue follows at 10 h. Green goes straight through
    # at 16 h and older purple fills the gap. Orange arrives at 19 h and stays
    # while the remaining purple and some blue depart at 22 h.
    # Carried balances after events: 20 -> 40 -> 30 -> 40 -> 25.
    stock_top = 2.50
    o_bottom = stock_top-receipts['O'].amount*SCALE
    o_after_second = receipts['O'].amount-allocated('O', 'out-2')
    o_remaining_top = o_bottom+o_after_second*SCALE
    a_retained = receipts['A'].amount-allocated('A', 'out-1')
    a_remaining_bottom = o_bottom-a_retained*SCALE
    a_held = allocated('A', 'held')
    c_bottom = a_remaining_bottom-receipts['C'].amount*SCALE
    final_top = a_remaining_bottom+a_held*SCALE
    assert allocated('O', 'held') == allocated('B', 'held') == 0
    assert a_held+allocated('C', 'held') == REMAINING
    assert abs((final_top-c_bottom)/SCALE-REMAINING) < 1e-10

    # Horizontal inventory and incoming ribbons are drawn before departures.
    o_join = .64
    o_stem = inflow('O', o_join, o_bottom)
    band('O', o_join, 2.85, o_bottom, receipts['O'].amount)
    band('O', 2.85, 4.45, o_bottom, o_after_second)

    a_stem, a_join, x_first = immediate_split('A', 'out-1', 1.45,
                                            a_remaining_bottom)
    band('A', a_join, 4.45, a_remaining_bottom, a_retained)
    band('A', 4.45, 6.12, a_remaining_bottom, a_held)
    c_stem = inflow('C', 4.22, c_bottom, radius=.10)
    band('C', 4.22, 6.12, c_bottom, receipts['C'].amount)

    x_second = departure('out-2', 2.85, o_remaining_top,
                      [('O', allocated('O', 'out-2'))], straight_origin='B')
    b_left = 2.85+.15+allocated('O', 'out-2')*SCALE
    b_stem = (b_left, b_left+receipts['B'].amount*SCALE)
    x_third = departure('out-3', 4.45, final_top,
                         [('A', allocated('A', 'out-3')),
                          ('O', allocated('O', 'out-3'))])

    outflows = {o.key: o for o in OUTFLOWS}
    # Keep each total and its timing breakdown together above the arrow.
    # Align the first timing line across outflows with one or two components.
    for x, key in [(x_first, 'out-1'), (x_second, 'out-2'), (x_third, 'out-3')]:
        text(x, 4.14, f'Outflow: ${outflows[key].amount}m', 8.5,
             ha='center', fontweight='semibold')
        n_parts = sum(a[1] == key for a in ALLOCATIONS)
        duration_labels(x, 3.84-.5*(n_parts-1)*.36, key)

    # Blue is partially retained; the later orange receipt remains untouched.
    center = (c_bottom+final_top)/2
    total = REMAINING*SCALE
    offset = 0
    for origin, amount in [('C', allocated('C', 'held')), ('A', a_held)]:
        low = c_bottom-.04+offset/REMAINING*(total+.08)
        high = c_bottom-.04+(offset+amount)/REMAINING*(total+.08)
        ax.add_patch(Polygon([(6.12, low), (6.12, high), (6.42, center)],
                            facecolor=COLORS[origin], edgecolor='white',
                            linewidth=.25, zorder=3))
        offset += amount
    text(5.70, 2.79, f'Still held: ${REMAINING}m', 8.4,
         ha='center', fontweight='semibold')
    duration_labels(5.70, 2.46, 'held')

    # One continuous schematic timeline, with a tick at each event time.
    ax.annotate('', xy=(6.39, .51), xytext=(.06, .51),
                arrowprops=dict(arrowstyle='->', color=RULE, lw=.7))
    time_ticks = [((o_stem[0]+o_stem[1])/2, f"{receipts['O'].hour} h"),
                  ((a_stem[0]+a_stem[1])/2, f"{receipts['A'].hour} h"),
                  ((b_stem[0]+b_stem[1])/2, f"{receipts['B'].hour} h"),
                  ((c_stem[0]+c_stem[1])/2, f"{receipts['C'].hour} h"),
                  (x_third, f"{outflows['out-3'].hour} h"),
                  (6.20, f'{FOLLOWUP_HOURS} h')]
    for x, label in time_ticks:
        ax.plot([x, x], [.48, .59], color=MUTED, lw=.7)
        text(x, .29, label, 8.3, ha='center')

    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output, metadata={
        'Title': f'A {FOLLOWUP_HOURS}-hour USDC sequence and its reconstructed holding-time records',
        'Subject': 'Same-transaction turnover, FIFO allocations across receipts, and funds still held; proportional amounts and schematic event spacing',
        'Creator': 'assets/draw_holding_example.py',
        'CreationDate': None, 'ModDate': None,
    })
    if preview:
        preview.parent.mkdir(parents=True, exist_ok=True)
        fig.savefig(preview, dpi=200)
    plt.close(fig)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path,
                        default=Path(__file__).with_name('fig_holding_example.pdf'))
    parser.add_argument('--preview', type=Path)
    args = parser.parse_args()
    draw(args.output, args.preview)
    print(args.output)
