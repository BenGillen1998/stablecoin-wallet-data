"""Figure 2: weekly outcome profiles and holding-time observations.

Weekly profiles use raw-imbalance exports and transaction-first FIFO histograms. The imbalance
miniature is schematic: its interior follows observed log frequencies, but
endpoint marker heights are illustrative. The holding-time panel combines
schematic receipt allocation with observed departure-time frequencies.
Production figure source; the caption is maintained in main.tex.
"""
from pathlib import Path
import argparse
import csv

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import FancyArrowPatch, PathPatch, Polygon, Rectangle
from matplotlib.path import Path as MplPath

from empirical_figure_style import apply_style, style_axes, INK, MUTED, RULE, BLUE, PALE_BLUE

ROOT = Path(__file__).resolve().parent
DATA = ROOT / "adopted-20261124-data"


def observed_profiles():
    def pooled(name):
        with (DATA / name).open(newline="") as handle:
            return [row for row in csv.DictReader(
                line for line in handle if not line.startswith("#"))
                    if row["role"] == "All"]

    gross = sorted(pooled("near_offsetting_by_gross_flow.csv"),
                   key=lambda row: int(row["bin_index"]))
    # Table tab:weekly_components. Asset-use categories partition active weeks.
    total, active, single, ether, stable = 122511, 112603, 64024, 111565, 49617
    both = active - single
    activity = np.array([total - active, active])
    assets = np.array([ether - both, both, stable - both])
    gross_counts = np.array([int(row["weeks"]) for row in gross])
    assert activity.sum() == total
    assert assets.sum() == active
    assert gross_counts.sum() == stable
    return activity / total, assets / active, gross_counts


def observed_imbalance():
    """Regroup observed .02-wide bins exactly into ten .10-wide bins.

    Counts at zero and one remain separate. No source bin is split or
    smoothed; raw observations are not available to create twelve exact bins.
    """
    with (DATA / "imbalance_histogram.csv").open(newline="") as handle:
        rows = [r for r in csv.DictReader(line for line in handle
                                        if not line.startswith("#"))
                if r["role"] == "All"]
    interior = sorted([r for r in rows if float(r["hi"]) > float(r["lo"])],
                      key=lambda r: float(r["lo"]))
    assert len(interior) == 50
    assert np.allclose([float(r["lo"]) for r in interior], np.arange(50)/50)
    assert np.allclose([float(r["hi"]) for r in interior], np.arange(1, 51)/50)
    counts = np.array([int(r["weeks"]) for r in interior]).reshape(10, 5).sum(axis=1)
    atoms = sorted([r for r in rows if float(r["hi"]) == float(r["lo"])],
                   key=lambda r: float(r["lo"]))
    endpoints = np.array([int(r["weeks"]) for r in atoms])
    assert [float(r["lo"]) for r in atoms] == [0., 1.]
    assert counts.sum() == 40676
    assert endpoints.tolist() == [4427, 4514]
    assert counts.sum()+endpoints.sum() == 49617
    return np.linspace(0, 1, 11), counts, endpoints


def holding_time_histogram():
    """Dollar-weighted observed departures, relative to all checked inflow.

    Censored amounts remain in the denominator; their censoring times are
    not departure times and do not enter the histogram.
    """
    def records(name):
        with (DATA / name).open(newline="") as handle:
            return list(csv.DictReader(line for line in handle
                                      if not line.startswith("#")))

    rows = [r for r in records("duration_histogram_log10.csv")
            if r["group"] == "ALL"]
    months = records("same_block_share_by_arrival_month.csv")
    checked = sum(float(r["checked_inflow_usd"]) for r in months)
    immediate = sum(float(r["same_block_usd"]) for r in months)
    completed = sum(float(r["completed_usd"]) for r in rows)
    censored = sum(float(r["censored_usd"]) for r in rows)
    assert np.isclose(immediate+completed+censored, checked, rtol=1e-12)

    # Exact regrouping of .1-wide source bins into .5-wide log-hour bins.
    lower_tenths = np.array([round(10*float(r["log10_hours_lo"])) for r in rows])
    upper_tenths = np.array([round(10*float(r["log10_hours_hi"])) for r in rows])
    assert np.all(upper_tenths-lower_tenths == 1)
    start = (lower_tenths.min()//5)*5
    stop = ((upper_tenths.max()+4)//5)*5
    edge_tenths = np.arange(start, stop+1, 5)
    dollars = np.zeros(len(edge_tenths)-1)
    for left, row in zip(lower_tenths, rows):
        dollars[(left-start)//5] += float(row["completed_usd"])
    assert np.isclose(dollars.sum(), completed, rtol=1e-12)
    edges_hours = 10.**(edge_tenths/10)
    return edges_hours, dollars/checked, immediate/checked


def draw(output: Path, preview: Path = None):
    activity, assets, gross_counts = observed_profiles()
    hours, duration_shares, immediate_share = holding_time_histogram()
    apply_style()
    fig = plt.figure(figsize=(6.5, 4.55))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set(xlim=(0, 6.5), ylim=(0, 4.55))
    ax.axis("off")

    def text(x, y, label, size=9, **kwargs):
        options = dict(ha="center", va="center", fontsize=size, color=INK,
                       linespacing=1.25, parse_math=False)
        options.update(kwargs)
        return ax.text(x, y, label, **options)

    def line(points, color=RULE, width=.8, **kwargs):
        x, y = zip(*points)
        ax.plot(x, y, color=color, linewidth=width, **kwargs)

    def arrow(points, color=MUTED, width=.95, scale=8):
        if len(points) > 2:
            line(points[:-1], color, width)
        ax.add_patch(FancyArrowPatch(points[-2], points[-1],
                     arrowstyle="-|>", mutation_scale=scale, linewidth=width,
                     color=color, shrinkA=0, shrinkB=0, zorder=2))

    def box(cx, cy, label, question, width=1.88, height=.57):
        ax.add_patch(Rectangle((cx - width/2, cy - height/2), width, height,
                     facecolor=PALE_BLUE, edgecolor=BLUE, linewidth=.65, zorder=3))
        text(cx, cy + .135, label, 8.8, fontweight="semibold", zorder=4)
        text(cx, cy - .105, question, 7, color=MUTED, zorder=4)

    text(.25, 4.26, "(a) Weekly flows", 10, ha="left", fontweight="semibold")
    text(3.57, 4.26, "(b) Holding times", 10, ha="left", fontweight="semibold")
    line([(3.38, .29), (3.38, 4.35)], RULE, .65)

    center = 1.19
    ys = [3.43, 2.58, 1.73, .88]
    labels = ["Activity", "Asset use", "Total flow", "Imbalance"]
    questions = ["Did the wallet send\nor receive transfers?", "Which assets are transferred?",
                 "What is total inflow plus outflow?",
                 "What is absolute net flow\nrelative to total flow?"]
    for y, label, question in zip(ys, labels, questions):
        box(center, y, label, question)
    for high, low in zip(ys, ys[1:]):
        arrow([(center, high - .29), (center, low + .29)], MUTED, .7, 6)

    # Observed profiles; imbalance endpoint heights are schematic.
    # Each profile has its own scale.
    x0, x1 = 2.36, 3.18
    for row, cy in enumerate(ys):
        baseline = cy - .11
        if row == 1:
            for y, label, share in zip([cy + .17, cy, cy - .17],
                    ["Ether only", "Both", "Stablecoins only"], assets):
                text(2.28, y, label, 6, ha="left", color=MUTED)
                # A minimum-width marker keeps the rare category visible
                # in this schematic; exact shares remain in Table 1.
                bar_width = max(.34*share, .025)
                ax.add_patch(Rectangle((3.00, y - .035), bar_width, .07,
                             facecolor=BLUE, edgecolor="none"))
            continue
        if row != 3:
            line([(x0, baseline), (x1, baseline)], RULE, .65)
        if row == 0:
            ticks = [x0 + .15, x1 - .15]
            names = ["No", "Yes"]
            shares = activity
            for x, share, label in zip(ticks, shares, names):
                height = .29*share
                if row == 0 and label == "No":
                    height = .04  # Minimum visible height in the schematic.
                ax.add_patch(Rectangle((x - .055, baseline), .11, height,
                             facecolor=BLUE, edgecolor="none"))
                text(x, baseline - .13, label, 6.6, color=MUTED)
        elif row == 2:
            # Equal-width log-dollar bins; end bins pool their respective tails.
            width = (x1 - x0) / len(gross_counts)
            for j, count in enumerate(gross_counts):
                ax.add_patch(Rectangle((x0 + j*width, baseline), width*.92,
                             .26*count/gross_counts.max(), facecolor=BLUE,
                             edgecolor="none"))
            text((x0+x1)/2, baseline - .13, "log USD", 6.2, color=MUTED)
        else:
            edges, counts, endpoints = observed_imbalance()
            all_counts = np.r_[counts, endpoints]
            lower = np.floor(np.log2(all_counts.min()))
            upper = np.ceil(np.log2(all_counts.max()))
            # Retain the observed interior log-frequency shape. Endpoint
            # marker heights are illustrative, as stated in the caption.
            count_height = lambda count: .28*(np.log2(count)-lower)/(upper-lower)
            plot_left = x0
            line([(plot_left, baseline), (x1, baseline)], RULE, .65)
            # Display-only padding separates the interior distribution from
            # the two atoms in this schematic; bin counts/heights are unchanged.
            endpoint_gap = .06
            interior_left = plot_left + endpoint_gap
            interior_width = x1 - plot_left - 2*endpoint_gap
            bin_width = interior_width/len(counts)
            for left, count in zip(edges[:-1], counts):
                ax.add_patch(Rectangle((interior_left+interior_width*left+.04*bin_width,
                             baseline), .92*bin_width, count_height(count),
                             facecolor=BLUE, edgecolor="none"))
            # The zero atom is emphasized at the author's request. Its
            # height is deliberately not presented as an observed count.
            endpoint_heights = [.31, count_height(endpoints[1])]
            assert endpoint_heights[0] > count_height(counts[0])
            for x, height in zip([plot_left, x1], endpoint_heights):
                line([(x, baseline), (x, baseline+height)], INK, 1)
                ax.scatter([x], [baseline+height], s=7, color=INK, zorder=5)
            for x, label in [(plot_left, "0"), (x1, "1")]:
                text(x, baseline-.13, label, 6.6, color=MUTED)

    # A hypothetical 100-USDC inflow splits into departures and an amount held.
    # Band thickness follows these example amounts, not estimated sample shares.
    wallet_left, wallet_right = 4.14, 6.43
    wallet_bottom, wallet_top = 1.44, 2.87
    ax.add_patch(Rectangle((wallet_left, wallet_bottom), wallet_right-wallet_left,
                 wallet_top-wallet_bottom, facecolor=PALE_BLUE, edgecolor=MUTED,
                 linewidth=.65, zorder=0))
    text(wallet_right-.10, wallet_top-.12, "wallet", 8.6, ha="right", va="top")

    origin, later, end = 4.50, 5.54, 5.78
    bottom = 1.62
    inflow_usdc = 100
    immediate_usdc, delayed_usdc, retained_usdc = 25, 50, 25
    assert immediate_usdc + delayed_usdc + retained_usdc == inflow_usdc
    amount_scale = .60 / inflow_usdc
    immediate, delayed, retained = (amount_scale * amount for amount in
                                    (immediate_usdc, delayed_usdc, retained_usdc))
    total = immediate + delayed + retained
    after_first = delayed + retained
    radius = .22
    first_split = origin - immediate/2 - radius
    later_split = later - delayed/2 - radius
    # Blue tracks one inflow, as for the first new inflow in Figure 6.
    text(3.79, 2.47, "Stablecoin\ninflow", 7.6, color=BLUE)

    # A common lower edge shows the remaining amount narrowing at each split.
    arrow_base, head_flare = end-.19, .04
    band = [(3.60, bottom), (arrow_base, bottom),
            (arrow_base, bottom-head_flare), (end, bottom+retained/2),
            (arrow_base, bottom+retained+head_flare),
            (arrow_base, bottom+retained),
            (later_split, bottom+retained), (later_split, bottom+after_first),
            (first_split, bottom+after_first), (first_split, bottom+total),
            (3.60, bottom+total)]
    ax.add_patch(Polygon(band, closed=True, facecolor=BLUE,
                         edgecolor="none", zorder=2))
    # Direction cue within the thick inflow, without changing its width.
    line([(3.83, bottom+total/2+.095), (3.94, bottom+total/2),
          (3.83, bottom+total/2-.095)], "white", 1.1, zorder=4)

    def departure(start, width, base):
        # Concentric quarter-circle boundaries preserve thickness through the
        # turn; the cubic approximation has horizontal/vertical end tangents.
        k = 4*(np.sqrt(2)-1)/3
        outer = radius+width
        turn_y = base+outer
        inner_x, outer_x = start+radius, start+outer
        cx = (inner_x+outer_x)/2
        shoulder, tip = 3.02, 3.19
        vertices = [(start, base),
                    (start+k*outer, base), (outer_x, turn_y-k*outer),
                    (outer_x, turn_y), (outer_x, shoulder),
                    (outer_x+.045, shoulder), (cx, tip),
                    (inner_x-.045, shoulder), (inner_x, shoulder),
                    (inner_x, turn_y),
                    (inner_x, turn_y-k*radius), (start+k*radius, base+width),
                    (start, base+width), (start, base)]
        codes = [MplPath.MOVETO, MplPath.CURVE4, MplPath.CURVE4,
                 MplPath.CURVE4] + [MplPath.LINETO]*6 + [MplPath.CURVE4]*3 + [MplPath.CLOSEPOLY]
        ax.add_patch(PathPatch(MplPath(vertices, codes), facecolor=BLUE,
                              edgecolor="none", zorder=3))

    departure(first_split, immediate, bottom+after_first)
    departure(later_split, delayed, bottom+retained)
    text(origin, 3.43, "Same-block\ndeparture", 8)
    text(later, 3.43, "Later\ndeparture", 8)
    text(end+.08, bottom+retained/2, "Still held", 8, ha="left")

    # One continuous axis includes the zero mass. Linear scaling near zero
    # joins logarithmic positive hours without a break or a fictitious log(0).
    duration_ax = fig.add_axes([4.08/6.5, .48/4.55, 2.10/6.5, .56/4.55])
    duration_ax.vlines(0, 0, immediate_share, color=INK, linewidth=1.1)
    duration_ax.scatter([0], [immediate_share], s=11, color=INK, zorder=3)
    duration_ax.bar(hours[:-1], duration_shares,
                    width=np.diff(hours), align="edge", color=BLUE,
                    edgecolor="white", linewidth=.3)
    duration_ax.set_xscale("symlog", base=10, linthresh=.001, linscale=.5)
    # A small empty left margin separates the zero stem from the vertical axis.
    duration_ax.set_xlim(-.001, hours[-1])
    duration_ax.set_ylim(0, .35)
    duration_ax.set_xticks([0, .01, 1, 100, 10000])
    duration_ax.set_xticklabels(["0", "0.01", "1", "100", "10,000"])
    duration_ax.set_yticks([0, .3])
    duration_ax.set_yticklabels(["0%", "30%"])
    duration_ax.set_title("Percentage of incoming stablecoin value",
                          fontsize=7.6, fontweight="normal", pad=6)
    duration_ax.minorticks_off()
    duration_ax.tick_params(axis="both", labelsize=6.8, length=2, pad=2)
    style_axes(duration_ax)
    fig.text(5.13/6.5, .18/4.55, "Holding time (hours)",
             ha="center", va="center", fontsize=7.6, color=INK)

    output.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output)
    if preview is not None:
        preview.parent.mkdir(parents=True, exist_ok=True)
        fig.savefig(preview, dpi=240)
    plt.close(fig)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path,
                        default=ROOT / "fig_weekly_panel.pdf")
    parser.add_argument("--preview", type=Path)
    args = parser.parse_args()
    draw(args.output, args.preview)
