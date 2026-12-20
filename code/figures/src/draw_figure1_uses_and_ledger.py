#!/usr/bin/env python3
"""Stacked wallet examples with what happens, ledger patterns, and purpose.

The original vector sketches are clipped from figure1-option-l-page-2.pdf.
The reserve curve is reflected horizontally to show accumulation and recolored
to match the reserve wallet; its axes and labels remain upright. Settlement uses weeks
and the reserve also uses weeks, with schematic scales and no equal-total claim.
"""
from pathlib import Path
import argparse
import re
from io import BytesIO
import pymupdf
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.colors import to_rgb
from matplotlib.patches import Rectangle

from figure_style import (apply_style, INK, MUTED, RULE, BLUE,
                          PALE_BLUE, PALE_GREY)


def make_accumulating_reserve(document):
    """Reflect and recolor the reserve paths in an in-memory source copy."""
    page = document[0]
    pattern = rb'357\.12 390\.96 m\n(?:[0-9.]+ [0-9.]+ l\n)+(?:h\n)?\n(?:f|S)'
    content = page.read_contents()
    paths = re.findall(pattern, content)
    if len(paths) != 2 or not paths[0].endswith(b'f') or not paths[1].endswith(b'S'):
        raise ValueError('Expected the original reserve fill and stroke in Option L.')

    def reflect(match):
        path = match.group(0)
        if path.endswith(b'S'):
            # Keep the rising trace at its final height. The fill still closes
            # to the baseline, but that boundary is not a terminal withdrawal.
            path = path.replace(b'357.12 390.96 m\n357.12 447.12 l\n',
                                b'357.12 447.12 m\n', 1)
        # Scope the reserve color to these two paths, preserving the source's
        # transparency, line width, axes, labels, and original PDF on disk.
        rgb = ' '.join(f'{value:.10f}' for value in to_rgb(BLUE)).encode('ascii')
        return (b'q\n' + rgb + b' rg\n' + rgb + b' RG\n'
                b'-1 0 0 1 884.52 0 cm\n' + path + b'\nQ')

    updated = re.sub(pattern, reflect, content)
    xref = document.get_new_xref()
    document.update_object(xref, '<<>>')
    document.update_stream(xref, updated)
    page.set_contents(xref)


def draw(output, preview=None):
    apply_style()
    height = 7.56
    fig = plt.figure(figsize=(6.5, height))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set(xlim=(0, 6.5), ylim=(0, height), aspect='equal')
    ax.axis('off')

    def text(x, y, value, size=8.5, **kw):
        opts = dict(va='center', ha='left', fontsize=size, color=INK,
                    linespacing=1.25, parse_math=False, zorder=4)
        opts.update(kw)
        return ax.text(x, y, value, **opts)

    def box(x, y, w, h, fill, edge, lw=.7):
        ax.add_patch(Rectangle((x, y), w, h, facecolor=fill,
                              edgecolor=edge, lw=lw, zorder=2))

    def arrow(start, end, color, lw=1.3):
        ax.annotate('', xy=end, xytext=start,
                    arrowprops=dict(arrowstyle='-|>', lw=lw, color=color,
                                    mutation_scale=10, shrinkA=0, shrinkB=0),
                    zorder=3)

    def wallet(cx, cy, title, detail, color, fill):
        box(cx-.725, cy-.36, 1.45, .72, fill, color)
        text(cx, cy+.13, title, 8.6, ha='center', color=color,
             fontweight='semibold')
        text(cx, cy-.14, detail, 7.9, ha='center')

    def counterparty(cx, cy, label, w=1.28, h=.64):
        box(cx-w/2, cy-h/2, w, h, 'white', RULE)
        text(cx, cy, label, 8.4, ha='center')

    # Schematic funding and payments illustrating Crypto.com-to-Visa settlement.
    text(.08, 7.34, '(a) Settlement', 10.5, fontweight='semibold', color=BLUE)
    text(.08, 6.77, 'What happens', 8.4, fontweight='bold', color='#111111')
    text(1.34, 6.77, 'Crypto.com pays Visa in USDC to settle card purchases.', 8.6)
    text(.08, 7.06, 'Transfer volume measures use as a ' + r'$\mathit{payment\ rail}$.',
         8.6, parse_math=True)
    counterparty(.74, 6.08, 'Customer funds')
    wallet(3.00, 6.08, 'Crypto.com', 'Settlement wallet', BLUE, PALE_BLUE)
    counterparty(5.68, 6.08, 'Visa payments', w=1.45, h=.72)
    for y in (5.93, 6.23):
        arrow((1.48, y), (2.17, y), BLUE, lw=1.15)
        arrow((3.82, y), (4.85, y), BLUE, lw=1.15)
    text(1.825, 6.08, 'USDC', 7.9, ha='center', color=BLUE)
    text(4.335, 6.08, 'USDC', 7.9, ha='center', color=BLUE)

    ax.plot([.08, 6.42], [3.94, 3.94], color=RULE, lw=.7)

    # ENS converts treasury Ether to USDC held for future operations.
    text(.08, 3.71, '(b) Store of value', 10.5, fontweight='semibold', color=BLUE)
    text(.08, 3.43, 'The amount held over time measures use as a ' + r'$\mathit{dollar\ reserve}$.',
         8.6, parse_math=True)
    text(.08, 3.14, 'What happens', 8.4, fontweight='bold', color='#111111')
    text(1.34, 3.14, 'Ethereum Name Service converts Ether to USDC for future operations.', 8.6)
    box(.10, 2.31, 1.28, .64, 'white', RULE)
    text(.74, 2.63, 'ENS Ether\nholdings', 8.4, ha='center')
    wallet(3.00, 2.63, 'Conversion', 'Ether to USDC', MUTED, PALE_GREY)
    wallet(5.68, 2.63, 'USDC reserve', 'Store-of-value wallet', BLUE, PALE_BLUE)
    for y in (2.48, 2.78):
        arrow((1.48, y), (2.17, y), MUTED, lw=1.15)
        arrow((3.82, y), (4.85, y), BLUE, lw=1.15)
    text(1.82, 2.63, 'Ether', 7.9, ha='center', color=MUTED)
    text(4.335, 2.63, 'USDC', 8.2, ha='center', color=BLUE)

    # The original Option L vector graphs are placed in these open spaces
    # after saving the surrounding Matplotlib layout; see the PDF clips below.

    # Match line widths and the 0.32-inch gap below each panel's wallet boxes.
    for y in (5.40, 1.95):
        text(.18, y, 'Wallet balance', 8.4, fontweight='bold', color='#111111')
        text(3.00, y, 'Why it matters', 8.4, fontweight='bold', color='#111111')

    text(3.00, 5.16, 'Payment providers need enough liquidity'
         '\nto complete payments reliably.', 8.3, va='top')
    text(3.00, 1.71, 'Holders need protection of their funds and'
         '\nreliable redemption. These reserves can'
         '\ncompete with bank deposits.', 8.3, va='top')

    output.parent.mkdir(parents=True, exist_ok=True)
    background = BytesIO()
    fig.savefig(background, format='pdf', metadata={
        'Title': 'Settlement and store of value: documented uses and schematic balances',
        'Subject': 'What happens, ledger patterns, and why settlement and reserve accumulation matter',
        'Creator': 'assets/draw_figure1_uses_and_ledger.py',
        'CreationDate': None, 'ModDate': None,
    })
    plt.close(fig)

    source = Path(__file__).with_name('figure1-option-l-page-2.pdf')
    # Source coordinates are PDF points measured from the upper-left corner.
    # Include the original axes and balance labels, but no prose.
    clips = [pymupdf.Rect(150., 225., 327., 315.),
             pymupdf.Rect(351.6, 225., 528.6, 315.)]
    with pymupdf.open(stream=background.getvalue(), filetype='pdf') as doc, \
            pymupdf.open(source) as original, pymupdf.open(source) as accumulating:
        make_accumulating_reserve(accumulating)
        # Reuse the exact vector weeks label from panel A for the reserve axis.
        # Modify only the in-memory copy; retain its original right alignment.
        weeks_labels = original[0].search_for('weeks \u2192')
        months_labels = accumulating[0].search_for('months \u2192')
        if len(weeks_labels) != 1 or len(months_labels) != 1:
            raise ValueError('Expected one weeks axis and one months axis.')
        weeks_rect, months_rect = weeks_labels[0], months_labels[0]
        accumulating[0].add_redact_annot(months_rect, fill=(1, 1, 1))
        accumulating[0].apply_redactions(images=0, graphics=0)
        replacement = pymupdf.Rect(months_rect.x1 - weeks_rect.width,
                                   months_rect.y0, months_rect.x1, months_rect.y1)
        accumulating[0].show_pdf_page(replacement, original, 0, clip=weeks_rect)
        page = doc[0]
        for source_doc, clip, bottom, top in zip(
                (original, accumulating), clips, (4.08, .63), (5.22, 1.77)):
            target = pymupdf.Rect(.18*72, (height-top)*72,
                                 3.21*72, (height-bottom)*72)
            page.show_pdf_page(target, source_doc, 0, clip=clip,
                               keep_proportion=True, overlay=True)
        # Remove inherited graph headers; the section heading labels each plot.
        balance_labels = [span for block in page.get_text('dict')['blocks']
                          if 'lines' in block for line in block['lines']
                          for span in line['spans'] if span['text'] == 'balance']
        if len(balance_labels) != 2:
            raise ValueError('Expected one balance label in each ledger sketch.')
        for span in balance_labels:
            page.add_redact_annot(pymupdf.Rect(span['bbox']), fill=(1, 1, 1))
        page.apply_redactions(images=0, graphics=0)
        # Trim the former footer while retaining the panels' original layout.
        page.set_cropbox(pymupdf.Rect(0, 0, 6.5*72, (height-.57)*72))
        doc.save(str(output), garbage=4, deflate=True)
        if preview:
            preview.parent.mkdir(parents=True, exist_ok=True)
            page.get_pixmap(dpi=200, alpha=False).save(str(preview))


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path,
                        default=Path(__file__).with_name('fig_uses_and_ledger.pdf'))
    parser.add_argument('--preview', type=Path)
    args = parser.parse_args()
    draw(args.output, args.preview)
    print(args.output)
