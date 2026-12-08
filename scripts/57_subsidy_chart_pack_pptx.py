"""Assemble the subsidy-value chart pack (NEIS house style) as a 16:9 PowerPoint deck.

Reads chart_pack/slides.json and the card PNGs written by scripts/56_subsidy_chart_pack.R and writes
chart_pack/subsidy_value_chart_pack.pptx: a navy title slide, one slide per card (card left, takeaways and
"why it matters" right, as editable text) and a closing implications slide. When scripts/58 has written
slides_ips.json, the deck has two parts (spending; policy strength), each with a divider and its own closing slide.

    python scripts/57_subsidy_chart_pack_pptx.py [chart_pack_dir]

The folder defaults to $OPSI_SUBSIDY_CHART_DIR/chart_pack, else data/processed/subsidy_comparison/chart_pack under the
repo root. Needs python-pptx.
"""
import json
import os
import sys
from pathlib import Path

from pptx import Presentation
from pptx.dml.color import RGBColor
from pptx.enum.shapes import MSO_SHAPE
from pptx.enum.text import MSO_ANCHOR
from pptx.oxml.ns import qn
from pptx.util import Inches, Pt

NAVY, ORANGE, INK, SECONDARY, MUTED = "001f3e", "f58229", "111827", "374151", "6b7280"
CALLOUT, HAIR, FONT = "fdf1e7", "d1d5db", "Arial"   # Roboto (the cards' face) is not installed on most machines
W, H = 13.333, 7.5


def rgb(h):
    return RGBColor.from_string(h)


def rect(slide, x, y, w, h, fill):
    s = slide.shapes.add_shape(MSO_SHAPE.RECTANGLE, Inches(x), Inches(y), Inches(w), Inches(h))
    s.fill.solid(); s.fill.fore_color.rgb = rgb(fill); s.line.fill.background(); s.shadow.inherit = False
    return s


def text(slide, x, y, w, h, paras, anchor=MSO_ANCHOR.TOP, margin=0.0):
    """paras: list of (text, size_pt, colour, bold, space_after_pt, bullet)."""
    tb = slide.shapes.add_textbox(Inches(x), Inches(y), Inches(w), Inches(h))
    tf = tb.text_frame; tf.word_wrap = True; tf.vertical_anchor = anchor
    for side in ("left", "right", "top", "bottom"):
        setattr(tf, f"margin_{side}", Inches(margin))
    for i, (t, size, col, bold, after, bullet) in enumerate(paras):
        p = tf.paragraphs[0] if i == 0 else tf.add_paragraph()
        p.space_after = Pt(after); p.line_spacing = 1.1
        if bullet:   # a real hanging bullet: orange square, wrapped lines indented under the text
            pPr = p._p.get_or_add_pPr(); pPr.set("marL", str(Inches(0.24))); pPr.set("indent", str(-Inches(0.24)))
            clr = pPr.makeelement(qn("a:buClr"), {}); clr.append(clr.makeelement(qn("a:srgbClr"), {"val": ORANGE})); pPr.append(clr)
            pPr.append(pPr.makeelement(qn("a:buSzPct"), {"val": "70000"}))
            pPr.append(pPr.makeelement(qn("a:buFont"), {"typeface": "Arial"}))
            pPr.append(pPr.makeelement(qn("a:buChar"), {"char": "■"}))
        r = p.add_run(); r.text = t
        r.font.size = Pt(size); r.font.color.rgb = rgb(col); r.font.bold = bold; r.font.name = FONT
    return tb


def title_slide(prs, deck, d):
    s = prs.slides.add_slide(prs.slide_layouts[6])
    rect(s, 0, 0, W, H, NAVY); rect(s, 0, 0, W, 0.09, ORANGE)
    s.shapes.add_picture(str(d / "logo_white.png"), Inches(0.6), Inches(0.55), height=Inches(0.75))
    rect(s, 0.6, 1.75, 0.95, 0.07, ORANGE)
    text(s, 0.6, 2.0, 12.2, 1.0, [(deck["title"], 44, "ffffff", True, 6, False)])
    text(s, 0.6, 3.05, 9.6, 1.0, [(deck["subtitle"], 20, "d1d5db", False, 0, False)])
    x = 0.6
    for st in deck["stats"]:
        text(s, x, 4.65, 3.7, 1.5, [(st["value"], 40, ORANGE, True, 2, False), (st["label"], 15, "ffffff", False, 0, False)])
        x += 4.0
    text(s, 0.6, 6.7, 12, 0.4, [(f"NEIS Center chart pack  |  {deck['date']}  |  Draft for internal review", 12, "9ca3af", False, 0, False)])


def chart_slide(prs, sl, d, k):
    s = prs.slides.add_slide(prs.slide_layouts[6])
    rect(s, 0, 0, W, 0.06, ORANGE)
    h = min(7.42, 6.6 * sl["height_in"] / sl["width_in"]); w = h * sl["width_in"] / sl["height_in"]
    s.shapes.add_picture(str(d / sl["png"]), Inches(0.35), Inches(0), height=Inches(h))   # the card's own orange bar sits on the slide's
    x = 0.35 + w + 0.45; tw = W - x - 0.5
    text(s, x, 0.55, tw, 0.4, [(sl["kicker"], 13, ORANGE, True, 0, False)])
    rect(s, x, 1.0, 0.6, 0.05, ORANGE)
    text(s, x, 1.25, tw, 3.6, [(b, 15, INK, False, 10, True) for b in sl["bullets"]])
    box = rect(s, x, 4.95, tw, 1.95, CALLOUT)
    text(s, x + 0.2, 5.08, tw - 0.4, 1.75, [("Why it matters", 13, "c2620f", True, 4, False), (sl["implication"], 14, INK, False, 0, False)])
    text(s, W - 1.0, 7.08, 0.6, 0.3, [(str(k), 10, MUTED, False, 0, False)])


def divider_slide(prs, title, subtitle, k):
    s = prs.slides.add_slide(prs.slide_layouts[6])
    rect(s, 0, 0, W, H, NAVY); rect(s, 0, 0, W, 0.09, ORANGE)
    rect(s, 0.6, 2.6, 0.95, 0.07, ORANGE)
    text(s, 0.6, 2.85, 12, 1.0, [(title, 36, "ffffff", True, 0, False)])
    text(s, 0.6, 3.75, 10.5, 1.2, [(subtitle, 18, "d1d5db", False, 0, False)])
    text(s, W - 1.0, 7.08, 0.6, 0.3, [(str(k), 10, "9ca3af", False, 0, False)])


def closing_slide(prs, deck, d, k, title="What this means"):
    s = prs.slides.add_slide(prs.slide_layouts[6])
    rect(s, 0, 0, W, 0.06, ORANGE)
    s.shapes.add_picture(str(d / "logo_ink.png"), Inches(0.6), Inches(0.35), height=Inches(0.5))
    rect(s, 0.6, 1.05, 0.6, 0.05, ORANGE)
    text(s, 0.6, 1.2, 12, 0.8, [(title, 30, INK, True, 0, False)])
    big = len(deck["implications"]) > 5 or len(deck["caveats"]) > 5   # longer decks get smaller closing type
    text(s, 0.6, 2.0, 7.0, 5.2, [(t, 13.5 if big else 15, INK, False, 9 if big else 12, True) for t in deck["implications"]])
    rect(s, 8.0, 1.95, 4.75, 5.15, "f3f4f6")
    text(s, 8.2, 2.08, 4.35, 4.95, [("Read with care", 12, SECONDARY, True, 5, False)] +
         [(t, 9.5 if big else 11, SECONDARY, False, 5 if big else 7, True) for t in deck["caveats"]])
    text(s, W - 1.0, 7.08, 0.6, 0.3, [(str(k), 10, MUTED, False, 0, False)])


def main():
    if len(sys.argv) > 1:
        d = Path(sys.argv[1])
    else:
        root = Path(__file__).resolve().parents[1]
        d = Path(os.environ.get("OPSI_SUBSIDY_CHART_DIR", root / "data" / "processed" / "subsidy_comparison")) / "chart_pack"
    deck = json.loads((d / "slides.json").read_text(encoding="utf-8"))
    prs = Presentation(); prs.slide_width = Inches(W); prs.slide_height = Inches(H)
    title_slide(prs, deck, d)
    ips_f = d / "slides_ips.json"   # part 2 (scripts/58), optional
    ips = json.loads(ips_f.read_text(encoding="utf-8")) if ips_f.exists() else None
    k = 2
    if ips:
        divider_slide(prs, deck.get("part_title", "Part 1: What governments spend"), deck.get("part_subtitle", deck["subtitle"]), k); k += 1
    for sl in deck["slides"]:
        chart_slide(prs, sl, d, k); k += 1
    closing_slide(prs, deck, d, k, "What this means: spending" if ips else "What this means"); k += 1
    if ips:
        divider_slide(prs, ips["part_title"], ips["part_subtitle"], k); k += 1
        for sl in ips["slides"]:
            chart_slide(prs, sl, d, k); k += 1
        closing_slide(prs, ips, d, k, "What this means: policy strength")
    out = d / "subsidy_value_chart_pack.pptx"
    prs.save(out)
    print(f"{len(prs.slides)} slides -> {out}")


if __name__ == "__main__":
    main()
