"""Measure China's production cost shares from Figure 7.18 of the IEA's Energy Technology Perspectives 2026 (p. 326).

The figure prints no numbers, but its bars are vector rectangles, so each segment's share is its height over the height
of the axis. The script reads the outlined rectangles, stacks them by column and writes one share per product and input.
It stops, and writes nothing, if a column does not add up to 100% or disagrees with the figures the report states in its
text (pp. 325-326).

Usage: python scripts/cost_model/01_measure_iea_cost_shares.py <EnergyTechnologyPerspectives2026.pdf>
  or set IEA_ETP_2026_PDF. The report is a free download, CC BY 4.0, and is not committed.
Needs pymupdf. Output: data/reference/cost_model/iea_cost_shares.csv
"""

import csv
import os
import sys
from collections import defaultdict
from pathlib import Path

import pymupdf

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "data" / "reference" / "cost_model" / "iea_cost_shares.csv"
PAGE = 326
AXIS_BOTTOM, AXIS_TOP = 546.19, 403.07  # 0% and 100%, in page points
OWN = ["capex", "fixed_opex", "labour", "energy", "materials"]  # bottom to top in every column
# column centre (page points) -> product, and what sits above its own inputs, bottom to top
COLUMNS = [
    (129.4, "module-assembly", ["upstream:pv-cell"]), (160.2, "pv-cell", ["upstream:wafer"]), (190.9, "wafer", ["upstream:polysilicon"]),
    (221.6, "polysilicon", []), (252.4, "wind-turbine", ["upstream:nacelle", "upstream:blade", "upstream:tower"]),
    (283.2, "nacelle", []), (313.9, "blade", []), (344.7, "tower", []), (375.4, "battery-cells", ["upstream:anode", "upstream:cathode"]),
    (406.2, "anode", []), (437.0, "cathode", []), (467.7, "electrolyser", []), (498.5, "heat-pump", []),
]
# Stated in the text: (product, input, low, high)
STATED = [
    ("polysilicon", "energy", 0.45, 0.55), ("module-assembly", "energy", 0.035, 0.065), ("anode", "energy", 0.17, 0.23),
    ("battery-cells", "energy", 0.03, 0.065), ("battery-cells", "capex", 0.08, 0.12), ("module-assembly", "capex", 0, 0.05),
    ("nacelle", "capex", 0, 0.05), ("heat-pump", "capex", 0, 0.05),
]


def segments(page):
    """Outlined rectangles inside the plot, by column, as (bottom share, top share)."""
    height = AXIS_BOTTOM - AXIS_TOP
    out = defaultdict(set)
    for drawing in page.get_drawings():
        if drawing.get("fill") and drawing["rect"].width > 60:
            continue  # the coloured fills repeat the outlines
        for item in drawing["items"]:
            if item[0] != "re":
                continue
            r = item[1]
            if not (18 < r.width < 23 and r.y0 > AXIS_TOP - 1 and r.y1 < AXIS_BOTTOM + 1):
                continue
            column = min(range(len(COLUMNS)), key=lambda i: abs(COLUMNS[i][0] - (r.x0 + r.x1) / 2))
            out[column].add((round((AXIS_BOTTOM - r.y1) / height, 4), round((AXIS_BOTTOM - r.y0) / height, 4)))
    return out


def main():
    pdf = sys.argv[1] if len(sys.argv) > 1 else os.environ.get("IEA_ETP_2026_PDF")
    if not pdf:
        sys.exit("give the path of the IEA Energy Technology Perspectives 2026 PDF")
    page = pymupdf.open(pdf)[PAGE - 1]
    if "Figure 7.18" not in page.get_text():
        sys.exit(f"Figure 7.18 is not on page {PAGE} of this file")
    found, shares, problems = segments(page), {}, []
    for i, (_, product, upstream) in enumerate(COLUMNS):
        own = [] if product == "wind-turbine" else OWN
        stack = sorted(found[i])
        for (_, top), (bottom, _) in zip(stack, stack[1:]):
            if abs(top - bottom) > 0.0015:
                problems.append(f"{product}: gap or overlap at {top}")
        if not stack or stack[0][0] > 0.0015 or stack[-1][1] < 0.9985:
            problems.append(f"{product}: does not run from 0 to 100%")
        n_up = len(upstream)
        body, above = (stack[: len(stack) - n_up], stack[len(stack) - n_up:]) if n_up else (stack, [])
        if len(body) < len(own):
            problems.append(f"{product}: {len(body)} segments, expected at least {len(own)}")
            continue
        for k, name in enumerate(own):
            # bought components drawn separately (gearbox, generator, compressor) are materials
            segs = body[k:] if name == "materials" else [body[k]]
            shares[product, name] = sum(t - b for b, t in segs)
        for name, (b, t) in zip(upstream, above):
            shares[product, name] = t - b
    for product, name, low, high in STATED:
        if not low <= shares.get((product, name), -1) <= high:
            problems.append(f"{product} {name}: measured {shares.get((product, name))}, the text says {low} to {high}")
    if problems:
        sys.exit("nothing written: " + "; ".join(problems))
    with open(OUT, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["product", "component", "share"])
        for (product, name), v in shares.items():
            w.writerow([product, name, f"{v:.4f}"])
    print(f"{len(shares)} shares for {len(COLUMNS)} products -> {OUT.relative_to(ROOT).as_posix()}")


if __name__ == "__main__":
    main()
