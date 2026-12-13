"""Lay out the Evidence Base review workbook from the sheet CSVs written by scripts/60_evidence_review_pack.R.

The R side owns the content. This only formats it: styled frozen header, wrapped text, column widths, reviewer columns
shaded yellow, links clickable, and dropdowns fed from a hidden Lists sheet. openpyxl is used because openxlsx-built
workbooks on the NEIS machines lose their drawing parts and Excel refuses them (see scripts/utils/ips_write_review_xlsx.py).

Usage: python scripts/utils/eb_write_review_xlsx.py <csv_dir> <out.xlsx>
"""
import csv
import sys

from openpyxl import Workbook
from openpyxl.styles import Alignment, Font, PatternFill
from openpyxl.utils import get_column_letter
from openpyxl.worksheet.datavalidation import DataValidation

src, out = sys.argv[1], sys.argv[2]
ORDER = ["Guide", "Queue", "Estimates", "Findings", "Claims", "Parameters", "Lists"]
REVIEWER = {"decision", "corrected_estimate", "corrected_unit", "corrected_estimate_type", "corrected_source_location",
            "approve_for_model", "corrected_assessment", "corrected_effect_sign", "corrected_causal_designation",
            "corrected_principal_result", "proposed_confidence", "proposed_formulation", "reviewer", "review_date",
            "reviewer_note"}
WIDE = {"title": 40, "finding": 60, "principal_result": 60, "conditions": 40, "limitations": 40, "statement": 45,
        "revised_formulation": 60, "qualifications": 60, "evidence_gaps": 45, "ai_check_note": 45, "context": 40,
        "transferability_limitations": 45, "source_estimates": 40, "reviewer_note": 40, "proposed_formulation": 45,
        "corrected_principal_result": 40, "Guide": 120, "outcome_measure": 30, "treatment_measure": 30,
        "claims_linked": 25, "link": 28, "mechanism": 35, "why_it_matters": 40, "context": 50, "what_to_check": 45, "recorded": 30}
NUMERIC = {"rank", "score", "priority", "estimate", "standard_error", "ci_lower", "ci_upper", "ci_level", "n_supports", "n_contradicts",
           "n_qualifies"}
# Dropdown column -> Lists column, per sheet.
DROPDOWNS = {
    "Queue": {"decision": "estimate_decision", "corrected_assessment": "assessment", "approve_for_model": "approve_for_model"},
    "Estimates": {"decision": "estimate_decision", "approve_for_model": "approve_for_model",
                  "corrected_estimate_type": "estimate_type"},
    "Findings": {"decision": "finding_decision", "corrected_assessment": "assessment",
                 "corrected_effect_sign": "effect_sign", "corrected_causal_designation": "causal_designation"},
    "Claims": {"decision": "claim_decision", "proposed_confidence": "confidence"},
    "Parameters": {"decision": "parameter_decision"},
}
head_font = Font(bold=True)
head_fill = PatternFill("solid", start_color="DDE6EE", end_color="DDE6EE")
rev_fill = PatternFill("solid", start_color="FFF6DD", end_color="FFF6DD")
rev_head = PatternFill("solid", start_color="F5D98B", end_color="F5D98B")
wrap = Alignment(wrap_text=True, vertical="top")

wb = Workbook()
wb.remove(wb.active)
list_cols = {}
for name in ORDER:
    with open(f"{src}/{name}.csv", encoding="utf-8", newline="") as f:
        rows = list(csv.reader(f))
    ws = wb.create_sheet(name)
    if not rows:
        continue
    header = rows[0]
    for r, row in enumerate(rows, start=1):
        for c, v in enumerate(row, start=1):
            col = header[c - 1]
            if r > 1 and col in NUMERIC and v not in ("", "NA"):
                try:
                    v = float(v)
                    if v.is_integer() and col in {"rank", "score", "priority", "n_supports", "n_contradicts", "n_qualifies"}:
                        v = int(v)
                except ValueError:
                    pass
            cell = ws.cell(row=r, column=c, value=None if v in ("", "NA") else v)
            cell.alignment = wrap
            if r == 1:
                cell.font = head_font
                cell.fill = rev_head if col in REVIEWER else head_fill
            elif col in REVIEWER:
                cell.fill = rev_fill
            if r > 1 and col == "link" and isinstance(v, str) and v.startswith("http"):
                cell.hyperlink = v
                cell.font = Font(color="1889B0", underline="single")
    for c, col in enumerate(header, start=1):
        ws.column_dimensions[get_column_letter(c)].width = WIDE.get(col, 16)
    if name != "Guide":
        ws.freeze_panes = "D2" if name == "Queue" else ("C2" if name in ("Estimates", "Findings") else "B2")
        ws.auto_filter.ref = ws.dimensions
    if name == "Lists":
        for c, col in enumerate(header, start=1):
            n = sum(1 for row in rows[1:] if c - 1 < len(row) and row[c - 1] not in ("", "NA"))
            list_cols[col] = f"Lists!${get_column_letter(c)}$2:${get_column_letter(c)}${n + 1}"
        ws.sheet_state = "hidden"

for sheet, spec in DROPDOWNS.items():
    if sheet not in wb.sheetnames:
        continue
    ws = wb[sheet]
    header = [c.value for c in ws[1]]
    nrow = max(ws.max_row, 2)
    for col, lst in spec.items():
        if col not in header or lst not in list_cols:
            continue
        letter = get_column_letter(header.index(col) + 1)
        dv = DataValidation(type="list", formula1=f"={list_cols[lst]}", allow_blank=True)
        ws.add_data_validation(dv)
        dv.add(f"{letter}2:{letter}{nrow}")

wb.save(out)
print(f"Wrote {out}")
