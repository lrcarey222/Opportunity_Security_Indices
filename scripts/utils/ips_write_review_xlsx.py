"""Write the US pilot review pack workbook from the sheet CSVs that scripts/45_build_us_pilot_review_pack.R writes.

The R side owns the content; this only lays it out: header style, frozen header row, wrapped text, wide reasoning columns,
expert-input columns shaded, and dropdowns (disagreement_reason, review_status) fed from a hidden Lists sheet.
openpyxl is used because openxlsx-built workbooks on this machine lose their xl/drawings parts and Excel refuses them.

Usage: python scripts/utils/ips_write_review_xlsx.py <csv_dir> <out.xlsx>
"""
import csv, sys
from openpyxl import Workbook
from openpyxl.styles import Alignment, Font, PatternFill
from openpyxl.worksheet.datavalidation import DataValidation
from openpyxl.utils import get_column_letter

src, out = sys.argv[1], sys.argv[2]
ORDER = ["Guide", "Cells", "Policies", "Sub-scores", "Questions", "Lists"]
EXPERT = {"expert_score", "expert_comments", "disagreement_reason", "recommended_adjustment", "review_status", "reviewer",
          "reviewed_on", "expert_answer"}
WIDE = {"need_and_coverage", "flags", "algorithm_reasoning", "policy_name", "expert_comments", "recommended_adjustment",
        "sample_reason", "question", "current_behaviour", "options", "Guide", "meaning"}
NUMERIC = {"algorithm_score", "algorithm_max", "n_records"}
head_font, head_fill = Font(bold=True), PatternFill("solid", start_color="DDE6EE", end_color="DDE6EE")
exp_fill = PatternFill("solid", start_color="FFF6DD", end_color="FFF6DD")
wrap = Alignment(wrap_text=True, vertical="top")

wb = Workbook()
wb.remove(wb.active)
for name in ORDER:
    with open(f"{src}/{name}.csv", encoding="utf-8", newline="") as f:
        rows = list(csv.reader(f))
    ws = wb.create_sheet(name)
    header = rows[0]
    for r, row in enumerate(rows, start=1):
        for c, v in enumerate(row, start=1):
            col = header[c - 1]
            if r > 1 and col in NUMERIC and v != "":
                try: v = float(v)
                except ValueError: pass
            cell = ws.cell(row=r, column=c, value=None if v == "" else v)
            cell.alignment = wrap
            if r == 1:
                cell.font, cell.fill = head_font, head_fill
            elif col in EXPERT:
                cell.fill = exp_fill
    for c, col in enumerate(header, start=1):
        ws.column_dimensions[get_column_letter(c)].width = 110 if col == "Guide" else 48 if col in WIDE else 9 if col in ("review_id", "level", "country") else 16
    ws.freeze_panes = "D2" if name in ("Cells", "Policies", "Sub-scores") else "A2"
    n = len(rows)
    if name in ("Cells", "Policies", "Sub-scores") and n > 1:
        def col_letter(h): return get_column_letter(header.index(h) + 1)
        reasons = sum(1 for _ in open(f"{src}/Lists.csv", encoding="utf-8")) - 1
        dv1 = DataValidation(type="list", formula1=f"=Lists!$A$2:$A${reasons + 1}", allow_blank=True)
        dv2 = DataValidation(type="list", formula1="=Lists!$B$2:$B$6", allow_blank=True)
        dv3 = DataValidation(type="decimal", operator="between", formula1="0", formula2="100", allow_blank=True)
        for dv, h in ((dv1, "disagreement_reason"), (dv2, "review_status"), (dv3, "expert_score")):
            ws.add_data_validation(dv)
            dv.add(f"{col_letter(h)}2:{col_letter(h)}{n}")
wb["Lists"].sheet_state = "hidden"
wb.save(out)
print(f"wrote {out}")
