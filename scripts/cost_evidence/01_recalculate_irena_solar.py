"""Recalculate IRENA's Solar PV Supply Chain Cost Tool for every country it carries.

The published workbook solves one country at a time and its report tabulates only four of the six countries. This script
reads the workbook's own formulas, evaluates them for each country at the common plant scale the report uses for its
country comparison (section 5.2: 50 t of polysilicon in the workbook's units, 4 GW of wafers, cells and modules), and
checks the result against the report's Table 10. It never changes the workbook. It stops, and writes nothing, if a
published total is not reproduced to the three decimals IRENA prints.

Usage (the workbook is a download and is not committed):
  python scripts/cost_evidence/01_recalculate_irena_solar.py <irena_cost_model_v1.xlsx>
  or set IRENA_SOLAR_TOOL to the workbook's path.

Source: IRENA (2026), Solar PV Supply Chain Cost Tool: Methodology, results and analysis,
https://www.cleanenergyministerial.org/resource/solar-pv-supply-chain-cost-tool/
Needs openpyxl. Output: data/reference/cost_evidence/irena_solar_recalculated.csv
"""

import csv
import os
import sys
import warnings
from pathlib import Path

import openpyxl
from openpyxl.formula import Tokenizer
from openpyxl.utils import range_boundaries

warnings.filterwarnings("ignore", category=UserWarning)

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "data" / "reference" / "cost_evidence" / "irena_solar_recalculated.csv"

CALC = "Cost Model_Calculations"
COUNTRIES = {"China": "China", "Vietnam": "Viet Nam", "India": "India", "Australia": "Australia", "Germany": "Germany", "US": "United States"}
# report section 5.2: the same capacity in every market (Inputs!F11, F12: polysilicon; F23, F24: wafer, cell, module)
COMMON_SCALE = {("Inputs", "F11"): 50000, ("Inputs", "F12"): 70000, ("Inputs", "F23"): 4e9, ("Inputs", "F24"): 6e9}
# TOPCon, 2025, all steps domestic; each step excludes the steps before it
OUTPUTS = [("polysilicon", "I25", "USD/kg"), ("wafer", "I48", "USD/W"), ("pv-cell", "I69", "USD/W"),
           ("module-assembly", "I92", "USD/W"), ("module-chain", "I96", "USD/W")]
PUBLISHED = {"Vietnam": 0.180, "India": 0.191, "Australia": 0.256, "Germany": 0.284}  # Table 10, all-domestic, USD/Wp

FUNCS = {"IF": "IF_(lambda:", "AND": "AND_(", "OR": "OR_(", "SUM": "SUM_(", "INDEX": "INDEX_(", "MATCH": "MATCH_(",
         "ISNUMBER": "ISNUM_(", "NA": "NA_(", "COLUMN": "FIRST_(", "COLUMNS": "FIRST_("}
OPS = {"=": "==", "<>": "!=", "^": "**"}


def flat(x):
    return [z for row in x for z in row] if isinstance(x, list) else [x]


class Model:
    """Evaluates the workbook's formulas for one country; `over` replaces cells before evaluation."""

    def __init__(self, wb, country, over):
        self.wb, self.memo = wb, {**over, ("Inputs", "C3"): country}

    def raw(self, sheet, ref):
        key = (sheet, ref.replace("$", ""))
        if key not in self.memo:
            v = self.wb[sheet][key[1]].value
            v = getattr(v, "text", v)  # array formulas
            self.memo[key] = self.evaluate(sheet, v) if isinstance(v, str) and v.startswith("=") else v
        return self.memo[key]

    def cells(self, sheet, ref):
        c1, r1, c2, r2 = range_boundaries(ref.replace("$", ""))
        ws = self.wb[sheet]
        return [[self.raw(sheet, ws.cell(r, c).coordinate) for c in range(c1, c2 + 1)] for r in range(r1, r2 + 1)]

    def evaluate(self, sheet, formula):
        src, stack = [], []
        for t in Tokenizer(formula.replace("\n", " ")).items:
            if t.type == "OPERAND" and t.subtype == "RANGE":
                s, ref = sheet, t.value
                if "!" in ref:
                    s, ref = ref.rsplit("!", 1)
                    s = s.strip("'")
                src.append(f"{'R' if ':' in ref else 'C'}({s!r},{ref!r})")
            elif t.type == "OPERAND" and t.subtype == "TEXT":
                src.append(repr(t.value[1:-1]))
            elif t.type == "OPERAND" and t.subtype == "NUMBER":
                src.append(repr(float(t.value)))
            elif t.type == "FUNC" and t.subtype == "OPEN":
                stack.append(t.value[:-1])
                src.append(FUNCS[stack[-1]])
            elif t.type == "PAREN" and t.subtype == "OPEN":
                stack.append("(")
                src.append("(")
            elif t.type in ("FUNC", "PAREN"):
                stack.pop()
                src.append(")")
            elif t.type == "SEP":
                src.append(", lambda:" if stack and stack[-1] == "IF" else ",")
            elif t.type.startswith("OPERATOR"):
                src.append(OPS.get(t.value, t.value))
            elif t.type != "WHITE-SPACE":
                raise ValueError(f"formula token not handled: {t.type} {t.value!r}")
        number = lambda v: isinstance(v, (int, float)) and not isinstance(v, bool)

        def not_available():
            raise ValueError("the workbook returned #N/A")

        env = {
            "__builtins__": {},
            "C": lambda s, r: 0 if self.raw(s, r) is None else self.raw(s, r),
            "R": self.cells,
            "IF_": lambda cond, yes, no=lambda: False: yes() if cond() else no(),
            "AND_": lambda *a: all(a),
            "OR_": lambda *a: any(a),
            "SUM_": lambda *a: sum(z for x in a for z in flat(x) if number(z)),
            "INDEX_": lambda r, i, j=1: r[int(i) - 1][int(j) - 1],
            "MATCH_": lambda v, r, m=0: flat(r).index(v) + 1,
            "ISNUM_": lambda v: number(v) and v != 0,  # an empty user-input cell reads as 0
            "NA_": not_available,
            "FIRST_": lambda *a: 1,  # COLUMN()/COLUMNS() only index the first year, the one read here
        }
        return eval("".join(src), env)  # noqa: S307 - only tokens built above from the workbook's formulas


def main():
    path = sys.argv[1] if len(sys.argv) > 1 else os.environ.get("IRENA_SOLAR_TOOL", "")
    if not path or not Path(path).is_file():
        sys.exit("Give the path of IRENA's workbook (irena_cost_model_v1.xlsx), or set IRENA_SOLAR_TOOL.")
    wb = openpyxl.load_workbook(path)
    rows, wrong = [], []
    for key, name in COUNTRIES.items():
        m = Model(wb, key, COMMON_SCALE)
        values = {p: m.raw(CALC, ref) for p, ref, _ in OUTPUTS}
        for p, _, unit in OUTPUTS:
            rows.append({"product": p, "economy": name, "value": f"{values[p]:.5f}", "unit": unit, "year": 2025,
                         "published_total": PUBLISHED.get(key, "") if p == "module-chain" else ""})
        if key in PUBLISHED and round(values["module-chain"], 3) != PUBLISHED[key]:
            wrong.append(f"{name}: {values['module-chain']:.4f}, published {PUBLISHED[key]:.3f}")
    if wrong:
        sys.exit("Table 10 not reproduced, nothing written: " + "; ".join(wrong))
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with OUT.open("w", newline="\n", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        w.writeheader()
        w.writerows(rows)
    print(f"{len(rows)} rows for {len(COUNTRIES)} countries; all {len(PUBLISHED)} published totals reproduced -> {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
