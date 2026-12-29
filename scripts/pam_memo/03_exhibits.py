"""PAM battery memo, step 3: exhibits. Reads the CSVs written by 01_runs.R and 02_economics.R plus existing model outputs and
returns static SVG/HTML fragments (theme-aware through CSS variables). No numbers are typed here except labels."""
import csv, json, math, os, html
ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
D = os.path.join(ROOT, "docs", "portfolio", "pam_battery_memo", "data")
OUT = os.path.join(ROOT, "outputs", "portfolio")
def rd(p): return list(csv.DictReader(open(p, encoding="utf-8")))
def num(x):
    try: return float(x)
    except (TypeError, ValueError): return None
E = html.escape
def svg(w, h, body, label): return f'<div class="scroll"><svg class="ch" viewBox="0 0 {w} {h}" role="img" aria-label="{E(label)}">{body}</svg></div>'
def t(x, y, s, cls="", a="start"): return f'<text x="{x:.1f}" y="{y:.1f}" class="{cls}" text-anchor="{a}">{E(str(s))}</text>'
def ln(x1, y1, x2, y2, c="grid"): return f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{x2:.1f}" y2="{y2:.1f}" class="{c}"/>'

PLANTS = ["LFP cells", "LFP cathode", "Anode graphite, synthetic", "Anode graphite, natural", "NMC precursor (pCAM)", "NMC cathode", "Lithium chemicals", "NMC cells"]
def money(v, unit): return f"${v:,.0f}" if unit == "$/kWh" else f"${v/1000:,.1f}k"

def economics():
    """Break-even price before and after existing policy against the market price, indexed to the untariffed price = 100."""
    L = {(r["plant"], r["basis"], r["layer"]): r for r in rd(os.path.join(D, "economics_layers.csv"))}
    S = {(r["plant"], r["basis"]): r for r in rd(os.path.join(D, "economics_minimum_support.csv")) if r["tool"] == "Loan + price contract" and r["target_p"] == "0.9"}
    x0, x1, lo, hi, top, rh = 215, 1010, 80, 300, 46, 37
    X = lambda v: x0 + (min(v, hi) - lo) / (hi - lo) * (x1 - x0)
    b = "".join(ln(X(g), top - 12, X(g), top + rh * len(PLANTS) - 10) + t(X(g), top - 20, g, "ax", "middle") for g in range(100, 301, 50))
    b += ln(X(100), top - 12, X(100), top + rh * len(PLANTS) - 10, "mkt")
    for i, p in enumerate(PLANTS):
        y = top + i * rh + 12; u = L[(p, "untariffed", "45X")]; m = num(u["market_price"]); un = u["unit"]
        k = lambda v: 100 * v / m
        n, c, f = (num(L[(p, "untariffed", s)]["breakeven"]) for s in ("No federal support", "45X", "45X + federal loan"))
        st = num(S[(p, "untariffed")]["setting"]); dy = num(L[(p, "duties", "45X")]["market_price"])
        b += t(0, y + 1, p, "lab") + t(0, y + 16, f"market price {money(m, un)}{'/kWh' if un == '$/kWh' else '/t'}", "sub")
        b += ln(X(min(k(f), k(st))), y, X(max(k(n), k(st))), y, "span")
        b += f'<line x1="{X(k(dy)):.1f}" y1="{y-11:.1f}" x2="{X(k(dy)):.1f}" y2="{y+11:.1f}" class="duty"><title>{E(p)}: price with today\'s duties {money(dy, un)}</title></line>'
        for v, cl, nm in ((n, "hollow", "break-even, no support"), (c, "mid", "break-even with 45X"), (f, "blue", "break-even with 45X and a federal loan")):
            b += f'<circle cx="{X(k(v)):.1f}" cy="{y:.1f}" r="6" class="{cl}"><title>{E(p)}: {nm} {money(v, un)}</title></circle>'
        xs = X(k(st)); b += f'<path d="M{xs-7:.1f} {y} L{xs:.1f} {y-7} L{xs+7:.1f} {y} L{xs:.1f} {y+7} Z" class="or"><title>{E(p)}: price needed for a 90% chance of investment {money(st, un)}</title></path>'
        b += t(max(X(k(st)), X(k(n))) + 13, y + 5, money(st, un), "val")
    return svg(1080, top + rh * len(PLANTS), b, "Break-even prices of eight representative US battery plants before and after existing federal support")

def tools():
    """Federal cost of moving one first plant from existing policy to a 90% chance of investment, by tool."""
    M = {(r["plant"], r["basis"], r["tool"]): r for r in rd(os.path.join(D, "economics_minimum_support.csv")) if r["target_p"] == "0.9"}
    L = {r["plant"]: r for r in rd(os.path.join(D, "economics_layers.csv")) if r["basis"] == "untariffed" and r["layer"] == "45X"}
    names = ["Loan + price contract", "Loan + ten-year production credit", "Loan + capital grant", "Price contract only", "Ten-year production credit"]
    def c(p, ba, tn):
        r = M[(p, ba, tn)]; v = num(r["fed_pv_new_m"])
        if v is None: return '<td class="n no">cannot</td>'
        best = min(x for x in (num(M[(p, ba, q)]["fed_pv_new_m"]) for q in names) if x is not None)
        return f'<td class="n{" best" if abs(v - best) < 1e-6 else ""}">{v/1000:.1f}</td>'
    h = '<div class="scroll"><table class="tight"><thead><tr><th>First US plant</th><th class="n">Plant cost ($bn)</th>' + "".join(f'<th class="n">{E(n)}</th>' for n in names) + '<th class="n sepl">Loan + price contract, with today\'s duties</th></tr></thead><tbody>'
    for p in PLANTS: h += f'<tr><td>{E(p)}</td><td class="n">{num(L[p]["capex_m"])/1000:.1f}</td>' + "".join(c(p, "untariffed", n) for n in names) + f'<td class="n sep">{num(M[(p,"duties","Loan + price contract")]["fed_pv_new_m"])/1000:.1f}</td></tr>'
    return h + "</tbody></table></div>"

SER = [("all", "US plants, allied purchases and stockpiles", "blue"), ("us_plus_stock", "US plants and stockpiles", "olive"), ("us_build", "US plants only", "or"), ("allied_plus_stock", "Allied purchases and stockpiles", "gray")]
def frontier():
    R = rd(os.path.join(D, "strategies.csv")) + rd(os.path.join(D, "path.csv")); base = num(next(r for r in rd(os.path.join(OUT, "pilot_battery_chain", "scenario_summary.csv")) if r["scenario"] == "B0_2035")["coverage_min"])
    W, H, l, r_, tp, bt = 1080, 400, 52, 800, 20, 46
    top = max(num(q["fiscal_pv"]) / 1000 for q in R if q["status"] == "optimal"); hi = 5 * math.ceil(top / 5); step = 5 if hi <= 35 else 10   # the axis follows the dearest portfolio
    X = lambda v: l + v / hi * (r_ - l); Y = lambda v: H - bt - v * (H - bt - tp)
    b = "".join(ln(l, Y(g / 100), r_, Y(g / 100)) + t(l - 8, Y(g / 100) + 4, f"{g}%", "ax", "end") for g in (0, 20, 40, 60, 80, 100))
    b += "".join(t(X(g), H - bt + 18, f"${g}bn", "ax", "middle") for g in range(0, hi + 1, step)) + t((l + r_) / 2, H - 6, "Federal cost, present value 2027–52", "ax", "middle")
    ends = []
    for k, nm, cl in SER:
        pts = sorted({(round(num(q["fiscal_pv"]) / 1000, 3), round(num(q["coverage_min"]), 4)) for q in R if q["strategy"] == k and q["status"] == "optimal"} | {(0.0, base)})
        fr, best = [], -1          # efficient points only: more coverage for more money
        for x, y in pts:
            if y > best + 1e-4: fr.append((x, y)); best = y
        while any(fr[i][1] >= fr[j][1] and fr[i][0] <= fr[j][0] for j in range(len(fr)) for i in range(len(fr)) if i != j): break
        b += f'<polyline points="{" ".join(f"{X(x):.1f},{Y(y):.1f}" for x, y in fr)}" class="s-{cl}"/>'
        b += "".join(f'<circle cx="{X(x):.1f}" cy="{Y(y):.1f}" r="4.5" class="{cl}"><title>{E(nm)}: {100*y:.0f}% for ${x:.1f}bn</title></circle>' for x, y in fr)
        ends.append([fr[-1], nm, cl])
    ys = sorted(((Y(e[0][1]), e) for e in ends), key=lambda q: q[0]); last = -99
    for y, (pt, nm, cl) in ys:
        yy = max(y, last + 40); last = yy
        w = nm.split(" "); m = (len(w) + 1) // 2
        b += f'<circle cx="826" cy="{yy:.1f}" r="5" class="{cl}"/>' + t(838, yy + 1, " ".join(w[:m]), "lab2") + t(838, yy + 17, " ".join(w[m:]) + f": {100*pt[1]:.0f}% at ${pt[0]:.1f}bn", "sub")
    return svg(W, H, b, "Trusted battery cell coverage against federal cost for four strategies")

# lfp_plant_caps_double is the case in stress.csv files written before 2026-12-28; the two after it replace it. Cases a file lacks are skipped.
CASES = [("lfp_plant_caps_double", "LFP plant limits doubled"), ("lfp_cell_plants_double", "Limit on US LFP cell plants doubled"), ("lfp_cathode_plants_12", "At most 12 US LFP cathode plants"), ("us_cost_down", "US plants 25% cheaper to build, 10% cheaper to run"), ("credit_45x_ten_years", "45X at full rate for ten years"), ("demand_low", "Low EV and storage demand"), ("china_price_high", "Chinese LFP prices 20% higher"), ("capital_cost_down", "Cost of equity 3 points lower, debt 2 lower"), ("risk_premium_low", "Investors less averse to price risk"), ("risk_premium_high", "Investors more averse to price risk"), ("response_steep", "Investors respond sharply to returns"), ("capital_cost_up", "Cost of equity 3 points higher, debt 2 higher"), ("china_price_low", "Chinese LFP prices 20% lower"), ("cutoff_3yr", "Cutoff lasts three years"), ("credit_45x_repealed", "45X repealed for new plants"), ("response_flat", "Investors respond weakly to returns"), ("china_content_up", "Allies rely more on Chinese inputs"), ("pipeline_slips", "US plant pipeline slips"), ("us_cost_up", "US plants 25% dearer to build, 10% dearer to run"), ("allied_supply_half", "Allied supply half as large"), ("demand_high", "High EV and storage demand")]
def stress():
    R = {(r["case"], r["scenario"]): r for r in rd(os.path.join(D, "stress.csv"))}; c0 = num(R[("central", "CELLS80_2035")]["fiscal_pv"]) / 1000
    rows = []
    for k, nm in CASES:
        r = R.get((k, "CELLS80_2035"))
        if not r: continue
        rows.append((nm, num(r["fiscal_pv"]) / 1000 if r["status"] == "optimal" else None, num(r["shortfall"]), num(R[(k, "B500_2035")]["coverage_min"])))
    rows.sort(key=lambda q: (q[1] is None, q[1] if q[1] is not None else q[2] or 0))
    l, r_, tp, rh = 330, 860, 44, 22; hi = max([q[1] for q in rows if q[1]] + [25]); X = lambda v: l + v / hi * (r_ - l)
    H = tp + rh * len(rows) + 6; b = "".join(ln(X(g), tp - 8, X(g), H - 6) + t(X(g), tp - 14, f"${g}bn", "ax", "middle") for g in range(0, int(hi) + 1, 5)) + t(1070, tp - 14, "Coverage at $500m a year", "ax", "end")
    for i, (nm, v, sh, c5) in enumerate(rows):
        y = tp + i * rh + 8; b += t(0, y + 4, nm, "lab2")
        if v is None: b += t(l, y + 4, f"cannot reach 80%: {100*sh:.0f} points short" if sh else "cannot reach 80%", "no")
        else: b += ln(X(min(v, c0)), y, X(max(v, c0)), y, "bar2") + f'<circle cx="{X(v):.1f}" cy="{y}" r="5.5" class="{"blue" if v <= c0 else "or"}"><title>{E(nm)}: ${v:.1f}bn</title></circle>' + t(X(v) + (10 if v >= c0 else -10), y + 4, f"{v:.1f}", "val", "start" if v >= c0 else "end")
        b += t(1070, y + 4, f"{100*c5:.0f}%", "val", "end")
    b += ln(X(c0), tp - 8, X(c0), H - 6, "mkt")
    return svg(1080, H, b, "Federal cost of 80% trusted cells under each stress test"), rows, c0

if __name__ == "__main__":
    for f in (economics, tools, frontier): print(f.__name__, len(f()))
