"""NEIS integration, step 6: build docs/integration/us_battery_assessment/index.html from template.html and the assessment tables.
Every {{key}} is a computed number and every [[key]] a computed exhibit; the build fails on an unknown key. Look and exhibit
helpers come from the PAM battery memo (scripts/pam_memo).   Usage: python scripts/neis_integration/06_build_page.py"""
import csv, json, os, re, sys
from html import escape as E
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..")); O = os.path.join(ROOT, "outputs", "neis_integration", "usa_batteries"); H = os.path.join(ROOT, "docs", "integration", "us_battery_assessment")
def rd(*p): return list(csv.DictReader(open(os.path.join(O, *p), encoding="utf-8")))
def num(x):
    try: return float(x)
    except (TypeError, ValueError): return None
A = lambda f: rd("assessment", f); bn = lambda v, d=1: f"${v/1000:.{d}f}bn"; pc = lambda v, d=0: f"{100*v:.{d}f}%"
WD = "no one two three four five six seven eight nine ten eleven twelve".split()
obj = {(r["case"], r["portfolio"]): r for r in A("objectives.csv")}; ca = {r["pam_capability"]: r for r in A("chain_assessment.csv")}; comp = {(r["plant"], r["price_basis"], r["learning_case"]): r for r in A("competitiveness.csv")}
mt = A("matching.csv"); hva = {r["case"]: r for r in A("home_vs_allied.csv")}; gaps = A("evidence_gaps.csv"); ch = A("vs_11afa2d9.csv"); sl = rd("links", "supply_ladder.csv"); il = {r["pam_kind"]: r for r in rd("links", "instrument_links.csv")}
facts = json.load(open(os.path.join(O, "assessment", "facts.json"), encoding="utf-8")); fb = json.load(open(os.path.join(O, "feedback", "current.json"), encoding="utf-8")); built = A("built_plants.csv"); ub = {r["pam_capability"]: r for r in rd("links", "us_base.csv")}
o = lambda p, k, c="central": num(obj[(c, p)][k]); od = lambda p, k="fiscal", c="central": "{:.0f}–{:.0f}%".format(100 * o(p, f"odds_{k}_low", c), 100 * o(p, f"odds_{k}_high", c)); F = {}
for k, p in dict(half="half_cover", high="high_cover", mix="mixed", home="half_cover_us", buy="buy_and_store").items():
    F[f"cost_{k}"], F[f"res_{k}"], F[f"odds_{k}"], F[f"ores_{k}"], F[f"olow_{k}"] = bn(o(p, "fiscal_pv")), bn(o(p, "resource_pv")), od(p), od(p, "resource"), od(p, "fiscal", "graphite_low"); F[f"kept_{k}"] = pc(o(p, "security_cells_kept")); F[f"pl_{k}"] = f'{o(p, "capability_us_plants"):.1f}'
F["kept0"], F["kept0_low"], F["kept_law"], F["kept_law_funded"], F["kept_label"] = (pc(o(p, "security_cells_kept", c)) for p, c in (("no_new_money", "central"), ("no_new_money", "graphite_low"), ("existing_law_label", "existing_law_atlas"), ("existing_law_funded", "existing_law_atlas"), ("existing_law_label", "central")))
F["high_ev"], F["high_strict"], F["half_ev"], F["half_strict"], F["high_low"] = (bn(o(p, "fiscal_pv", c)) for p, c in (("high_cover", "evidence_learning"), ("high_cover", "strict"), ("half_cover", "evidence_learning"), ("half_cover", "strict"), ("high_cover", "graphite_low")))
F["extra_home"], F["extra_home_pc"], F["extra_plants"], F["home_per_plant"], F["extra_res"] = bn(num(hva["central"]["extra_fiscal"])), pc(num(hva["central"]["extra_fiscal_share"])), f'{num(hva["central"]["extra_plants"]):.0f}', bn(num(hva["central"]["cost_per_extra_plant"])), bn(num(hva["central"]["extra_resource"]))
F["low_adds"] = bn(o("high_cover", "fiscal_pv", "graphite_low") - o("high_cover", "fiscal_pv")); F["extra_plants"] = f'{num(hva["central"]["extra_plants"]):.1f}'; F["peak_high"], F["kwh_half"], F["kwh_high"] = bn(o("high_cover", "fiscal_peak_year")), f'${o("half_cover","affordability_usd_per_kwh"):.2f}', f'${o("high_cover","affordability_usd_per_kwh"):.2f}'
T = facts["tariff"]; F["t_buy"], F["t_save"], F["t_nmc"], F["t_lfp"] = f'${T["buyer_cost_pv"]/1000:.0f}bn', f'${T["federal_saving_80"]/1000:.0f}bn', f'${T["price_rise_nmc"]:.0f}', f'${T["price_rise_lfp"]:.0f}'
ev = lambda p, k, b="untariffed", c="evidence_only": num(comp[(p, b, c)][k]); gap = lambda p, c="evidence_only", b="untariffed": ev(p, "full_cost_first", b, c) / ev(p, "market", b, c) - 1
F["g_li"], F["g_camn"], F["g_celln"], F["g_caml"], F["g_gra"], F["g_celll"], F["g_pcam"] = (pc(gap(p)) for p in ("lithium_us", "cathode_us", "cells_nmc_us", "cathode_lfp_us", "natural_us", "cells_lfp_us", "pcam_us"))
F["caml_run"], F["caml_mkt"], F["caml_run_m"] = f'${ev("cathode_lfp_us","running_cost_first"):,.0f}', f'${ev("cathode_lfp_us","market"):,.0f}', f'${ev("cathode_lfp_us","running_cost_first",c="model_central"):,.0f}'
F["caml_chance"], F["caml_chance_m"] = pc(ev("cathode_lfp_us", "chance_running_first")), pc(ev("cathode_lfp_us", "chance_running_first", c="model_central"))
F["n_par"], F["n_par_base"] = f'{ev("cells_nmc_us","plants_to_parity"):.0f}', f'{ev("cells_nmc_us","plants_to_parity",c="evidence_existing"):.0f}'; F["n_near_base"] = f'{ev("cells_nmc_us","plants_to_near_market",c="evidence_existing"):.0f}'; F["room_nmc"] = f'{ev("cells_nmc_us","us_room_plants"):.0f}'
keep = lambda c, p: sum(num(r["expected_plants"]) for r in built if r["case"] == c and r["portfolio"] == p and r["after_support"] != "stops")
F["keep_half"], F["keep_half_ev"], F["keep_high"], F["keep_high_ev"] = ("none" if keep(c, p) < .05 else f"{keep(c, p):.1f}" for c, p in (("central", "half_cover"), ("evidence_learning", "half_cover"), ("central", "high_cover"), ("evidence_learning", "high_cover")))
F["mat_end"], F["ctr_max"], F["loan_max"] = str(int(num(il["materials"]["last_signing_year"]))), str(int(num(il["materials"]["contract_years_max"]))), pc(num(il["materials"]["loan_share_max"]))
F["runs"], F["n_pf"], F["n_case"] = str(facts["runs"]), WD[facts["portfolios"]], WD[facts["cases"]]; F["inputs_id"], F["fb_id"] = facts["inputs_id"], fb["release_id"]; F["n_gap"], F["n_req"] = str(len(gaps)), str(len(fb["requests"]))
L = {r["rung"]: num(r["value_2035"]) for r in sl if r["pam_capability"] == "US_GRAPHITE"}; F["gr_dem"] = f'{num(ca["US_GRAPHITE"]["demand_2035"]):.0f}'
F["gr_gross"], F["gr_us"], F["gr_pam"], F["gr_hi"], F["gr_lo"] = (f"{L[k]:.0f}" for k in ("Gross allied capacity", "Reaching the United States", "Counted by PAM as partner supply", "Priced like anode material", "From known anode makers"))
lv = lambda res, st: num(next(r for r in ch if r["result"].startswith(res) and r["step"] == st)["value"]); F["old_high"], F["old_half"] = bn(lv("Cost of keeping 80%", "Commit 11afa2d9")), bn(lv("Cost of keeping half", "Commit 11afa2d9"))
F["pat_lfp"] = pc(num(ca["US_CAM_LFP"]["us_patent_share"]))

# ---- exhibits ----
CH = dict(secure="Secure", catch_up="Compete: Catch Up", preserve="Compete: Preserve", partner="Compete: Partner", deploy="Deploy"); ORDER = ["US_LI_CHEM", "US_PCAM", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_CELLS_NMC", "US_CELLS_LFP"]
RD = {"not within reach on this evidence": "not in reach", "near the market price after more US plants": "near, after more plants", "competitive after more US plants": "yes, after more plants", "near the market price now": "near now", "competitive now": "yes, now"}
LAW = dict(existing_with_limits="Existing power, tighter terms", not_shown="Legal basis not shown", existing="Existing power", new_law="Needs a new law", new_money="Needs new money")
AF = {"keeps running": "keeps running", "stops": "stops", "stands alone": "stands alone"}
def chain():
    h = '<div class="scroll"><table class="audit"><thead><tr><th>Step</th><th>Explorer choice</th><th class="n">US plants running</th><th class="n">Need met in a cutoff, 2035</th><th class="n">Cost above market price, first plant</th><th>After support ends</th><th>Could it compete?</th><th>Can support be signed?</th></tr></thead><tbody>'
    for k in ORDER:
        r = ca[k]; lo = num(r["covered_no_policy_low_graphite"]); c0 = num(r["covered_no_policy"]); cls = "h0" if c0 < .4 else "h1" if c0 < .6 else "h2" if c0 < .9 else "h3"; g = num(r["gap_share"]); gc = "h3" if g < 0 else "h2" if g < .15 else "h1" if g < .4 else "h0"
        rng = f"<small>{pc(lo)} if allied graphite is scarce</small>" if abs(lo - c0) > .005 else ""; a, b = AF[r["after_support_evidence"]], AF[r["after_support_model"]]
        aft = a.capitalize() if a == b else f"{a.capitalize()}<small>{b} if PAM&#39;s learning holds</small>"; w, z = RD[r["reading_worst"]], RD[r["reading_best"]]
        h += f'<tr><td><b>{E(r["label"])}</b></td><td>{CH[r["choice"]]}</td><td class="n">{int(num(r["us_plants_running"])) or "none"}</td><td class="n {cls}">{pc(c0)}{rng}</td><td class="n {gc}">{pc(g)}</td><td>{aft}</td><td>{w.capitalize()} to {z}</td><td>{LAW[r["legal_finding"]]}, to {int(num(r["last_signing_year"]))}</td></tr>'
    return h + "</tbody></table></div>"

PL = [("cells_nmc_us", "Nickel-based cells"), ("lithium_us", "Lithium chemicals"), ("cathode_us", "Nickel cathode material"), ("pcam_us", "Nickel cathode precursor"), ("cathode_lfp_us", "LFP cathode material"), ("cells_lfp_us", "LFP cells"), ("natural_us", "Anode graphite, natural"), ("synthetic_us", "Anode graphite, synthetic")]
def t(x, y, s, c="", a="start"): return f'<text x="{x:.1f}" y="{y:.1f}" class="{c}" text-anchor="{a}">{E(str(s))}</text>'
def cost():
    x0, x1, lo, hi, top, rh = 200, 1000, 25, 275, 40, 38; X = lambda v: x0 + (min(v, hi) - lo) / (hi - lo) * (x1 - x0); yb = top + rh * len(PL) - 10
    b = "".join(f'<line x1="{X(g):.1f}" y1="{top-12}" x2="{X(g):.1f}" y2="{yb}" class="{"mkt" if g == 100 else "grid"}"/>' + t(X(g), top - 20, "market price" if g == 100 else f"{g-100:+d}%", "lab2" if g == 100 else "ax", "middle") for g in range(50, 276, 50))
    for i, (p, n) in enumerate(PL):
        y = top + i * rh + 10; m = ev(p, "market"); un = comp[(p, "untariffed", "evidence_only")]["unit"]; f = lambda v: f"${v:,.0f}" + ("/kWh" if un == "$/kWh" else " a tonne")
        run, full, m8 = ev(p, "running_cost_first"), ev(p, "full_cost_first"), ev(p, "full_cost_8th", c="model_central"); k = lambda v: 100 * v / m
        b += t(0, y + 1, n, "lab") + t(0, y + 16, f"market {f(m)}", "sub") + f'<line x1="{X(k(min(run, m8))):.1f}" y1="{y}" x2="{X(k(full)):.1f}" y2="{y}" class="span"/>'
        for v, c, l in ((run, "hollow", "running cost of the first plant"), (full, "blue", "full cost of the first plant")): b += f'<circle cx="{X(k(v)):.1f}" cy="{y}" r="6.5" class="{c}" tabindex="0"><title>{E(n)}: {l} {f(v)}, {k(v)-100:+.0f}% against the market price</title></circle>'
        xs = X(k(m8)); b += f'<path d="M{xs-7:.1f} {y} L{xs:.1f} {y-7} L{xs+7:.1f} {y} L{xs:.1f} {y+7} Z" class="or" tabindex="0"><title>{E(n)}: full cost of the eighth plant if PAM\'s learning rate holds {f(m8)}, {k(m8)-100:+.0f}%</title></path>' + t(X(k(full)) + 13, y + 5, f"{k(full)-100:+.0f}%", "val")
    return f'<div class="scroll"><svg class="ch" viewBox="0 0 1080 {yb+8}" role="img" aria-label="Running cost and full cost of a first US plant, and full cost of an eighth plant, against the untariffed market price, for eight plant types">{b}</svg></div>'

TOOLS = [("credit_45x", "45X credit as enacted"), ("tariff", "Today’s duties, plus 45X"), ("loan_only", "Federal loan"), ("grant", "Capital grant"), ("credit_45x_longer", "Ten-year production credit"), ("price_contract", "Price contract"), ("loan_and_price", "Loan and price contract")]
MP = [("NMC cells", "Nickel-based cells"), ("Lithium chemicals", "Lithium chemicals"), ("NMC cathode", "Nickel cathode material"), ("NMC precursor (pCAM)", "Nickel cathode precursor"), ("LFP cathode", "LFP cathode material"), ("LFP cells", "LFP cells"), ("Anode graphite, natural", "Anode graphite, natural"), ("Anode graphite, synthetic", "Anode graphite, synthetic")]
def match():
    M = {(r["plant"], r["tool"]): r for r in mt}; short = {"existing power, tighter terms": "existing power, tighter terms", "legal basis not shown": "legal basis not shown", "needs a new law": "needs a new law", "needs new money": "needs new money"}; cl = {"existing power, tighter terms": "h3", "legal basis not shown": "h1", "needs a new law": "h1", "needs new money": "h1"}
    h = '<div class="scroll"><table class="heat"><thead><tr><th></th>' + "".join(f"<th>{n}</th>" for _, n in TOOLS) + "</tr></thead><tbody>"
    for p, n in MP:
        h += f"<tr><th>{n}</th>"
        for k, _ in TOOLS:
            r = M[(p, k)]; v = num(r["chance_recorded_terms"]) if r["legal_finding"] == "existing_with_limits" else num(r["chance_with_tool"])
            if r["reading"] == "too weak alone": h += f'<td class="hx">too weak<br>{"even 99% of plant cost falls short" if v is None else ("under 1% chance" if v < .01 else pc(v) + " chance")}</td>'
            else:
                c = num(r["cost_used_m"]); h += f'<td class="{cl[r["reading"]]}"><b>${c:,.0f}m</b><br><small>{short[r["reading"]]}</small></td>'
        h += "</tr>"
    return h + "</tbody></table></div>"

PF = [("no_new_money", "No new money", "Plants already coming"), ("buy_and_store", "Buy from allies and store", "$500m a year"), ("build_us", "Build in the US only", "$500m a year"), ("mixed", "Best mix", "$500m a year"), ("half_cover", "Half of cells, least cost", "All tools"), ("half_cover_us", "Half of cells, no new allied purchases", "US plants and a stockpile"), ("high_cover", "80% of cells, least cost", "All tools")]
def pf():
    h = '<div class="scroll"><table class="dash"><thead><tr><th rowspan="2">Portfolio</th><th class="n">Security</th><th class="n sepl" colspan="2">Capability</th><th class="n sepl" colspan="2">Fiscal and real cost</th><th class="n sepl">Affordability</th><th class="n sepl">Investment</th><th class="n sepl">Value</th></tr><tr><th class="n">Cells kept in a cutoff</th><th class="n sepl">US plants likely to open</th><th class="n">Running after support: evidence only / PAM’s learning</th><th class="n sepl">Federal cost</th><th class="n">Real resource cost</th><th class="n sepl">Federal cost per kWh of batteries bought</th><th class="n sepl">US investment that would not happen anyway</th><th class="n sepl">Yearly cutoff odds to break even</th></tr></thead><tbody>'
    for k, n, s in PF:
        z = o(k, "fiscal_pv") == 0; pl = o(k, "capability_us_plants"); ke = f"{keep('evidence_learning', k):.1f} / {keep('central', k):.1f}".replace("0.0", "none") if pl > .5 else "–"
        h += f'<tr{" class=sel" if k == "half_cover" else ""}><td><b>{n}</b><small>{s}</small></td><td class="n">{pc(o(k, "security_cells_kept"))}</td><td class="n sep">{f"{pl:.1f}" if pl > .5 else "none"}</td><td class="n">{ke}</td><td class="n sep">{"none" if z else bn(o(k, "fiscal_pv"))}</td><td class="n">{"none" if z else bn(o(k, "resource_pv"))}</td><td class="n sep">{"none" if z else f"${o(k, chr(97)+"ffordability_usd_per_kwh"):.2f}"}</td><td class="n sep">{bn(o(k, "investment_induced")) if o(k, "investment_induced") else "none"}</td><td class="n sep">{"–" if z else od(k)}</td></tr>'
    return h + "</tbody></table></div>"
def bars(rows, mx, unit):
    return '<div class="bars">' + "".join(f'<div class="brow"><div class="lab">{E(n)}<small>{E(s)}</small></div><div class="trk">' + (f'<div class="bar{" hot" if hot else ""}" style="width:{100*v/mx*.82:.1f}%"></div><span class="v" style="left:{100*v/mx*.82:.1f}%">{unit(v)}</span>' if v is not None else '<span class="v" style="left:0">not known</span>') + f'</div><div class="cum">{E(c)}</div></div>' for n, s, v, c, hot in rows) + "</div>"
def law():
    v = lambda p, c="central": 100 * o(p, "security_cells_kept", c); m = lambda p, c="central": bn(o(p, "fiscal_pv", c)) + " federal"
    return bars([("Existing powers, today’s money", "Recorded legal limits applied", v("existing_law_label", "existing_law_atlas"), "nothing affordable helps", 0), ("Existing powers, $500m a year", "Cathode contracts signed by " + F["mat_end"] + ", plus a stockpile", v("existing_law_funded", "existing_law_atlas"), m("existing_law_funded", "existing_law_atlas"), 0), ("Same money, limits lifted", "Adds allied purchases and a second round of US plants", v("existing_law_funded"), m("existing_law_funded"), 1)], 60, lambda x: f"{x:.0f}% of cells kept")
def ladder():
    s = {"Gross allied capacity": "Battery-grade supply outside China and the US, 2035. For every buyer in the world", "Counted by PAM as partner supply": "Labelled 2024 imports. 10.5 kt has no derivation on file", "Reaching the United States": "All imports from outside China, 2024. All grades", "Priced like anode material": "Imports worth $4,000 a tonne or more. A high case", "From known anode makers": "Imports from South Korea and Japan. A low case", "Qualified and contracted": "No public record"}
    return bars([(k, s[k], L[k], "", k == "Counted by PAM as partner supply") for k in s], max(v for v in L.values() if v), lambda x: f"{x:,.0f} kt")
def change():
    st = [r["step"] for r in ch if r["result"].startswith("Cost of keeping 80%")]; q = ["Cost of keeping 80%", "Cost of keeping half", "Cells kept"]
    h = '<table class="stack"><thead><tr><th></th><th class="n">Cost of 80% of cells</th><th class="n">Cost of half of cells</th><th class="n">Cells kept at $500m a year</th></tr></thead><tbody>'
    for s in st:
        d = [next(r for r in ch if r["result"].startswith(x) and r["step"] == s) for x in q]; lev = d[0]["kind"] == "level"; v = [num(r["value"]) for r in d]; sg = lambda x, f: ("" if lev else "+" if x > 0 else "−") + f(abs(x)); z = lambda x, f, e: "no change" if not lev and abs(x) < e else sg(x, f)
        h += f'<tr{" class=tot" if lev else ""}><td>{E(s)}</td><td class="n">{z(v[0], lambda x: bn(x, 2), 5)}</td><td class="n">{z(v[1], lambda x: bn(x, 2), 5)}</td><td class="n">{z(v[2], lambda x: pc(x, 1) if lev else f"{100*x:.1f} points", .0005)}</td></tr>'
    return h + "</tbody></table>"
MOD = dict(aib="Explorer", capability="Capability module", atlas="Institutional Atlas", pam="PAM", evidence_base="Evidence Base")
def gap_tab():
    def eff(r):
        a, b = num(r["central_value"]), num(r["case_value"])
        if a is None: return ""
        return " Tested: " + (f"{pc(a)} of cells kept falls to {pc(b)}." if r["tested_metric"].startswith("cover") else f"the cost of 80% rises from {bn(a)} to {bn(b)}.")
    rank = dict(high=0, medium=1, low=2); return '<table class="stack"><thead><tr><th>Gap</th><th>Why it matters</th><th>What would close it</th><th>Owner</th><th>Priority</th></tr></thead><tbody>' + "".join(f'<tr><td><b>{E(r["topic"])}</b><small>{E(r["gap"])}</small></td><td>{E(r["effect"])}{eff(r)}</td><td>{E(r["closes_with"])}</td><td>{MOD[r["owner"]]}</td><td>{r["priority"].capitalize()}</td></tr>' for r in sorted(gaps, key=lambda r: rank[r["priority"]])) + "</tbody></table>"
def req(): return '<table class="stack"><thead><tr><th>To</th><th>Proposed change</th><th>Why</th></tr></thead><tbody>' + "".join(f'<tr><td>{MOD[r["to"]]}</td><td><b>{E(r["title"])}</b></td><td>{E(r["detail"])}</td></tr>' for r in fb["requests"]) + "</tbody></table>"
X = dict(chain=chain(), cost=cost(), match=match(), pf=pf(), law=law(), ladder=ladder(), change=change(), gaps=gap_tab(), requests=req())

def logo(x):
    col = dict(re.findall(r'const (\w+) = "(#\w+)"', x)); out = ""
    for p in re.findall(r"<path(.*?)/>", x, re.S): d = re.search(r'\bd="([^"]+)"', p).group(1); f = re.search(r"fill=\{(\w+)\}", p); out += f'<path fill="{col[f.group(1)] if f else "currentColor"}" d="{d}"/>'
    return f'<svg class="logo" viewBox="44 306.8 524 164.4" role="img" aria-label="NEIS Center">{out}</svg>'
tpl = open(os.path.join(H, "template.html"), encoding="utf-8").read(); css = re.search(r"<style>(.*?)</style>", open(os.path.join(ROOT, "docs", "portfolio", "pam_battery_memo", "template.html"), encoding="utf-8").read(), re.S).group(1)
used = set(re.findall(r"\{\{(\w+)\}\}", tpl)); miss = used - set(F) - {"logo", "css"}; assert not miss, miss
if "--facts" in sys.argv:
    for k in sorted(F): print(k, F[k], "" if k in used else "(unused)")
tpl = tpl.replace("{{css}}", css).replace("{{logo}}", logo(open(os.path.join(ROOT, "dashboard", "src", "components", "Logo.tsx"), encoding="utf-8").read()))
for k, v in F.items(): tpl = tpl.replace("{{" + k + "}}", v)
for k, v in X.items(): assert f"[[{k}]]" in tpl, k; tpl = tpl.replace(f"[[{k}]]", v)
open(os.path.join(H, "index.html"), "w", encoding="utf-8", newline="\n").write(tpl); print("built", len(tpl) // 1024, "KB")
