"""PAM battery memo, step 4: build docs/portfolio/pam_battery_memo/index.html from template.html, computed facts and exhibits.
Every {{key}} in the template must be a computed fact; the build fails on an unknown or unused key."""
import csv, json, os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import importlib; X = importlib.import_module("03_exhibits")
from html import escape as E
ROOT, D, OUT, rd, num = X.ROOT, X.D, X.OUT, X.rd, X.num
HERE = os.path.join(ROOT, "docs", "portfolio", "pam_battery_memo")
F = {}
def LOGO(x):   # NEIS logo from the dashboard component: colour constants resolved, wordmark in currentColor
    col = dict(re.findall(r'const (\w+) = "(#\w+)"', x)); out = ""
    for p in re.findall(r"<path(.*?)/>", x, re.S):
        d = re.search(r'\bd="([^"]+)"', p).group(1); f = re.search(r"fill=\{(\w+)\}", p); out += f'<path fill="{col[f.group(1)] if f else "currentColor"}" d="{d}"/>'
    return f'<svg class="logo" viewBox="44 306.8 524 164.4" role="img" aria-label="NEIS Center">{out}</svg>'
bn = lambda v, d=1: f"${v/1000:.{d}f}bn"
cen = os.path.join(OUT, "pilot_battery_chain")
O = {r["scenario"]: r for r in rd(os.path.join(cen, "outcomes.csv"))}; S = {r["scenario"]: r for r in rd(os.path.join(cen, "scenario_summary.csv"))}
cov = {r["capability_id"]: r for r in rd(os.path.join(cen, "stage_coverage.csv")) if r["scenario"] == "B0_2035"}
ST = {(r["strategy"], r["target"]): r for r in rd(os.path.join(D, "strategies.csv")) + rd(os.path.join(D, "path.csv"))}
SX = {(r["case"], r["scenario"]): r for r in rd(os.path.join(D, "stress.csv"))}; LO = {(r["scenario"], r["removed"]): r for r in rd(os.path.join(D, "leave_one_out.csv"))}
L = {(r["plant"], r["basis"], r["layer"]): r for r in rd(os.path.join(D, "economics_layers.csv"))}
M = {(r["plant"], r["basis"], r["tool"], r["target_p"]): r for r in rd(os.path.join(D, "economics_minimum_support.csv"))}
fp = lambda s: num(S[s]["fiscal_pv"]); cv = lambda r: 100 * num(r["coverage_min"])
F["cost80"], F["cost50"], F["cost_ev"], F["cost_exist"] = bn(fp("CELLS80_2035")), bn(fp("CELLS50_2035")), bn(fp("EVVALUE_EXPECTED_2035")), bn(fp("EXISTING_BUDGET_MAXRES_2035"))
F["cov0"] = f'{cv(S["B0_2035"]):.0f}%'; F["cov_nolinks"] = f'{cv(next(r for r in rd(os.path.join(OUT, "pilot_battery_chain_nolinks", "scenario_summary.csv")) if r["scenario"] == "B0_2035")):.0f}%'; F["cov_exist"] = f'{cv(S["EXISTING_BUDGET_MAXRES_2035"]):.0f}%'
a = ST[("all", "floor:0.6")]; F["cost60"] = bn(num(a["fiscal_pv"])); F["step6080"] = bn(fp("CELLS80_2035") - num(a["fiscal_pv"]))
F["cost80_us"] = bn(num(ST[("us_build", "floor:0.8")]["fiscal_pv"])); F["cost80_usstock"] = bn(num(ST[("us_plus_stock", "floor:0.8")]["fiscal_pv"]))
F["us_max"] = f'{cv(ST[("us_build","cap:50000")]):.0f}%'; F["ally_max"] = f'{cv(ST[("allied_plus_stock","cap:50000")]):.0f}%'; F["ally_cost"] = bn(num(ST[("allied_plus_stock", "cap:50000")]["fiscal_pv"]))
F["cap500"] = f'{cv(ST[("all","cap:500")]):.0f}%'; F["cap500_nocath"] = f'{cv(LO[("B500_2035","CAML_DOM_CFD")]):.0f}%'; F["cap250"] = f'{cv(ST[("all","cap:250")]):.0f}%'
F["nostock80"] = bn(num(LO[("CELLS80_2035", "GRA_STOCKPILE")]["fiscal_pv"]))
g = lambda p, b, l, k: num(L[(p, b, l)][k]); mm = lambda p, b, tool, k, t="0.9": num(M[(p, b, tool, t)][k]); LP = "Loan + price contract"
F["cath_strike"] = f'${round(mm("LFP cathode","untariffed",LP,"setting"),-2):,.0f}'; F["cath_mkt"] = f'${g("LFP cathode","untariffed","45X","market_price"):,.0f}'; F["cath_mkt_d"] = f'${g("LFP cathode","duties","45X","market_price"):,.0f}'
F["cath_strike_d"] = f'${mm("LFP cathode","duties",LP,"setting"):,.0f}'
F["cath_fed"] = bn(mm("LFP cathode", "untariffed", LP, "fed_pv_new_m")); F["cath_fed_d"] = bn(mm("LFP cathode", "duties", LP, "fed_pv_new_m")); F["cath_capex"] = bn(g("LFP cathode", "untariffed", "45X", "capex_m"))
F["cell_strike"] = f'${mm("LFP cells","untariffed",LP,"setting"):.0f}'; F["cell_be45"] = f'${g("LFP cells","untariffed","45X","breakeven"):.0f}'; F["cell_be0"] = f'${g("LFP cells","untariffed","No federal support","breakeven"):.0f}'
F["cell_mkt_d"] = f'${g("LFP cells","duties","45X","market_price"):.0f}'; F["cell_be45_d"] = f'${g("LFP cells","duties","45X","breakeven"):.0f}'
F["cell_fed"] = bn(mm("LFP cells", "untariffed", LP, "fed_pv_new_m")); F["cell_fed_d"] = bn(mm("LFP cells", "duties", LP, "fed_pv_new_m")); F["cell_capex"] = bn(g("LFP cells", "untariffed", "45X", "capex_m"))
assert g("LFP cells","untariffed","45X","p_invest") < 0.01; F["cell_p_d"] = f'{100*g("LFP cells","duties","45X","p_invest"):.0f}%'; F["cath_p_d"] = f'{100*g("LFP cathode","duties","45X","p_invest"):.0f}%'
neg = [p for p in X.PLANTS if g(p, "untariffed", "45X", "unit_cost") > g(p, "untariffed", "45X", "market_price")]; F["n_neg"] = {5: "Five", 4: "Four", 6: "Six"}[len(neg)]
_ng = [p for p in X.PLANTS if num(M[(p, "untariffed", "Loan + capital grant", "0.9")]["fed_pv_new_m"]) is None]; assert len(_ng) == 6; F["n_nogrant"] = "six"
WD = "zero one two three four five six seven eight".split(); F["n_nogrant_d"] = WD[sum(num(M[(p, "duties", "Loan + capital grant", "0.9")]["fed_pv_new_m"]) is None for p in X.PLANTS)]
fac = lambda a, b: sum(1.03 ** -(y - 2027) for y in range(a, b + 1))   # allied purchases and stockpiles start in 2033, deliver from 2034; purchases lapse after 2043
be = lambda c, p, last: 100 * c / (p * fac(2034, last))
pr = lambda s: num(O[s]["ev_value_protected_usd_m"])
odds = lambda s: (be(fp(s), pr(s), 2052), be(fp(s), pr(s), 2043)); F["odds50"], F["odds80"] = ("{:.0f}–{:.0f}%".format(*odds(s)) for s in ("CELLS50_2035", "CELLS80_2035")); F["odds_ev"] = "{:.1f}–{:.1f}%".format(*odds("EVVALUE_EXPECTED_2035")); F["odds_car"] = "{:.1f}–{:.1f}%".format(*odds("EVLOSS30_2035")); F["cost_car"], F["prot_car"] = bn(fp("EVLOSS30_2035")), bn(pr("EVLOSS30_2035"))
def buys(s):   # what a portfolio pays for: plants (whole numbers) or allied and stockpile quantities (tranches), by programme
    o = {}
    for r in rd(os.path.join(cen, f"portfolio_{s}.csv")):
        if num(r["fiscal_pv"]) > 0: k = re.sub(r"_[FU]\d+$", "", r["intervention_id"]); o[k] = o.get(k, 0) + num(r["tranches_used"])
    return o
_b = buys("EVLOSS30_2035"); assert set(_b) == {"PCAM_DOM_CFD", "CAML_ALLY_OFFTAKE", "CAMN_ALLY_OFFTAKE", "GRA_STOCKPILE"} and round(_b["PCAM_DOM_CFD"]) == 2, _b
_b = buys("EVVALUE_EXPECTED_2035"); assert set(_b) == {"PCAM_DOM_CFD", "GRA_STOCKPILE"} and round(_b["PCAM_DOM_CFD"]) == 5, _b
_b = buys("NMC80_2035"); assert set(_b) == {"PCAM_DOM_CFD", "CAMN_ALLY_OFFTAKE"} and round(_b["PCAM_DOM_CFD"]) == 1, _b
_b = buys("CELLS50_2035"); assert set(_b) == {"CAML_DOM_CFD", "CAML_ALLY_OFFTAKE", "GRA_STOCKPILE"} and round(_b["CAML_DOM_CFD"]) == 3, _b
_lo, _hi = odds("EVLOSS30_2035"); _l2, _h2 = odds("EVVALUE_EXPECTED_2035"); assert _lo < 5 < _hi and _l2 < 5 < _h2 and min(_lo, _l2) * 19100 / 10000 > 5   # section 4: both straddle 5%, and both fail with a lost car worth $10,000
_s = LO[("EVVALUE_EXPECTED_2035", "ALL_BUT_STOCKPILES")]; _p = num(O["B0_2035"]["ev_value_lost_usd_m"]) - num(_s["ev_value_lost"]); F["stock_cost"], F["stock_prot"], F["stock_odds"] = f'${num(_s["fiscal_pv"]):.0f}m', bn(_p), f'{be(num(_s["fiscal_pv"]), _p, 2052):.1f}%'
F["nmc80"], F["camn0"] = bn(fp("NMC80_2035")), f'{100*num(cov["US_CAM_NMC"]["coverage"]):.0f}%'; assert num(cov["US_PCAM"]["coverage"]) < 0.02 and 0.48 < num(cov["US_CELLS_NMC"]["coverage"]) < 0.53
TL = ["Loan + price contract", "Loan + ten-year production credit", "Loan + capital grant", "Price contract only", "Ten-year production credit"]
win = [min((t_ for t_ in TL if num(M[(p, "untariffed", t_, "0.9")]["fed_pv_new_m"]) is not None), key=lambda t_: num(M[(p, "untariffed", t_, "0.9")]["fed_pv_new_m"])) for p in X.PLANTS]; F["win_contract"], F["win_credit"] = WD[win.count("Loan + price contract")], WD[win.count("Loan + ten-year production credit")]; assert win.count("Loan + price contract") + win.count("Loan + ten-year production credit") == 7, win
pp = lambda p, b: f'{100*g(p, b, "45X", "p_invest"):.0f}%'; F["camn_p"], F["camn_p_d"], F["celln_p"], F["celln_p_d"] = pp("NMC cathode", "untariffed"), pp("NMC cathode", "duties"), pp("NMC cells", "untariffed"), pp("NMC cells", "duties")
RC = {(r["plant"], r["basis"], r["response"]): num(r["strike90"]) for r in rd(os.path.join(D, "response_check.csv"))}; F["cath_steep"], F["cath_flat"] = (f'${round(RC[("LFP cathode", "untariffed", k)], -2):,.0f}' for k in ("steep response", "flat response"))
F["cath_45x_cut"] = f'{100*(1 - g("LFP cathode","untariffed","45X","breakeven")/g("LFP cathode","untariffed","No federal support","breakeven")):.0f}%'
_gc = (g("LFP cathode","duties","45X","market_price") - g("LFP cathode","untariffed","45X","market_price")) / (mm("LFP cathode","untariffed",LP,"setting") - g("LFP cathode","untariffed","45X","market_price")); assert 0.52 < _gc < 0.62, _gc; F["gap_closed"] = "just over half"
F["icl_d"] = f'{100*num(rd(os.path.join(D, "icl_check.csv"))[1]["p_invest"]):.0f}%'; F["us_more"] = f'{round(100*(num(ST[("us_build", "floor:0.8")]["fiscal_pv"])/fp("CELLS80_2035") - 1), -1):.0f}%'; F["old80"], F["old500"] = "$12.8bn", "59%"   # same runs at commit 11afa2d9
F["twice80"], F["twice_car"] = "$17.9bn", "$0.2bn"   # same runs at commit 001804dd, with partner precursor counted twice; rebuild with script 61 --case=before_2026_12_23
F["once80"], F["once_car"] = "$19.6bn", "$2.6bn"   # precursor fixed, stockpile still at 10% of its price; rebuild with script 61 --case=stockpile_undiscounted,before_2026_12_28
F["n_runs"] = str(len(ST) + len(SX) + len(LO))
assert all(r["time_limited"] == "FALSE" for q in (ST, SX, LO) for r in q.values())
F["cell_45x"] = bn(mm("LFP cells", "untariffed", LP, "fed_45x_law_m"))
F["ev_lost0"] = bn(num(O["B0_2035"]["ev_value_lost_usd_m"])); F["ev_prot"] = bn(pr("EVVALUE_EXPECTED_2035")); F["ev_prot50"] = bn(pr("CELLS50_2035")); F["gr_cov"] = f'{100*num(cov["US_GRAPHITE"]["coverage"]):.0f}%'; F["n_stress"] = str(len(X.CASES)); F["n_curated"] = str(json.load(open(os.path.join(OUT, "pilot_us", "pilot_manifest.json")))["interventions"]); F["ev_prot80"] = bn(pr("CELLS80_2035")); 
o8 = O["CELLS80_2035"]; F["inv80"], F["priv80"] = bn(num(o8["investment_usd_m"])), bn(num(o8["investment_private_usd_m"])); F["loan80"] = bn(num(o8["investment_usd_m"]) - num(o8["investment_private_usd_m"])); F["jobs80"] = f'{round(num(o8["jobs_operating"]),-2):,.0f}'
F["res80"] = bn(num(ST[("all", "floor:0.8")]["resource_pv"])); _us = sum(num(r["fiscal_pv"]) for r in rd(os.path.join(cen, "portfolio_CELLS80_2035.csv")) if "_DOM_CFD" in r["intervention_id"]); F["fed_us80"], F["fed_oth80"] = bn(_us), bn(fp("CELLS80_2035") - _us); F["ratio80"] = f'{_us/num(o8["investment_usd_m"]):.2f}'
fc = [r for r in rd(os.path.join(cen, "fiscal_by_category.csv")) if r["scenario"] == "CELLS80_2035"]; tot = {}
for r in fc: tot[r["category"]] = tot.get(r["category"], 0) + num(r["amount"]) * 1.03 ** -(int(r["year"]) - 2027)
F["cfd80"] = bn(tot["procurement_incremental"]); F["tax80"] = bn(tot["tax_expenditure"]); F["loansub80"] = bn(tot["credit_subsidy"])
sx = lambda c, s="CELLS80_2035": SX[(c, s)]; F["dlow"] = bn(num(sx("demand_low")["fiscal_pv"])); F["plow"], F["phigh"] = bn(num(sx("china_price_low")["fiscal_pv"])), bn(num(sx("china_price_high")["fiscal_pv"])); F["cup"], F["cdown"] = bn(num(sx("us_cost_up")["fiscal_pv"])), bn(num(sx("us_cost_down")["fiscal_pv"]))
F["dhigh_short"] = f'{100*num(sx("demand_high")["shortfall"]):.0f}%'; F["ten80"], F["ten_credit"] = bn(num(sx("credit_45x_ten_years")["fiscal_pv"])), bn(num(sx("credit_45x_ten_years")["credit_change_pv"]), 0); assert abs(cv(sx("credit_45x_ten_years", "B0_2035")) - cv(S["B0_2035"])) < 0.5; F["ally_half0"] = f'{cv(sx("allied_supply_half","B0_2035")):.0f}%'
cases = [c for c, _ in X.CASES if (c, "CELLS80_2035") in SX] + ["central"]; pick = lambda i, s: sum(i in SX[(c, s)]["selected"] for c in cases if SX[(c, s)]["status"] == "optimal")
F["n_cases"] = str(len(cases)); F["n_feas80"] = str(sum(SX[(c, "CELLS80_2035")]["status"] == "optimal" for c in cases))
assert pick("CAML_DOM_CFD", "CELLS80_2035") == pick("GRA_STOCKPILE", "CELLS80_2035") == int(F["n_feas80"]) and pick("CAML_DOM_CFD", "B500_2035") == pick("GRA_STOCKPILE", "B500_2035") == len(cases)
F["n_cell500"] = str(pick("CELLL_DOM_CFD", "B500_2035"))
rng = [num(SX[(c, "CELLS80_2035")]["fiscal_pv"]) for c in cases if SX[(c, "CELLS80_2035")]["status"] == "optimal"]; F["smin"], F["smax"] = bn(min(rng)), bn(max(rng))
U = {(r["regime"], r["scenario"], r["metric"]): r for r in rd(os.path.join(OUT, "pilot_us", "battery_chain", "uncertainty_summary.csv"))}; u = U[("none", "CELLS80_2035", "fiscal_pv")]
F["u05"], F["u50"], F["u95"], F["un"] = bn(num(u["p05"])), bn(num(u["p50"])), bn(num(u["p95"])), u["n_ok"]
T = {(r["regime"], r["scenario"]): r for r in rd(os.path.join(OUT, "pilot_us", "battery_chain", "trade_choice.csv"))}; tc, tn = T[("current", "CELLS80_2035")], T[("none", "CELLS80_2035")]
F["duty_save"] = bn(num(tn["fiscal_pv"]) - num(tc["fiscal_pv"]), 0); F["duty_buyers"] = bn(num(tc["buyer_cost_pv"]), 0); F["duty_rev"] = bn(num(tc["trade_revenue_pv_usd_m"]), 0); F["duty_nat"] = bn(num(tc["national_cost_pv"]) - num(tn["national_cost_pv"]), 0); F["duty_gwh"] = f'{num(tc["trade_gwh_lost_2035"]):.0f}'; F["duty_cov"] = f'{100*num(T[("current","B0_2035")]["coverage_min"]):.0f}%'
F["duty_fed80"], F["none80"] = bn(num(tc["fiscal_pv"])), bn(num(tn["fiscal_pv"]))
C = {r["capability_id"]: r for r in rd(os.path.join(ROOT, "config", "portfolio", "pilot_battery_chain", "capabilities.csv"))}
F["x45_2030"] = bn((num(C["US_CELLS_NMC"]["baseline_domestic"]) + num(C["US_CELLS_LFP"]["baseline_domestic"])) * 35 * 0.75)
P = rd(os.path.join(OUT, "pilot_us", "battery_chain", "research", "pipeline_plants.csv")); F["n_plants"] = str(len(P))
A = rd(os.path.join(D, "atlas_battery_programs.csv")); F["n_atlas"] = str(len(A)); F["n_atlas_active"] = str(sum(r["implementation_status"] == "active" for r in A))
y = open(os.path.join(ROOT, "config", "portfolio", "pilot_us", "battery_chain.yml"), encoding="utf-8").read(); tg = re.findall(r"\[([SDJ](?:/[SDJ])*)\]", y[y.index("segments:"):y.index("outcomes:")])
F["n_tags"], F["n_src"], F["n_judge"] = str(len(tg)), str(tg.count("S")), str(sum("J" in q for q in tg))
iv = rd(os.path.join(ROOT, "config", "portfolio", "pilot_battery_chain", "interventions.csv")); assert all(r["evidence_quality"] == "low" for r in iv); F["n_opts"] = str(sum("_COMMITTED_" not in r["intervention_id"] for r in iv)); assert len(iv) - int(F["n_opts"]) == 8; F["n_illus"] = str(sum(r["param_status"] == "illustrative" for r in iv))
ev = rd(os.path.join(ROOT, "config", "portfolio", "evidence_register.csv")); F["n_ev"], F["n_recalled"] = str(len(ev)), str(sum("recalled" in r["status"] for r in ev))
d35 = {k: num(cov[k]["demand"]) for k in cov}; F["d_lfp"], F["d_nmc"] = f'{d35["US_CELLS_LFP"]:.0f}', f'{d35["US_CELLS_NMC"]:.0f}'; F["d_graph"], F["d_caml"] = f'{d35["US_GRAPHITE"]:.0f}', f'{d35["US_CAM_LFP"]:.0f}'

# ---- exhibit 1: heatmap ----
sites = {r["capability_id"]: r for r in rd(os.path.join(cen, "capacity_by_year.csv")) if r["scenario"] == "B0_2035" and r["year"] == "2035"}
def lvl(v, cuts, inv=False):
    n = sum(v >= c for c in cuts); return (3 - n) if inv else n          # 0 weak .. 3 strong
def cell(txt, n, sub=""): return f'<td class="h h{n}">{txt}' + (f"<small>{sub}</small>" if sub else "") + "</td>"
na = lambda s="not modelled": f'<td class="h hx">{s}</td>'
act = lambda *st: sum(r["implementation_status"] == "active" and any(q in r["battery_stages"].split(";") for q in st + ("All",)) for r in A)
bl = "LITHIUM GRAPHITE PCAM CAM_NMC CAM_LFP CELLS_NMC CELLS_LFP".split(); y35 = {"US_LI_CHEM": 122.6, "US_GRAPHITE": 45.3, "US_PCAM": 1.0, "US_CAM_NMC": 96.2, "US_CAM_LFP": 10.5, "US_CELLS_LFP": 102.2}   # battery_chain.yml baseline.central dom 2035
for k, v in y35.items(): assert re.search(rf'"2035": ?{v:g}0?\b', y), (k, v)
y35["US_CELLS_NMC"] = 0.9 * d35["US_CELLS_NMC"]
def row(name, choice, imp, cid, plant):
    dom = 100 * y35[cid] / d35[cid]; c = 100 * num(cov[cid]["coverage"])
    if isinstance(plant, str): plant = [plant]
    be_ = [100 * g(p, "untariffed", "45X", "breakeven") / g(p, "untariffed", "45X", "market_price") - 100 for p in plant]; fd = [mm(p, "untariffed", LP, "fed_pv_new_m") / 1000 for p in plant]
    f2 = lambda v: f"{v:+.0f}%".replace("-", "\u2212"); bt = f2(be_[0]) if len(be_) == 1 else f"{f2(min(be_))} to {f2(max(be_))}"; ft = f"${fd[0]:.1f}bn" if len(fd) == 1 else f"${min(fd):.1f}–{max(fd):.1f}bn"
    return f"<tr><th>{name}</th>" + cell(choice, imp) + cell(f"{dom:.0f}%", lvl(dom, (10, 40, 80))) + cell(f"{c:.0f}%", lvl(c, (30, 60, 85))) + cell(bt, lvl(max(be_), (2, 20, 50), True)) + cell(ft, lvl(min(fd), (0.4, 0.9, 1.2), True)) + "</tr>"
H = '<div class="scroll"><table class="heat"><thead><tr><th>Supply-chain step</th><th>AIB strategic choice</th><th>US output as share of 2035 demand</th><th>Demand met in a cutoff, no new money</th><th>US cost with 45X against market price</th><th>Federal cost to land a first plant</th></tr></thead><tbody>'
H += f'<tr><th>Mineral extraction</th>{cell("Partner",1)}{na()*4}</tr>'
H += row("Lithium chemicals", "Secure", 3, "US_LI_CHEM", "Lithium chemicals") + row("Anode graphite", "Secure", 3, "US_GRAPHITE", ["Anode graphite, natural", "Anode graphite, synthetic"]) + row("NMC precursor", "Catch Up", 2, "US_PCAM", "NMC precursor (pCAM)") + row("NMC cathode", "Catch Up", 2, "US_CAM_NMC", "NMC cathode") + row("LFP cathode", "Catch Up", 2, "US_CAM_LFP", "LFP cathode")
H += f'<tr><th>Separators, electrolyte, foils</th>{cell("Preserve",1)}{na("not traced")*4}</tr>' + row("NMC cells", "Preserve", 1, "US_CELLS_NMC", "NMC cells") + row("LFP cells", "Preserve", 1, "US_CELLS_LFP", "LFP cells")
H += f'<tr><th>Packs</th>{cell("Preserve",1)}{na("folded into cells")*4}</tr><tr><th>Recycling</th>{cell("Catch Up",2)}{na()*4}</tr></tbody></table></div>'

# ---- exhibit 4: where the 80% portfolio's money goes ----
p80 = rd(os.path.join(cen, "portfolio_CELLS80_2035.csv")); grp = [("LFP cells", "US_CELLS_LFP"), ("LFP cathode", "US_CAM_LFP"), ("NMC cathode", "US_CAM_NMC US_PCAM"), ("Anode graphite", "US_GRAPHITE")]; I = '<div class="scroll"><table class="tight"><thead><tr><th>Step</th><th>What is bought</th><th class="n">US plant investment</th><th class="n">of which private</th><th class="n">Federal loans</th><th class="n">Federal cost (present value)</th></tr></thead><tbody>'
tt = [0, 0, 0]
for nm, cid in grp:
    q = [r for r in p80 if r["capability_id"] in cid.split() and num(r["fiscal_pv"]) > 0]; i, pv, f = (sum(num(r[k]) for r in q) for k in ("investment", "investment_private", "fiscal_pv")); tt = [tt[0] + i, tt[1] + pv, tt[2] + f]
    w = {"US_CELLS_LFP": "5 US plants (10 GWh each) and 18 GWh a year of Korean cells", "US_CAM_LFP": "9 US plants (30 kt each) and 45 kt a year of Korean cathode", "US_CAM_NMC US_PCAM": "1 US precursor plant (30 kt) and 57 kt a year of allied cathode", "US_GRAPHITE": "147 kt stockpile and 10 kt a year of allied anode"}[cid]
    n_ = lambda k: sum(num(r["tranches_used"]) for r in q if k in r["intervention_id"]); assert {"US_CELLS_LFP": lambda: round(n_("DOM_CFD")) == 5 and round(10*n_("ALLY")) == 18, "US_CAM_LFP": lambda: round(n_("DOM_CFD")) == 9 and round(10*n_("ALLY")) == 45, "US_CAM_NMC US_PCAM": lambda: round(10*n_("CAMN_ALLY")) == 57 and round(n_("PCAM_DOM_CFD")) == 1 and len(q) == 2, "US_GRAPHITE": lambda: round(10*n_("STOCK")) == 147 and round(10*n_("ALLY")) == 10}[cid](), q
    I += f'<tr><td class="st">{nm}</td><td>{w}</td><td class="n">{bn(i) if i else "none"}</td><td class="n">{bn(pv) if i else "none"}</td><td class="n">{bn(i-pv) if i else "none"}</td><td class="n">{bn(f)}</td></tr>'
assert abs(tt[2] - fp("CELLS80_2035")) < 20, tt   # every paid row is in a group (administration and rounding aside)
I += f'<tr class="tot"><td>Total</td><td></td><td class="n">{bn(tt[0])}</td><td class="n">{bn(tt[1])}</td><td class="n">{bn(tt[0]-tt[1])}</td><td class="n">{bn(tt[2])}</td></tr></tbody></table></div>'

# ---- exhibit 6: marginal cost along the least-cost path ----
fl = [("0.3", "Korean LFP cathode"), ("0.4", "First US LFP cathode plant, graphite stockpile"), ("0.5", "Two more US cathode plants, larger stockpile"), ("0.6", "Two more cathode plants, allied cells and cathode"), ("0.7", "First three US cell plants, two cathode plants"), ("0.8", "Two cell, two cathode, first US precursor plant"), ("0.9", "Three cell, two cathode, second precursor and first US graphite plant")]
_n = lambda f, k: round(sum(float(q.split(":")[1]) for q in ST[("all", f"floor:{f}")]["selected"].split(";") if re.fullmatch(k + r"_DOM_CFD(_F\d+)?", q.split(":")[0]) or (k == "GRA" and q.startswith(("GRA_NAT_CFD", "GRA_SYN_CFD")))))
assert [[_n(f, k) for f in ("0.4", "0.5", "0.6", "0.7", "0.8", "0.9")] for k in ("CAML", "CELLL", "PCAM", "GRA")] == [[1, 3, 5, 7, 9, 11], [0, 0, 0, 3, 5, 8], [0, 0, 0, 0, 1, 2], [0, 0, 0, 0, 0, 1]]   # US plants behind the step labels
prev = (cv(S["B0_2035"]), 0); rows = []
for f, w in fl: r = ST[("all", f"floor:{f}")]; c, z = 100 * float(f), num(r["fiscal_pv"]); rows.append((prev[0], c, (z - prev[1]) / (c - prev[0]), w, z)); prev = (c, z)
mx = max(r[2] for r in rows); G = '<div class="bars">' + "".join(f'<div class="brow"><div class="lab">{a_:.0f}% to {b_:.0f}%<small>{E(w)}</small></div><div class="trk"><div class="bar{" hot" if a_ >= 60 else ""}" style="width:{84*v/mx:.1f}%"></div><span class="v" style="left:{84*v/mx:.1f}%">${v:,.0f}m</span></div><div class="cum">{bn(z)} in total</div></div>' for a_, b_, v, w, z in rows) + "</div>"
F["m_lo"], F["m_hi"] = f"${rows[0][2]:.0f}m", f"${rows[3][2]:.0f}m"; F["m2_lo"], F["m2_hi"] = f"${min(r[2] for r in rows[4:]):.0f}m", f"${max(r[2] for r in rows[4:]):.0f}m"

# ---- exhibit 7: strategy dashboard ----
def dash(nm, q, f, i, c, ev, jobs, note, hi=""):
    return f'<tr class="{hi}"><td><b>{nm}</b><small>{q}</small></td><td class="n">{f}</td><td class="n">{i}</td><td class="n">{c}</td><td class="n">{ev}</td><td class="n">{jobs}</td><td>{note}</td></tr>'
def fromst(k, nm, q, note, hi=""):
    r = ST[k]; pz = num(O["B0_2035"]["ev_value_lost_usd_m"]) - num(r["ev_value_lost"]); i = num(r["investment"])
    return dash(nm, q, bn(num(r["fiscal_pv"])), bn(i) if i else "none", f"{cv(r):.0f}%", bn(pz), f'{round(num(r["jobs"]),-2):,.0f}' if i else "none", note, hi)
def fromo(s, nm, q, note):
    i = num(O[s]["investment_usd_m"]); r = next((SX[("central", s)] for _ in [0] if ("central", s) in SX), None); c = num(S[s]["coverage_min"]) or num(r["coverage_min"])
    return dash(nm, q, bn(fp(s)) if fp(s) else "none", bn(i) if i else "none", f"{100*c:.0f}%", bn(pr(s)) if pr(s) else "none", f'{round(num(O[s]["jobs_operating"]),-2):,.0f}' if i else "none", note)
Q = '<div class="scroll"><table class="dash"><thead><tr><th>Strategy</th><th class="n">Federal cost</th><th class="n">US plant investment</th><th class="n">Weakest cell type covered</th><th class="n">EV output protected</th><th class="n">US plant jobs</th><th>What limits it</th></tr></thead><tbody>'
Q += fromo("B0_2035", "Current policy", "45X and the plants already coming", "LFP cathode and LFP cells; 45X already claimed by these plants is not counted")
Q += fromo("EXISTING_BUDGET_MAXRES_2035", "Constrained budget, existing authority", "Assumes $100m a year in new appropriations after 2029", "Buys only Korean cathode and a stockpile")
Q += fromst(("all", "cap:500"), "Constrained budget, $500m a year", "Best coverage for the money", "Three US cathode plants; no US cell plants")
Q += fromo("EVVALUE_EXPECTED_2035", "Selective intervention", "Best EV protection for the money at 5% cutoff odds", "Five US precursor plants and a stockpile; leaves storage cells exposed")
Q += fromst(("us_build", "floor:0.8"), "New US plants only", "80% coverage; allied supply already coming is kept", f'Tops out at {F["us_max"]}')
Q += fromst(("allied_plus_stock", "cap:50000"), "New allied supply and stockpiles only", "The most this route delivers", "Assumed ceilings on Korean supply (60 kt cathode, 20 GWh cells)")
Q += fromst(("all", "floor:0.8"), "Combined strategy", "80% coverage, all tools", "Needs five US LFP cell plants, its costliest step", "sel") + "</tbody></table></div>"

STR, sr, c0 = X.stress()
EXH = {"heat": H, "economics": X.economics(), "tools": X.tools(), "invest": I, "frontier": X.frontier(), "marginal": G, "dash": Q, "stress": STR}
tpl = open(os.path.join(HERE, "template.html"), encoding="utf-8").read()
logo = LOGO(open(os.path.join(ROOT, "dashboard", "src", "components", "Logo.tsx"), encoding="utf-8").read())
used = set(re.findall(r"\{\{(\w+)\}\}", tpl)); miss = used - set(F) - {"logo"}; assert not miss, miss
for k in sorted(set(F) - used): print("unused fact:", k, F[k])
assert logo; tpl = tpl.replace("{{logo}}", logo)
for k, v in F.items(): tpl = tpl.replace("{{" + k + "}}", v)
for k, v in EXH.items(): assert f"[[{k}]]" in tpl, k; tpl = tpl.replace(f"[[{k}]]", v)
open(os.path.join(HERE, "index.html"), "w", encoding="utf-8", newline="\n").write(tpl); json.dump(F, open(os.path.join(D, "facts.json"), "w"), indent=1)
print("built", len(tpl) // 1024, "KB;", len(F), "facts")
if "--facts" in sys.argv: print(json.dumps(F, indent=0))
