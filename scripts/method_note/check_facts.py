"""How NEIS thinks (US batteries), step 2: does every number in the prose match its source?

Each check rebuilds a phrase from a source file and looks for it, word for word, in index.html.
Usage: python check_facts.py   (exit code 1 if anything is missing)
"""
import html, json, re, sys
import build as B

page = (B.NOTE / "index.html").read_text(encoding="utf-8")
text = re.sub(r"<(style|script)[^>]*>.*?</\1>", " ", page, flags=re.S)
text = html.unescape(re.sub(r"\s+", " ", re.sub(r"</?(b|small|i|code)[^>]*>", "", text)))
text = re.sub(r"\s+", " ", re.sub(r"<[^>]+>", " | ", text))
bad, n = [], 0


def say(source, *phrases):
    global n
    for p in phrases:
        n += 1
        if p not in text:
            bad.append((source, p))


def doc(path, *snippets):
    """Claims whose source is a document: the snippet must still be in it."""
    global n
    t = re.sub(r"\s+", " ", (B.ROOT / path).read_text(encoding="utf-8").replace("*", ""))
    for s in snippets:
        n += 1
        if s not in t:
            bad.append((path, "SOURCE LACKS: " + s))


r0 = lambda v: f"{float(v):.0f}"
pct = lambda v: f"{float(v) * 100:.0f}%"
bn = lambda v: f"${float(v) / 1000:.1f}bn"
c, attr, ips = B.cells(), B.attributes(), B.ips()
ex, rf, co, asm, dep, rec = (c[s] for s in B.STAGES)
LY = lambda x: next(t["value"] for t in x["trace"] if t["test"] == "large_yard_case")

# --- Explorer: choices, security test, need, value, position
say("posture", f"Recycling scores {r0(rec['need']*100)}, mining {r0(ex['need']*100)}, cells {r0(asm['need']*100)}, refining {r0(rf['need']*100)} and pack parts {r0(co['need']*100)}.")
say("posture", f"China makes {pct(rf['coercive_top_share'])} of the battery-grade kind", f"Only {pct(rf['coercive_import_share'])} of US refining-step imports", f"China holds {pct(asm['coercive_top_share'])} of world supply and hostile suppliers provide {pct(asm['coercive_import_share'])} of US imports",
    f"About {pct(ex['home_share'])} of world supply", f"About {rf['home_share']*100:.1f}% of world supply", f"{pct(co['home_share'])} of world supply on our", f"About {pct(asm['home_share'])} of world supply", "3.2 GW in 2020, 56.6 GW in 2025",
    f"about {asm['home_share']*100:.1f}% of the world's cells but only {rf['home_share']*100:.1f}% of the refined", f"The US scores {r0(asm['cp']*100)} on Competitive Position", f"{pct(asm['china_share'])} of imports from China",
    f"{r0(ex['need']*100)}), but its value score stops at {r0(ex['prize']['value']*100)}", f"Cells score highest at {r0(asm['prize']['value']*100)}.", f"mining would score {r0(B.value_parts(ex, attr['Extraction'])[4]*100)} and pass. We hold it at {r0(ex['prize']['value']*100)}")
say("posture test table", f"{pct(ex['coercive_top_share'])} | | {pct(ex['coercive_import_share'])}", f"{pct(co['coercive_top_share'])} | | {pct(co['coercive_import_share'])}", f"Not measured | | {pct(rec['coercive_import_share'])}")
assert dep["deployment_trend"].startswith("3.2 -> 56.6 GW (2020-2025)") and "+176% 2024-35" in ex["prize"]["note"]
say("posture prize note", "set to grow 176% by 2035")

# --- Electric vehicles: the other use of the same cells (scored under their own technology in the Explorer)
E = {x["stage"]: x for x in json.loads(next(B.POSTURE.glob("posture-detail-USA.*.json")).read_text(encoding="utf-8"))["cells"] if x["tech"] == "Electric Vehicles"}
evu = E["Deployment"]
assert (evu["variant"], dep["variant"], E["Assembly"]["variant"]) == ("deploy_medium", "deploy_medium", "compete_preserve") and len(E) == 6
assert evu["deployment_trend"] == "mean 1500000 EV car sales a year (2023-2025)" and "10.0% (2025) -> 8.0% (2035, Current Policies)" in evu["dn_demand"]["note"]
say("posture electric vehicles", "About 1.5 million electric cars sold a year, 2023 to 2025", "slipping from 10% in 2025 to 8%", "Building electric cars comes out as Preserve", "is a medium deployment priority, the same as grid storage")
yml = (B.ROOT / "config/portfolio/pilot_us/battery_chain.yml").read_text(encoding="utf-8")
gwh = {k: dict(re.findall(r"(\w+): (\d+)", re.search(rf'^  {k}:\s+\{{gwh:.*?"2035": \{{(.*?)\}}', yml, re.M)[1])) for k in ("ev", "storage")}
say("battery_chain.yml demand", f"need about {gwh['ev']['central']} GWh of cells in 2035, against {gwh['storage']['central']} GWh for grid storage", f"In PAM's low case vehicles need only {gwh['ev']['low']} GWh")
assert int(gwh["ev"]["low"]) < int(gwh["storage"]["low"]) and "16.0M x 20% BEV" in yml
say("battery_chain.yml sales", "fully electric cars reaching 20% of US sales in 2035")
doc("docs/portfolio/BATTERY_CHAIN.md", "EVs account for 3.7 of the 5.5 Mt, because an EV GWh avoids more", "US EV cells are mostly NMC from Korean- and Japanese-owned US plants", "23 GWh: EV 5.8, storage 17.6")
say("BATTERY_CHAIN.md", "Vehicles account for 3.7 million of those tonnes")
assert [x["variant"] for x in (ex, rf, co, asm, dep, rec)] == list(B.CHOICE) [:3] + ["compete_preserve"] + list(B.CHOICE)[3:]
assert LY(asm) == 2 and LY(ex) == 4
say("posture large yard", "Battery cells show two", "It shows four of the five commodity signs")
assert [x["substitutability"] for x in (rf, asm, ex, co, rec)] == ["hard", "moderate", "moderate", "moderate", "easy"]
assert [attr[s]["qualification_time"] for s in ("Refining", "Assembly", "Extraction", "Components", "Recovery")] == ["y1to3"] + ["m3to12"] * 4 and rf["reconstitution_time"] == "y1to3"
partners = json.dumps([rf, ex])
print("partners named in bundle:", {k: k in partners for k in ("KOR", "FIN", "JPN", "AUS", "CAN")})

# --- Policy strength
g = lambda s, k: pct(next(v for b, v in ips[s]["barriers"].items() if b.startswith(k)))
say("ips 0.10.0", f"Twelve policies push on this step. Its intensity is {r0(ips['Refining']['intensity'])} and its strength is {r0(ips['Refining']['strength'])}.", f"Strength is {r0(ips['Assembly']['strength'])}, the best in the chain", f"Strength is {r0(ips['Recovery']['strength'])}.",
    f"Strength is {r0(ips['Deployment']['strength'])}.", f"customers, is only {g('Assembly', 'Demand')} covered", f"cells score 81, not {r0(ips['Assembly']['strength'])}",
    f"US battery refining has {ips['Refining']['n']} policies on our list.", f"high mark against cheap imports, {g('Refining', 'Below-cost')}. That comes from a 25% duty")
assert ips["Refining"]["n"] == 12 and ips["Refining"]["gate"] == 0 and ips["Recovery"]["gate"] == 0 and max(ips, key=lambda s: ips[s]["strength"]) == "Assembly"
top = {r["barrier"]: r for r in B.rows(B.NOTE / "ips_0.10.0_batteries.csv") if r["stage"] == "Refining"}
rec = (B.ROOT / "data/reference/industrial_policy/us_pilot/records.yml").read_text(encoding="utf-8").split("US-301-CHINA-BATT-MATERIALS")[1].split("policy_id:")[0]
assert "materiality_price_wedge: {value: 0.25" in rec and "until that exclusion was allowed to lapse on 14 June 2024" in rec
assert top["Below-cost import competition / overcapacity"]["best_policy"] == "US-301-CHINA-BATT-MATERIALS" and top["High capital cost / cost of capital"]["n_policies_on_barrier"] == "8"

# --- Plants, patents, costs
base = {r["pam_capability"]: r for r in B.rows(B.ROOT / "outputs/neis_integration/usa_batteries/links/us_base.csv")}
ch = {}
for r in B.rows(B.ASSESS / "chain_assessment.csv"):
    ch.setdefault(r["pam_capability"], r)
nm, lf, cam, lfp, li, gr = (ch[k] for k in ("US_CELLS_NMC", "US_CELLS_LFP", "US_CAM_NMC", "US_CAM_LFP", "US_LI_CHEM", "US_GRAPHITE"))
b = base["US_CELLS_NMC"]
say("us_base", f"Of the {b['capacity_running']} GWh a year of nickel-cell capacity running here, {b['running_korean_japanese']} GWh", f"US inventors hold {pct(lfp['us_patent_share'])} of recent US patents on LFP cathode",
    f"US plants running | | {b['plants_running']} | | {base['US_CELLS_LFP']['plants_running']}", "Four US LFP cathode plants are announced", "The US runs two nickel-cathode plants")
assert base["US_CAM_LFP"]["plants_announced"] == "4" and base["US_CAM_LFP"]["plants_running"] == base["US_CAM_LFP"]["plants_building"] == "0" and base["US_CAM_NMC"]["plants_running"] == "2"
say("chain", f"{pct(nm['gap_share'])} above | | {pct(lf['gap_share'])} above", f"{pct(nm['chance_running_cost_covered'])} | | {pct(lf['chance_running_cost_covered'])}", f"nearly fills US demand | | {lf['room_new_us_plants']}",
    f"about ${float(lfp['market']):,.0f} a tonne", f"about ${float(lfp['running_cost']):,.0f} a tonne just to run", f"about ${r0(nm['running_cost'])} per kWh to run and sells at ${nm['market']}", f"{pct(li['covered_no_policy'])} of need is met in a cutoff already")
assert nm["room_new_us_plants"] == "0"

M = {}
for r in B.rows(B.ASSESS / "matching.csv"):
    M.setdefault((r["pam_capability"], r["tool"]), r)
rec_cost = lambda k, t: "$" + r0(M[k, t]["federal_cost_recorded_terms_m"] or M[k, t]["federal_cost_new_m"]) + "m"
table = [("Nickel cells", "US_CELLS_NMC"), ("Lithium chemicals", "US_LI_CHEM"), ("Nickel cathode", "US_CAM_NMC"), ("LFP cathode", "US_CAM_LFP"), ("LFP cells", "US_CELLS_LFP"), ("Natural graphite", "US_GRAPHITE")]
for name, k in table:
    say("matching", f"{name} | | {pct(ch[k]['gap_share'])} |")
    assert rec_cost(k, "loan_and_price") + " |" in text.split(f"{name} | | {pct(ch[k]['gap_share'])}")[1][:260], (name, rec_cost(k, "loan_and_price"))
    say("matching", f"({pct(ch[k]['chance_running_cost_covered'])})")
    for t in ("credit_45x", "tariff", "loan_only"):
        assert M[k, t]["reaches_even_odds"] == "FALSE", (k, t)
    assert (M[k, "grant"]["reaches_even_odds"] == "FALSE") == (k in ("US_CAM_LFP", "US_CELLS_LFP", "US_GRAPHITE")), k
say("matching", f"At about ${round(float(M['US_CAM_LFP', 'price_contract']['setting_recorded_terms']), -2):,.0f} a tonne for ten years", f"about {rec_cost('US_CAM_LFP', 'price_contract')}.", f"a grant works, at {rec_cost('US_CELLS_NMC', 'grant')}", f"works for {rec_cost('US_CELLS_NMC', 'loan_and_price')}")
assert rec_cost("US_CAM_NMC", "grant") == "$205m"

# --- Portfolios
F = json.loads((B.ASSESS / "facts.json").read_text(encoding="utf-8"))
O = F["objectives"]["central"]
odds = lambda o, d: f"{o['odds_fiscal_low']*100:.{d}f}% to {o['odds_fiscal_high']*100:.{d}f}%"
say("facts.json", f"{bn(O['car_output']['fiscal_pv'])} | | {odds(O['car_output'], 1)}", f"{bn(O['half_cover']['fiscal_pv'])} | | {odds(O['half_cover'], 0)}", f"{bn(O['high_cover']['fiscal_pv'])} | | {odds(O['high_cover'], 0)}",
    f"the answer is {pct(O['no_new_money']['security_cells_kept'])}", f"about {r0(O['high_cover']['capability_keep_running'])} of the {O['high_cover']['capability_us_plants']:.1f} plants expected",
    f"costs {bn(O['half_cover']['fiscal_pv'])} using every tool, and {bn(O['half_cover_us']['fiscal_pv'])} if we refuse", "works with a 5% chance a year", f"supplied through a cutoff costs about {bn(O['half_cover']['fiscal_pv'])}. Keeping 80% costs about {bn(O['high_cover']['fiscal_pv'])}, and that is a best case")
h = next(r for r in B.rows(B.ASSESS / "home_vs_allied.csv") if r["case"] == "central" and r["coverage"] == "0.5")
say("home_vs_allied", f"The extra {bn(h['extra_fiscal'])} buys the same security and about {float(h['extra_plants']):.1f} more US plants, or roughly ${round(float(h['cost_per_extra_plant']), -1):.0f}m a plant")
law = {(r["reading"], r["portfolio"]): r["cells_kept"] for r in B.rows(B.ASSESS / "law_readings.csv")}
say("law_readings", f"come to {pct(law['stockpile_only', 'existing_law_funded'])} if the law only reaches a stockpile, {pct(law['us_materials', 'existing_law_funded'])} if it also reaches US material plants, and {pct(law['all_listed', 'existing_law_funded'])} if it reaches")
gl = next(r for r in B.rows(B.ASSESS / "objectives.csv") if r["case"] == "graphite_low" and r["portfolio"] == "half_cover")
say("objectives graphite_low", f"only to between {float(gl['odds_fiscal_low'])*100:.0f}% and {float(gl['odds_fiscal_high'])*100:.0f}%")
assert float(gl["odds_fiscal_low"]) > 0.05  # still above PAM's working odds
ev = next(r for r in B.rows(B.ASSESS / "objectives.csv") if r["case"] == "evidence_learning" and r["portfolio"] == "high_cover")
assert float(ev["capability_keep_running"]) == 0
offers = [r for r in B.rows(B.ASSESS.parent / "portfolios" / "projects.csv") if r["case"] == "central" and r["follows_unaided"] != "TRUE"]  # supported plants only
cnt = lambda p, k="US_": round(sum(float(r["us_offers"] or 0) for r in offers if r["portfolio"] == p and r["pam_capability"].startswith(k)))
assert (cnt("high_cover"), cnt("high_cover", "US_CAM_LFP"), cnt("half_cover"), cnt("half_cover", "US_CAM_LFP"), cnt("car_output"), cnt("car_output", "US_PCAM")) == (22, 14, 8, 8, 5, 5)
say("projects", "22 US plants, 14 of them for LFP cathode", "Eight US LFP cathode plants", "Five US precursor plants", "It needs 14 US plants making LFP cathode")
ann = [r for r in B.rows(B.CHAIN / "research" / "pipeline_plants.csv") if r["stage"] == "cam" and r["chem_group"] == "lfp" and r["status"] != "cancelled" and r["chinese_link"] != "owned"]
assert {r["status"] for r in ann} == {"announced"} and 4.5 < 14 * 30 / sum(float(r["nameplate"]) for r in ann) < 5.5 and re.search(r"cathode_lfp_us:\n[^\n]*\n    capacity: 30000", yml)
scr = {r["case"]: r for r in B.rows(B.CHAIN / "input_screen" / "fixed_portfolio.csv") if r["portfolio"] == "80%" and r["inputs"] == "ALL"}
say("input screen", f"the 80% plan covered about {pct(scr['central']['lowest_coverage'])}. The range is wide, from {pct(scr['adverse']['lowest_coverage'])} to {pct(scr['favourable']['lowest_coverage'])}")
ally = {r["pam_capability"]: r for r in B.rows(B.ASSESS / "baseline_vs_induced.csv") if (r["case"], r["portfolio"]) == ("central", "buy_and_store")}["US_CAM_LFP"]
assert 0.33 < float(ally["supply_added"]) / float(ally["allied_contracted"]) < 0.38  # "about a third"
for k in ("cam_lfp_iron", "crisis_survival_partner"):
    assert k in yml, k
doc("docs/portfolio/ALLIED_SUPPLY_CORRECTED.md", "Chinese iron precursor at Korean LFP cathode makers (`cam_lfp_iron`) | 0.60", "Delivery rate (`crisis_survival_partner`) | 0.90", "| Cells 50% by 2035 | 3.3 | 6.7 |")
lad, path = B.ladder(), {r["target"]: r for r in B.rows(B.ROOT / "docs/portfolio/pam_battery_memo/data/path.csv") if r["strategy"] == "all"}
assert list(lad)[1:8] == [30, 40, 50, 60, 70, 80, 90] and all(1.5 < lad[k] - lad[k - 10] < 3.5 for k in (40, 50, 60)) and all(5.5 < lad[k] - lad[k - 10] < 8.5 for k in (70, 80, 90))
assert float(path["floor:0.6"]["us_cells_added_gwh"]) < 0.5 < float(path["floor:0.7"]["us_cells_added_gwh"])  # new cell plants only after 60%

# --- Duties, climate, politics, uncertainty
R = B.regimes(); cur, non, new = R["current"], R["none"], R["excess_capacity"]
f = lambda r, k: float(r[k])
none0, cur0, new0 = (pct(next(r for r in B.rows(B.CHAIN / "trade_choice.csv") if r["regime"] == k and r["scenario"] == "B0_2035")["coverage_min"]) for k in ("none", "current", "excess_capacity"))
assert 3.9 < f(cur, "buyer_cost_pv") / (f(non, "fiscal_pv") - f(cur, "fiscal_pv")) < 4.1
save, buy = f(non, "fiscal_pv") - f(cur, "fiscal_pv"), f(cur, "buyer_cost_pv")
say("trade_choice", f"cut the federal bill for this goal by {bn(save)}. Buyers pay {bn(buy)} more.", f"about ${buy/save:.0f} from buyers", f"about ${f(cur, 'trade_revenue_pv_usd_m')/1000:.0f}bn after", f"${(f(cur, 'national_cost_pv')-f(non, 'national_cost_pv'))/1000:.1f}bn higher than with no tariffs",
    f"about ${r0(cur['trade_cell_price_rise_nmc_usd_kwh'])} per kWh to nickel cells and ${r0(cur['trade_cell_price_rise_lfp_usd_kwh'])} to LFP", f"about {r0(cur['trade_gwh_lost_2035'])} GWh of deployment", f"about {f(cur, 'emissions_mt_2035'):.1f} million tonnes", f"buyers' bill to ${r0(f(new, 'buyer_cost_pv')/1000)}bn",
    f"({bn(R['cells_only']['national_cost_pv'])} against {bn(non['national_cost_pv'])})", f"({bn(R['materials_only']['national_cost_pv'])})", f"cost for 80% is {bn(non['fiscal_pv'])}. The {bn(O['high_cover']['fiscal_pv'])} used elsewhere", f"cost US buyers about ${r0(buy/1000)}bn", f"from {none0} to {cur0}", f"gets to {new0}", f"is {none0} in one place and {pct(O['no_new_money']['security_cells_kept'])} in the other")
main = next(r for r in B.rows(B.ROOT / "outputs/portfolio/pilot_battery_chain/outcomes.csv") if r["scenario"] == "CELLS80_2035")
say("outcomes", f"protects about {r0(main['transition_potential_mt'])} million tonnes")
say("outcomes", f"worth about {f(main, 'transition_potential_mt') * 0.05:.1f} million tonnes a year")
U = {(r["scenario"], r["metric"]): r for r in B.rows(B.CHAIN / "uncertainty_summary.csv") if r["regime"] == "none"}
u5, u8 = U["CELLS50_2035", "fiscal_pv"], U["CELLS80_2035", "fiscal_pv"]
say("uncertainty", f"costs from {bn(u5['p05'])} to {bn(u5['p95'])} in nine out of ten. In {u8['n_infeasible']} of them")
br = next(r for r in B.rows(B.CHAIN / "political/breadth_pilot_battery_chain.csv") if r["scenario"] == "CELLS80_2035" and r["rule"] == "cluster")
say("political", f"US plants in {br['n_states']} states, with {pct(br['investment_share_r_districts'])} of the investment in districts held by Republicans")
pay = sorted(((f(r, "buyer_cost"), r["state"]) for r in B.rows(B.CHAIN / "political/who_pays.csv") if r["regime"] == "current"), reverse=True)
assert {s for _, s in pay[:3]} == {"CA", "TX", "AZ"}
doc("docs/portfolio/POLITICAL_PROFILE.md", "61% of the current-duty cost falls in states with two Democratic senators", "Texas, California and Arizona hold 72% of storage capacity")
doc("docs/portfolio/BATTERY_CHAIN.md", "duties raise the lowest cell coverage from 10% to 12% (current) or 14% (excess-capacity)", "17.6 GWh is storage")
doc("docs/portfolio/PRICE_DEPLOYMENT_DESIGN.md", "is under challenge at the Court of International Trade")
T = {r["stage"]: r for r in B.rows(B.ROOT / "charts/yards_fences/figures/data/fig07a_tariff_alignment.csv") if r["tech"] == "Batteries"}
say("tariff alignment", f"an average of {r0(T['Refining']['tri_trusted'])}% on refined battery materials, against {r0(T['Refining']['tri_coercive'])}% for hostile suppliers. On cells they paid {r0(T['Assembly']['tri_trusted'])}%.")

# --- Research and capability claims
doc("docs/evidence_base/DESIGN_GUIDANCE.md", "raised prices 11-12%", "about $817,000 per job", "produced about 10% less", "no estimated positive complementarity", "None of the 5 defaults had long-term offtake; no project with offtake defaulted", "leases rose 40-45 pp")
say("evidence", "raised prices 11% to 12%, at a cost of around $817,000", "about 10% less power", "none with a long-term buyer defaulted, and all five that failed lacked one", "review of 241 studies")
doc("docs/evidence_base/IMPLEMENTATION_REPORT.md", "241 studies")
doc("outputs/capability_space/diagnostics/J_anchor_role/README.md", "3-5 index points below matched counties at one to five years")
doc("outputs/capability_space/diagnostics/I_preservation_matrix/preservation_matrix_long.csv", "7.5")
say("capability", "runs 3 to 5 points below", "falls about 7.5% each time")
doc("docs/strategic_position.md", "of GDP (0.01%", "Market size alone never makes a prize")

print(f"{n} checks, {len(bad)} missing")
for s, p in bad:
    print("  MISSING", s, "|", p)
sys.exit(1 if bad else 0)
