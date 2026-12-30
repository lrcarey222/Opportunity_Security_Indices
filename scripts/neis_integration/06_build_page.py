"""NEIS integration, step 6: build docs/integration/us_battery_assessment/index.html from template.html and the assessment tables.
Every {{key}} is a computed number and every [[key]] a computed exhibit; the build fails on an unknown key. Look and exhibit
helpers come from the PAM battery memo (scripts/pam_memo).   Usage: python scripts/neis_integration/06_build_page.py"""
import csv, datetime, hashlib, json, os, re, sys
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
lr = {(r["case"], r["portfolio"]): r for r in A("law_readings.csv")}; bi = {(r["case"], r["portfolio"], r["pam_capability"]): r for r in A("baseline_vs_induced.csv")}; un = {r["scenario"]: r for r in A("uncertainty.csv")}; fa = A("faults_alone.csv"); mk = rd("pam_faults", "market.csv")
o = lambda p, k, c="central": num(obj[(c, p)][k]); F = {}
def span(lo, hi): f = lambda v: f"{100*v:.1f}" if hi < .02 else f"{100*v:.0f}"; return f"{f(lo)}%" if f(lo) == f(hi) else f"{f(lo)}–{f(hi)}%"
od = lambda p, k="fiscal", c="central": span(o(p, f"odds_{k}_low", c), o(p, f"odds_{k}_high", c)); m_ = lambda v: f"${v:,.0f}m" if v < 995 else bn(v)
for k, p in dict(half="half_cover", high="high_cover", mix="mixed", home="half_cover_us", buy="buy_and_store", car="car_output", dur="durable_plants").items():
    F[f"cost_{k}"], F[f"res_{k}"], F[f"kept_{k}"], F[f"pl_{k}"] = m_(o(p, "fiscal_pv")), bn(o(p, "resource_pv")), pc(o(p, "security_cells_kept")), f'{o(p, "capability_us_plants"):.1f}'
    if k != "dur": F[f"odds_{k}"], F[f"olow_{k}"] = od(p), od(p, "fiscal", "graphite_low")
F["ostrict_half"] = od("half_cover", "fiscal", "strict"); F["osh_high"], F["dur_ev"] = od("high_cover", "shared"), m_(o("durable_plants", "fiscal_pv", "evidence_learning")); F["osh_half"] = od("half_cover", "shared")
VA = facts["value"]; low = VA["car_value_used"] / VA["car_value_low"]; assert VA["car_value_used"] == 19100 and VA["car_value_low"] == 10000 and round(100 * (low - 1)) == 91   # typed in the Exhibit 4 caption
a, b = (o("car_output", f"odds_fiscal_{k}") for k in ("low", "high")); f1 = lambda x, y: f"{100*x:.1f}–{100*y:.1f}%"; F["odds_car_low"] = f1(a * low, b * low); F["odds_car"] = f1(a, b); assert a < VA["cutoff_odds"] < b   # the page calls it a close call
assert all(num(r["odds_fiscal_low"]) > VA["cutoff_odds"] for (c, p), r in obj.items() if p == "half_cover") and [round(o("half_cover", f"odds_fiscal_{k}") / VA["cutoff_odds"]) for k in ("low", "high")] == [3, 5]   # half of cells pays at PAM's odds in no case, and needs three to five times those odds
F["nds"], F["ibf"] = (f'${sum(num(r["usd_m"]) for r in rd("links", "money.csv") if r["institution"] == "dla_sm" and r["reading"].startswith("appropriated, balance"))/1000:.0f}bn'), f'${sum(num(r["usd_m"]) for r in rd("links", "money.csv") if r["institution"] == "dod_ibp")/1000:.1f}bn'; F["kept0"] = pc(o("no_new_money", "security_cells_kept")); assert abs(o("no_new_money", "security_cells_kept") - o("no_new_money", "security_cells_kept", "graphite_low")) < .001   # the page says scarce graphite does not move cells kept
def step(c):   # odds at which going on from half to 80% pays
    d = lambda k: (o("high_cover", k, c) - o("half_cover", k, c)) / o("half_cover", k, c)
    return span(*(o("half_cover", f"odds_fiscal_{k}", c) * d("fiscal_pv") / d("security_ev_output_protected") for k in ("low", "high")))
F["odds_step"], F["odds_half_tw"], F["cost_car_tw"], F["tw_adds"], F["odds_car_strict"] = step("central"), od("half_cover", "fiscal", "precursor_twice"), m_(o("car_output", "fiscal_pv", "precursor_twice")), bn(o("high_cover", "fiscal_pv") - o("high_cover", "fiscal_pv", "precursor_twice")), f1(o("car_output", "odds_fiscal_low", "strict"), o("car_output", "odds_fiscal_high", "strict")); F["odds_car_glow"] = f1(o("car_output", "odds_fiscal_low", "graphite_low"), o("car_output", "odds_fiscal_high", "graphite_low")); assert .95 * VA["cutoff_odds"] < o("car_output", "odds_fiscal_high", "graphite_low") < VA["cutoff_odds"] and o("car_output", "odds_fiscal_low", "strict") < VA["cutoff_odds"] < o("car_output", "odds_fiscal_high", "strict")   # just inside with scarce graphite, a close call again when only measured learning counts too
F["tw_half"] = m_(o("half_cover", "fiscal_pv") - o("half_cover", "fiscal_pv", "precursor_twice")); assert o("half_cover", "odds_fiscal_low") < o("half_cover", "odds_fiscal_low", "precursor_twice") and o("half_cover", "security_ev_output_protected") > o("half_cover", "security_ev_output_protected", "precursor_twice")   # the page says the break-even of half fell because it protects more car output
nr = {(r["case"], r["portfolio"]): r for r in A("stockpile_no_resale.csv")}; N = lambda p, k, c="central": num(nr[(c, p)][k]); F["stock_price"], F["stock_carry"], F["cost_car_nr"], F["odds_car_nr"] = m_(N("car_output", "purchase_price")), m_(N("car_output", "yearly_carrying_cost")), m_(N("car_output", "fiscal_pv_no_resale")), f1(N("car_output", "odds_low"), N("car_output", "odds_high"))
assert all(abs(1 - num(r["resale_assumed_pv"]) / num(r["purchase_price"]) / (.5 / 1.03 ** 19) * 1.03 ** 6) < .001 for r in nr.values() if r["case"] == "central")   # "half ... after 19 years" is typed on the page; every central stockpile is bought in 2033
F["high_ev"], F["high_strict"], F["half_strict"] = (bn(o(p, "fiscal_pv", c)) for p, c in (("high_cover", "evidence_learning"), ("high_cover", "strict"), ("half_cover", "strict")))
F["low_adds"] = bn(o("high_cover", "fiscal_pv", "graphite_low") - o("high_cover", "fiscal_pv"))
hc = [r for c, r in hva.items()]; rg = lambda k, f: (lambda v: f"{f(min(v))} to {f(max(v))}")([num(r[k]) for r in hc]); F["extra_home"], F["extra_res"], F["extra_plants"] = rg("extra_fiscal", bn), rg("extra_resource", bn), f'{num(hva["central"]["extra_plants"]):.1f}'
T = facts["tariff"]; F["t_buy"], F["t_save"], F["t_nmc"], F["t_lfp"], F["t_high"] = f'${T["buyer_cost_pv"]/1000:.0f}bn', bn(T["federal_saving_80"]), f'${T["price_rise_nmc"]:.0f}', f'${T["price_rise_lfp"]:.0f}', bn(T["federal_cost_80"])
CO = facts["car_output"]; F["car0"] = pc(1 - CO["lost_no_policy_usd_m"] / CO["total_usd_m"]); B = lambda p, c, k, cs="central": num(bi[(cs, p, c)][k]); F["li0"], F["li_dur"] = pc(B("no_new_money", "US_LI_CHEM", "coverage")), pc(B("durable_plants", "US_LI_CHEM", "coverage")); assert abs(o("durable_plants", "security_cells_kept") - o("no_new_money", "security_cells_kept")) < .001
car = [r for r in rd("portfolios", "projects.csv") if r["case"] == "central" and r["portfolio"] == "car_output"]; us = [r for r in car if num(r["us_offers"]) > 0]; assert {r["pam_capability"] for r in us} == {"US_PCAM"}
pj = rd("portfolios", "projects.csv"); paid = lambda p, k, c="central": round(sum(num(r["us_offers"]) for r in pj if (r["case"], r["portfolio"], r["pam_capability"]) == (c, p, k) and r["follows_unaided"] != "TRUE"))   # supported US plants; later plants the market adds on its own are left out
F["car_pcam"], F["val_pcam"], F["half_cam"], F["high_cam"] = WD[paid("car_output", "US_PCAM")], WD[paid("value_led", "US_PCAM")], WD[paid("half_cover", "US_CAM_LFP")], str(paid("high_cover", "US_CAM_LFP")); assert (F["car_pcam"], paid("value_led", "US_PCAM"), sum(paid("half_cover", k) for k in ub)) == ("five", 5, 8)   # Exhibit 4 types five; half of cells pays for cathode plants only
usc = lambda p, k: sum(num(r["fiscal_pv"]) for r in pj if (r["case"], r["portfolio"], r["pam_capability"]) == ("central", p, k) and num(r["us_offers"]) > 0); F["caml_half"], F["caml_high"], F["celll_high"] = (bn(usc(p, k)) for p, k in (("half_cover", "US_CAM_LFP"), ("high_cover", "US_CAM_LFP"), ("high_cover", "US_CELLS_LFP"))); assert usc("half_cover", "US_CAM_LFP") > .85 * o("half_cover", "fiscal_pv") and 1 < usc("high_cover", "US_CELLS_LFP") / usc("high_cover", "US_CAM_LFP") < 1.1   # the page says cathode comes first at half, and LFP cells cost slightly more at 80%
F["car_cath"] = f'{sum(B("car_output", k, "allied_contracted") for k in ("US_CAM_NMC", "US_CAM_LFP")):.0f}'; F["stock_kt"], F["nmc_car"], F["nmc0"] = f'{B("car_output","US_GRAPHITE","stockpile_bought"):.0f}', pc(B("car_output", "US_CELLS_NMC", "coverage")), pc(B("no_new_money", "US_CELLS_NMC", "coverage")); F["nmc0_low"] = pc(B("no_new_money", "US_CELLS_NMC", "coverage", "graphite_low")); assert abs(B("no_new_money", "US_CELLS_LFP", "coverage") - o("no_new_money", "security_cells_kept")) < .001   # LFP cells set the measure
F["cost_value"], F["val_nmc"] = m_(o("value_led", "fiscal_pv")), pc(B("value_led", "US_CELLS_NMC", "coverage")); assert abs(B("value_led", "US_CELLS_LFP", "supply_added")) < .5 and {r["pam_capability"] for r in pj if r["case"] == "central" and r["portfolio"] == "value_led"} == {"US_PCAM", "US_GRAPHITE"}
F["kept_us"] = pc(o("build_us", "security_cells_kept")); assert o("buy_and_store", "security_cells_kept") < o("build_us", "security_cells_kept") < o("mixed", "security_cells_kept") and .33 < B("buy_and_store", "US_CAM_LFP", "supply_added") / B("buy_and_store", "US_CAM_LFP", "allied_contracted") < .38   # allied LFP cathode counts for about a third
assert all(abs(B(p, "US_LI_CHEM", "supply_added")) < .5 and {"US_CAM_LFP", "US_GRAPHITE"} == set(sorted((k for k in ub if "CELLS" not in k), key=lambda k: -B(p, k, "supply_added"))[:2]) for p in ("half_cover", "high_cover"))   # title of Exhibit 5
# the 80% plan against what has been announced, and the screen of inputs PAM leaves out (docs/portfolio/INPUT_SCREEN.md)
PO = lambda *p: list(csv.DictReader(open(os.path.join(ROOT, "outputs", "portfolio", "pilot_us", "battery_chain", *p), encoding="utf-8"))); size = int(re.search(r"\n  cathode_lfp_us:\n.*?\n    capacity: (\d+)", open(os.path.join(ROOT, "config", "portfolio", "pilot_us", "battery_chain.yml"), encoding="utf-8").read(), re.S).group(1)) / 1000
ann = [r for r in PO("research", "pipeline_plants.csv") if r["stage"] == "cam" and r["chem_group"] == "lfp" and r["status"] != "cancelled" and r["chinese_link"] != "owned"]; assert {r["status"] for r in ann} == {"announced"}   # none under construction
F["high_nameplate"], F["ann_kt"] = f'{int(F["high_cam"]) * size:.0f}', f'{sum(num(r["nameplate"]) for r in ann):.0f}'; assert 4.5 < num(F["high_nameplate"]) / num(F["ann_kt"]) < 5.5
SC = {(r["portfolio"], r["inputs"], r["case"]): r for r in PO("input_screen", "fixed_portfolio.csv")}; sc = lambda i, c, p="80%": num(SC[(p, i, c)]["lowest_coverage"]); assert abs(num(SC[("80%", "(none)", "")]["fiscal_pv"]) - o("high_cover", "fiscal_pv")) < 5   # the screen used the same plan
one = sorted((k[1] for k in SC if k[0] == "80%" and k[2] == "central" and k[1] not in ("ALL", "US_FEPO4 (one averaged intensity)")), key=lambda i: sc(i, "central")); assert len(one) == 9 and one[:2] == ["US_LIPF6", "US_SEPARATOR"]
F["scr80"], F["scr80_lo"], F["scr80_hi"] = (pc(sc("ALL", c)) for c in ("central", "adverse", "favourable")); F["scr_iron"] = pc(num(next(r for r in PO("input_screen", "sensitivities.csv") if r["id"] == "fepo4_35_alone")["lowest_coverage"]))
ev = lambda p, k, b="untariffed", c="evidence_only": num(comp[(p, b, c)][k]); gap = lambda p, c="evidence_only", b="untariffed": ev(p, "full_cost_first", b, c) / ev(p, "market", b, c) - 1
for k, p in dict(li="lithium_us", camn="cathode_us", celln="cells_nmc_us", caml="cathode_lfp_us", gra="natural_us", celll="cells_lfp_us", pcam="pcam_us").items(): F[f"g_{k}"], F[f"run_{k}"] = pc(gap(p)), pc(ev(p, "chance_running_first"))
F["caml_run"], F["caml_mkt"], F["caml_run_m"], F["caml_chance_m"] = f'${ev("cathode_lfp_us","running_cost_first"):,.0f}', f'${ev("cathode_lfp_us","market"):,.0f}', f'${ev("cathode_lfp_us","running_cost_first",c="model_central"):,.0f}', pc(ev("cathode_lfp_us", "chance_running_first", c="model_central"))
cn = ca["US_CELLS_NMC"]; F["n_dem"], F["n_sup"], F["n_left"] = (f"{v:.0f}" for v in (num(cn["demand_2035"]), num(cn["us_supply_counted_2035"]), num(cn["demand_2035"]) - num(cn["us_supply_counted_2035"])))
keep = lambda c, p: sum(num(r["expected_plants"]) for r in built if r["case"] == c and r["portfolio"] == p and r["after_support"] != "stops")
F["keep_high"], F["keep_high_ev"] = ("none" if keep(c, "high_cover") < .05 else f"{keep(c, 'high_cover'):.1f}" for c in ("central", "evidence_learning"))
im = il["materials"]; yr = lambda k: str(int(num(im[k]))); F["mat_end"], F["pow_end"], F["ctr_max"], F["loan_max"] = yr("last_signing_year"), yr("power_end"), yr("contract_years_max"), pc(num(im["loan_share_max"]))
K = lambda c, p="existing_law_funded": num(lr[(c, p)]["cells_kept"]); LC = lambda c, p="existing_law_funded": bn(num(lr[(c, p)]["fiscal_pv"])); pts = lambda a, b: f"{100*(K(a)-K(b)):.0f}"
for k in ("law_stockpile", "law_us", "law_us_allied", "law_us_cells", "law_all", "law_us_longer", "law_us_loan", "law_us_2029"): F["k_" + k[4:]] = pc(K(k))
F["d_us"], F["d_allied"], F["d_longer"], F["c_longer"], F["c_loan"], F["c_us"], F["h_us"] = pts("law_us", "law_stockpile"), pts("law_us_allied", "law_us"), pts("law_us_longer", "law_us"), LC("law_us_longer"), LC("law_us_loan"), LC("law_us"), LC("law_us", "half_cover")
assert F["d_longer"] == pts("law_us_loan", "law_us") == pts("law_us", "law_us_2029") and F["d_allied"] == "1" and int(F["d_us"]) > 3 * int(F["d_longer"]) and abs(K("law_us_cells") - K("law_us")) < .001 and abs(K("law_stockpile") - o("no_new_money", "security_cells_kept")) < .001 and abs(K("law_all") - K("law_us_allied")) < .001   # the order in which the page asks for legal answers
F["k_label"] = pc(K("law_us_allied", "existing_law_label")); F["k_lapse"] = pc(K("law_all", "existing_law_lapse"))
today = [r for r in pj if r["portfolio"] in ("existing_law_label", "existing_law_lapse")]; assert today and {r["intervention_id"] for r in today} == {"CAML_ALLY_OFFTAKE"} and all(num(r["cells_kept"]) < o("no_new_money", "security_cells_kept") + .001 for (c, p), r in lr.items() if p == "existing_law_label" and c in ("law_stockpile", "law_us", "law_us_cells"))   # today's money buys allied cathode or nothing
MT = {(r["plant"], r["tool"]): r for r in mt}; pr = lambda k: f'${num(MT[("LFP cathode","price_contract")][k]):,.0f}'; F["p15"], F["p10"], F["p10s"] = pr("setting"), pr("setting_recorded_terms"), pr("setting_clock_from_signing"); nl = MT[("NMC cells", "loan_only")]; F["nl70"], F["nl20"] = pc(num(nl["chance_with_tool"])), pc(num(nl["chance_recorded_terms"]))
u = lambda s, k: bn(num(un[s][k])); F["u50"], F["u50lo"], F["u50hi"], F["u80"], F["u80lo"], F["u80hi"], F["u80no"] = u("CELLS50_2035", "p50"), u("CELLS50_2035", "p05"), u("CELLS50_2035", "p95"), u("CELLS80_2035", "p50"), u("CELLS80_2035", "p05"), u("CELLS80_2035", "p95"), un["CELLS80_2035"]["n_infeasible"]
F["runs"], F["n_pf"], F["n_case"] = str(facts["runs"]), str(facts["portfolios"]), str(facts["cases"]); F["inputs_id"], F["fb_id"] = facts["inputs_id"], fb["release_id"]; F["n_gap"], F["n_req"], F["n_done"] = str(len(gaps)), str(len(fb["requests"])), WD[sum(r["status"] == "done" for r in fb["requests"])].capitalize(); assert F["n_done"] == "Three"   # the page names them
F["explorer_date"] = f"{(d := datetime.date.fromisoformat(facts['explorer_release'][:10])).day} {d:%B %Y}"
L = {r["rung"]: num(r["value_2035"]) for r in sl if r["pam_capability"] == "US_GRAPHITE"}; F["gr_dem"] = f'{num(ca["US_GRAPHITE"]["demand_2035"]):.0f}'
F["gr_us"], F["gr_pam"], F["gr_hi"], F["gr_lo"] = (f"{L[k]:.0f}" for k in ("Reaching the United States", "Counted by PAM as partner supply", "Priced like anode material", "From known anode makers"))
fv = lambda f, m, k: num(next(r for r in fa if r["fault"].startswith(f) and r["metric"].startswith(m))[k]); F["mk_new"], F["tm_new"] = bn(fv("Plants", "direct", "corrected")), m_(fv("Year", "federal", "corrected")); assert abs(fv("Year", "federal", "as_at_11afa2d9") - fv("Year", "federal", "corrected")) < 1 and next(r for r in mk if r["scenario"] == "CELLS80_2035" and r["old_rule"] == "TRUE")["status"] == "infeasible"
def biggest(res): return sorted(((num(r["value"]), r["step"]) for r in ch if r["result"].startswith(res) and r["kind"] == "change"), reverse=True)
h80, h50 = biggest("Cost of keeping 80%"), biggest("Cost of keeping half"); assert h80[0][1].startswith("Learning") and h80[1][1].startswith("Allied") and h50[0][1].startswith("Allied") and h50[0][0] > 3 * h50[1][0]   # title of Exhibit 8
F["mk_credit"] = f'${num(next(r for r in mk if r["scenario"] == "CELLS80_2035" and r["old_rule"] == "FALSE")["credit_change_pv"])/1000:.0f}bn'
F["pat_lfp"] = pc(num(ca["US_CAM_LFP"]["us_patent_share"])); F["prec"], F["camn_cov"] = pc(num(ca["US_PCAM"]["covered_no_policy"])), pc(num(ca["US_CAM_NMC"]["covered_no_policy"]))

# ---- exhibits ----
CH = dict(secure="Secure", catch_up="Compete: Catch Up", preserve="Compete: Preserve", partner="Compete: Partner", deploy="Deploy"); ORDER = ["US_LI_CHEM", "US_PCAM", "US_CAM_NMC", "US_CAM_LFP", "US_GRAPHITE", "US_CELLS_NMC", "US_CELLS_LFP"]
RD = {"not within reach on this evidence": "not in reach", "near the market price after more US plants": "near, after more plants", "competitive after more US plants": "yes, after more plants", "near the market price now": "near now", "competitive now": "yes, now"}
AF = {"keeps running": "keeps running", "stops": "stops", "stands alone": "stands alone"}
def chain():
    h = '<div class="scroll"><table class="audit"><thead><tr><th>Step</th><th>Explorer choice</th><th class="n">US plants running</th><th class="n">Room for new US plants by 2035</th><th class="n">Need met in a cutoff, 2035</th><th class="n">Cost above market price, first plant</th><th>After support ends</th><th>Could it compete?</th></tr></thead><tbody>'
    for k in ORDER:
        r = ca[k]; c0, lo = (num(r[x]) for x in ("covered_no_policy", "covered_no_policy_low_graphite")); cls = "h0" if c0 < .4 else "h1" if c0 < .6 else "h2" if c0 < .9 else "h3"; g = num(r["gap_share"]); gc = "h3" if g < 0 else "h2" if g < .15 else "h1" if g < .4 else "h0"
        rng = f"<small>{pc(lo)} if allied graphite is scarce</small>" if abs(lo - c0) > .005 else ""; a, b = AF[r["after_support_evidence"]], AF[r["after_support_model"]]
        aft = f'{a.capitalize()}<small>{pc(num(r["chance_running_cost_covered"]))} chance the price covers running cost{"" if a == b else f". {b.capitalize()} if PAM&#39;s learning holds"}</small>'; w, z = RD[r["reading_worst"]], RD[r["reading_best"]]
        h += f'<tr><td><b>{E(r["label"])}</b></td><td>{CH[r["choice"]]}</td><td class="n">{int(num(r["us_plants_running"])) or "none"}</td><td class="n">{int(num(r["room_new_us_plants"])) or "none"}</td><td class="n {cls}">{pc(c0)}{rng}</td><td class="n {gc}">{pc(g)}</td><td>{aft}</td><td>{w.capitalize()}{f"<small>{z} at best</small>" if z != w else ""}</td></tr>'
    return h + "</tbody></table></div>"

PL = [("cells_nmc_us", "Nickel-based cells"), ("lithium_us", "Lithium chemicals"), ("cathode_us", "Nickel cathode material"), ("pcam_us", "Nickel cathode precursor"), ("cathode_lfp_us", "LFP cathode material"), ("cells_lfp_us", "LFP cells"), ("natural_us", "Anode graphite, natural"), ("synthetic_us", "Anode graphite, synthetic")]
def t(x, y, s, c="", a="start"): return f'<text x="{x:.1f}" y="{y:.1f}" class="{c}" text-anchor="{a}">{E(str(s))}</text>'
def cost():
    x0, x1, lo, hi, top, rh = 260, 1000, 25, 275, 40, 38; X = lambda v: x0 + (min(v, hi) - lo) / (hi - lo) * (x1 - x0); yb = top + rh * len(PL) - 10
    b = "".join(f'<line x1="{X(g):.1f}" y1="{top-12}" x2="{X(g):.1f}" y2="{yb}" class="{"mkt" if g == 100 else "grid"}"/>' + t(X(g), top - 20, "market price" if g == 100 else f"{g-100:+d}%", "lab2" if g == 100 else "ax", "middle") for g in range(50, 276, 50))
    for i, (p, n) in enumerate(PL):
        y = top + i * rh + 10; m = ev(p, "market"); un = comp[(p, "untariffed", "evidence_only")]["unit"]; f = lambda v: f"${v:,.0f}" + ("/kWh" if un == "$/kWh" else " a tonne")
        run, full, m8 = ev(p, "running_cost_first"), ev(p, "full_cost_first"), ev(p, "full_cost_8th", c="model_central"); k = lambda v: 100 * v / m
        b += t(0, y + 1, n, "lab") + t(0, y + 16, f"{pc(ev(p, 'chance_running_first'))} chance price covers running cost", "sub") + f'<line x1="{X(k(min(run, m8))):.1f}" y1="{y}" x2="{X(k(full)):.1f}" y2="{y}" class="span"/>'
        for v, c, l in ((run, "hollow", "running cost of the first plant"), (full, "blue", "full cost of the first plant")): b += f'<circle cx="{X(k(v)):.1f}" cy="{y}" r="6.5" class="{c}" tabindex="0"><title>{E(n)}: {l} {f(v)}, {k(v)-100:+.0f}% against the market price</title></circle>'
        xs = X(k(m8)); b += f'<path d="M{xs-7:.1f} {y} L{xs:.1f} {y-7} L{xs+7:.1f} {y} L{xs:.1f} {y+7} Z" class="or" tabindex="0"><title>{E(n)}: full cost of the eighth plant if PAM\'s learning rate holds {f(m8)}, {k(m8)-100:+.0f}%</title></path>' + t(X(k(full)) + 13, y + 5, f"{k(full)-100:+.0f}%", "val")
    return f'<div class="scroll"><svg class="ch" viewBox="0 0 1080 {yb+8}" role="img" aria-label="Running cost and full cost of a first US plant, and full cost of an eighth plant, against the untariffed market price, for eight plant types">{b}</svg></div>'

TOOLS = [("credit_45x", "45X credit as enacted"), ("tariff", "Today’s duties, plus 45X"), ("loan_only", "Federal loan"), ("grant", "Capital grant"), ("credit_45x_longer", "Ten-year production credit"), ("price_contract", "Price contract"), ("loan_and_price", "Loan and price contract")]
MP = [("NMC cells", "Nickel-based cells"), ("Lithium chemicals", "Lithium chemicals"), ("NMC cathode", "Nickel cathode material"), ("NMC precursor (pCAM)", "Nickel cathode precursor"), ("LFP cathode", "LFP cathode material"), ("LFP cells", "LFP cells"), ("Anode graphite, natural", "Anode graphite, natural"), ("Anode graphite, synthetic", "Anode graphite, synthetic")]
def match():
    M = {(r["plant"], r["tool"]): r for r in mt}; cl = {"existing power, tighter terms": "h3", "existing power, reach unsettled": "h2"}
    h = '<div class="scroll"><table class="heat"><thead><tr><th></th>' + "".join(f"<th>{n}</th>" for _, n in TOOLS) + "</tr></thead><tbody>"
    for p, n in MP:
        h += f"<tr><th>{n}</th>"
        for k, _ in TOOLS:
            r = M[(p, k)]; v = num(r["chance_recorded_terms"]) if num(r["chance_recorded_terms"]) is not None else num(r["chance_with_tool"])
            if r["reading"] == "too weak alone": h += f'<td class="hx">too weak<br>{"even 99% of plant cost falls short" if v is None else ("under 1% chance" if v < .01 else pc(v) + " chance")}</td>'
            else:
                c = num(r["cost_used_m"]); h += f'<td class="{cl.get(r["reading"], "h1")}"><b>${c:,.0f}m</b><br><small>{r["reading"]}</small></td>'
        h += "</tr>"
    return h + "</tbody></table></div>"

PF = [("no_new_money", "No new money", "Plants already coming"), ("car_output", "Keep 70% of car output, least cost", "Five US precursor plants, allied cathode and a stockpile"), ("buy_and_store", "Buy from allies and store", "$500m a year"), ("build_us", "Build in the US only", "$500m a year"), ("mixed", "Best mix", "$500m a year"), ("half_cover", "Half of cells, least cost", "All tools"), ("half_cover_us", "Half of cells, no allied purchases", "US plants and a stockpile"), ("high_cover", "80% of cells, least cost", "All tools. A best case"), ("durable_plants", "One lithium and one nickel cathode plant", "Started in 2027")]
def pf():
    h = '<div class="scroll"><table class="dash"><thead><tr><th rowspan="2">Portfolio</th><th class="n" colspan="2">Security</th><th class="n sepl" colspan="2">Capability</th><th class="n sepl" colspan="2">Fiscal and real cost</th><th class="n sepl">Affordability</th><th class="n sepl">Investment</th><th class="n sepl">Value</th></tr><tr><th class="n">Cells kept in a cutoff</th><th class="n">Electric car output protected</th><th class="n sepl">US plants likely to open</th><th class="n">Running after support: evidence only / PAM’s learning</th><th class="n sepl">Federal cost</th><th class="n">Real resource cost</th><th class="n sepl">Federal cost per kWh of batteries bought</th><th class="n sepl">US investment that would not happen anyway</th><th class="n sepl">Yearly cutoff odds to break even</th></tr></thead><tbody>'
    for k, n, s in PF:
        q = lambda m: o(k, m); z = q("fiscal_pv") == 0; pl = q("capability_us_plants"); pv = q("security_ev_output_protected"); ev_ = keep("evidence_learning", k); ke = f"{ev_:.1f} / {keep('central', k):.1f}".replace("0.0", "none") if pl > .5 else "–"
        h += f'<tr{" class=sel" if k in ("car_output", "half_cover") else ""}><td><b>{n}</b><small>{s}</small></td><td class="n">{pc(q("security_cells_kept"))}</td><td class="n">{bn(pv) if pv > 50 else "none"}</td><td class="n sep">{f"{pl:.1f}" if pl > .5 else "none"}</td><td class="n">{ke}</td><td class="n sep">{"none" if z else m_(q("fiscal_pv"))}</td><td class="n">{"none" if q("resource_pv") < 1 else m_(q("resource_pv"))}</td><td class="n sep">{"none" if z else f"${q(chr(97)+"ffordability_usd_per_kwh"):.2f}"}</td><td class="n sep">{bn(q("investment_induced")) if q("investment_induced") else "none"}</td><td class="n sep">{"–" if z else F["odds_car"] if k == "car_output" else od(k) if pv > 50 else "no cutoff benefit"}</td></tr>'
    return h + "</tbody></table></div>"
UN = {k: ("GWh" if "CELLS" in k else "kt") for k in ORDER}
def added():
    h = '<div class="scroll"><table class="dash"><thead><tr><th rowspan="2">Step</th><th class="n" rowspan="2">Need in 2035</th><th class="n sepl" rowspan="2">Kept with no new policy</th><th class="n sepl" colspan="2">Added by keeping half of cells</th><th class="n sepl" colspan="2">Added by keeping 80%</th></tr><tr><th class="n sepl">Supply</th><th>From</th><th class="n sepl">Supply</th><th>From</th></tr></thead><tbody>'
    for k in ORDER:
        row = f'<tr><td><b>{E(ca[k]["label"])}</b></td><td class="n">{B("half_cover", k, "demand"):.0f} {UN[k]}</td><td class="n sep">{B("half_cover", k, "supply_without_policy"):.0f}</td>'
        for p in ("half_cover", "high_cover"):
            v = B(p, k, "supply_added"); w = [n for n, c in (("US plants", "us_capacity_built"), ("allies", "allied_contracted"), ("stockpile", "stockpile_bought")) if B(p, k, c) > .5]; row += f'<td class="n sep">{"none" if abs(v) < .5 else f"{v:+.0f}".replace("-", "−")}</td><td>{", ".join(w).capitalize().replace("Us plants", "US plants") or ("" if abs(v) < .5 else "Better-supplied plants" if v > 0 else "Graphite moved to LFP cells")}</td>'
        h += row + "</tr>"
    return h + "</tbody></table></div>"
def bars(rows, mx, unit):
    return '<div class="bars">' + "".join(f'<div class="brow"><div class="lab">{E(n)}<small>{E(s)}</small></div><div class="trk">' + (f'<div class="bar{" hot" if hot else ""}" style="width:{100*v/mx*.82:.1f}%"></div><span class="v" style="left:{100*v/mx*.82:.1f}%">{unit(v)}</span>' if v is not None else '<span class="v" style="left:0">not known</span>') + f'</div><div class="cum">{E(c)}</div></div>' for n, s, v, c, hot in rows) + "</div>"
def law():
    R = [("law_stockpile", "Stockpile only", ""), ("law_us", "US material plants", "Plus the stockpile"), ("law_us_cells", "US material and cell plants", ""), ("law_us_allied", "US material plants and allied purchases", ""), ("law_all", "Every use the statute lists", ""), ("law_us_longer", "15-year contracts", "Needs Congress"), ("law_us_loan", "Direct federal loan of 70% of project cost", "Needs Congress. A loan guarantee may not"), ("law_us_2029", "Nothing signed after 2029", "Contracts signed by then are still paid, up to $500m a year")]
    h = '<div class="scroll"><table class="dash"><thead><tr><th>What the power reaches</th><th class="n sepl">Cells kept, today’s money</th><th class="n sepl">Cells kept, $500m a year</th><th class="n">Federal cost</th></tr></thead><tbody>'
    for i, (c, n, s) in enumerate(R):
        if i == 5: h += '<tr><td colspan="4"><b>One limit changed, from “US material plants”</b></td></tr>'
        v = K(c); k = "h0" if v < .3 else "h1" if v < .42 else "h2" if v < .5 else "h3"; t = lr.get((c, "existing_law_label")); h += f'<tr><td>{n}{f"<small>{s}</small>" if s else ""}</td><td class="n sep">{pc(num(t["cells_kept"])) if t else ""}</td><td class="n sep {k}">{pc(v)}</td><td class="n">{"none" if num(lr[(c, "existing_law_funded")]["fiscal_pv"]) < 1 else LC(c)}</td></tr>'
    return h + "</tbody></table></div>"
def ladder():
    s = {"Gross capacity outside China": "Battery-grade supply outside China and the US, 2035, for every buyer in the world. Includes Indonesia", "Counted by PAM as partner supply": "Labelled 2024 imports. 10.5 kt has no derivation on file", "Reaching the United States": "All imports from outside China, 2024. All grades, including flake for a Louisiana plant", "Priced like anode material": "Imports worth $4,000 a tonne or more. A high case", "From known anode makers": "Imports from South Korea and Japan. A low case", "Qualified and contracted": "No public record"}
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
        a, b = num(r["from_value"]), num(r["case_value"])
        if a is None: return ""
        return " Tested: " + (f"cells kept fall from {pc(a)} to {pc(b)}." if r["tested_metric"].startswith("cover") else f"the cost of {dict(high_cover='keeping 80% of cells', car_output='protecting 70% of car output', half_cover='keeping half of cells')[r['tested_portfolio']]} {'rises' if b > a else 'falls'} from {m_(a)} to {m_(b)}.")
    rank = dict(high=0, medium=1, low=2); return '<table class="stack gaps"><thead><tr><th>Gap</th><th>Why it matters</th><th>What would close it</th><th>Owner</th><th>Priority</th></tr></thead><tbody>' + "".join(f'<tr><td><b>{E(r["topic"])}</b><small>{E(r["gap"])}</small></td><td>{E(r["effect"])}{eff(r)}</td><td>{E(r["closes_with"])}</td><td>{MOD[r["owner"]]}</td><td>{r["priority"].capitalize()}</td></tr>' for r in sorted(gaps, key=lambda r: rank[r["priority"]])) + "</tbody></table>"
def req(): return '<table class="stack"><thead><tr><th>To</th><th>Change</th><th>Why</th></tr></thead><tbody>' + "".join(f'<tr><td>{MOD[r["to"]]}</td><td><b>{E(r["title"])}</b>{"<small>Made</small>" if r["status"] == "done" else ""}</td><td>{E(r["detail"])}</td></tr>' for r in fb["requests"]) + "</tbody></table>"
X = dict(chain=chain(), cost=cost(), match=match(), pf=pf(), added=added(), law=law(), ladder=ladder(), change=change(), gaps=gap_tab(), requests=req())

def logo(x):
    col = dict(re.findall(r'const (\w+) = "(#\w+)"', x)); out = ""
    for p in re.findall(r"<path(.*?)/>", x, re.S): d = re.search(r'\bd="([^"]+)"', p).group(1); f = re.search(r"fill=\{(\w+)\}", p); out += f'<path fill="{col[f.group(1)] if f else "currentColor"}" d="{d}"/>'
    return f'<svg class="logo" viewBox="44 306.8 524 164.4" role="img" aria-label="NEIS Center">{out}</svg>'
tpl = open(os.path.join(H, "template.html"), encoding="utf-8").read(); css = re.search(r"<style>(.*?)</style>", open(os.path.join(ROOT, "docs", "portfolio", "pam_battery_memo", "template.html"), encoding="utf-8").read(), re.S).group(1)
def md5(rel): return "md5:" + hashlib.md5(open(os.path.join(ROOT, rel), "rb").read().replace(b"\r", b"")).hexdigest()
F["made_from"] = json.dumps({f: md5(f) for f in ("outputs/neis_integration/usa_batteries/assessment/manifest.json", "outputs/neis_integration/usa_batteries/feedback/index.json", "docs/integration/us_battery_assessment/template.html", "scripts/neis_integration/06_build_page.py")})   # tested, so an old page is noticed
used = set(re.findall(r"\{\{(\w+)\}\}", tpl)); miss = used - set(F) - {"logo", "css"}; assert not miss, miss
if "--facts" in sys.argv:
    for k in sorted(F): print(k, F[k], "" if k in used else "(unused)")
tpl = tpl.replace("{{css}}", css).replace("{{logo}}", logo(open(os.path.join(ROOT, "dashboard", "src", "components", "Logo.tsx"), encoding="utf-8").read()))
for k, v in F.items(): tpl = tpl.replace("{{" + k + "}}", v)
for k, v in X.items(): assert f"[[{k}]]" in tpl, k; tpl = tpl.replace(f"[[{k}]]", v)
open(os.path.join(H, "index.html"), "w", encoding="utf-8", newline="\n").write(tpl); print("built", len(tpl) // 1024, "KB")
