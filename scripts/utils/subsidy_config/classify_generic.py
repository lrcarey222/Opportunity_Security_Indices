"""Generic classifier for curated country subsidy ledgers (Canada and the other G20-17 countries after Japan and Korea).

Reads data/reference/<iso>_subsidies/awards_source.csv (the researched award list: agency, program, recipient,
project, technology_note, stage_note, instrument, award_date, currency, max_amount, disbursed_amount, total_investment,
capacity_note, status, foreign_asset, source_url, notes) and config/<iso>_subsidies/ratios.csv (agency_regex,
instrument, subsidy_ratio, basis; first match), and writes config/<iso>_subsidies/awards.csv in the schema
scripts/52_build_country_subsidies.R reads. Optional config/<iso>_subsidies/overrides.csv (match_regex over
program + recipient + project, then any of cells, archetype, cim_group, policy_id, counts, note) wins over the rules.

Usage: python -I scripts/utils/subsidy_config/classify_generic.py <iso>
Run from the repo root. Edit the rules here (shared) or the country's ratios / overrides (country-specific).
"""
import csv, re, sys, os

iso = sys.argv[1].lower()
src = f"data/reference/{iso}_subsidies/awards_source.csv"
cfg = f"config/{iso}_subsidies"
rows = list(csv.DictReader(open(src, encoding="utf-8-sig")))
ratios = list(csv.DictReader(open(f"{cfg}/ratios.csv", encoding="utf-8-sig")))
ov_path = f"{cfg}/overrides.csv"
overrides = list(csv.DictReader(open(ov_path, encoding="utf-8-sig"))) if os.path.exists(ov_path) else []

RE2 = lambda stage: f"Electric Vehicles|{stage}:0.5;Wind|{stage}:0.5"
# Technology rules: (regex over technology_note + project + program, tech cells by stage key, cim group if manufacturing).
# Cells are written with a {stage} placeholder filled from the stage rules below, unless fixed.
T = [
 (r"combustion.engine|internal combustion|general automotive\)|fuel.(car|vehicle)s? purchase", "Transport (non-EV)|All", ""),
 (r"rare.?earth|NdPr|permanent magnet|magnet manufactur", "RE", "rare_earth"),
 (r"(battery|li-ion|lithium.ion).{0,30}recycl|recycl.{0,30}(battery|lithium)|black mass", "Batteries|Recovery:0.5;Batteries|Refining:0.5", "battery"),
 (r"battery value chain", "Batteries|Refining:0.4;Batteries|Assembly:0.4;Batteries|Recovery:0.2", "battery"),
 (r"cathode|anode|active material|pCAM|precursor (cathode|material)|(battery|cathode) precursor|spherical graphite|graphite anode", "Batteries|Refining", "battery"),
 (r"separator|electrolyte|copper foil|battery component", "Batteries|Components", "battery"),
 (r"battery (cell|pack|module|plant|gigafactory|manufactur)|EV battery|cells? manufactur|gigafactory|ultracapacitor|supercapacitor", "Batteries|Assembly", "battery"),
 (r"lithium|nickel|cobalt|graphite|manganese|vanadium|battery mineral", "Batteries|{stage}", ""),
 (r"EV (purchase|rebate)|scrappage|prime a la conversion|bonus ecologique|leasing social|purchase rebate|zero.emission vehicle (rebate|incentive)|iZEV|iMHZEV|vehicle purchase|electric motorcycle|motorcycle conversion", "Electric Vehicles|Deployment", ""),
 (r"charg(ing|er)|ZEVIP|EV infrastructure", "Electric Vehicles|Deployment", ""),
 (r"(electric|zero.emission|EV|battery.electric).{0,40}(vehicle|bus|truck).{0,30}(assembl|manufactur|plant|retool|production)|EV assembly|vehicle assembly|retool", "Electric Vehicles|Assembly", "ev"),
 (r"microelectronic|semiconductor|chip fab", "Out of scope|All", ""),
 (r"carbon fib(re|er)|lightweight", "Electric Vehicles|Components", ""),
 (r"(electric|fuel.cell|battery).{0,25}bus|electric (cars?|vans?)|plug.in (cars?|hybrid)|light commercial vehicle|electric bus|zero.emission (school )?bus|zero.emission (truck|heavy)|zero.emission vehicle|electric vehicle|delivery van|bus platform|EV\b", "Electric Vehicles|{stage}", ""),
 (r"aircraft|aviation propulsion|marine propulsion", "Transport (non-EV)|All", ""),
 (r"potash|fertili[sz]er mine", "Out of scope|All", ""),
 (r"clean.?tech(nology)?.{0,30}(and critical.mineral )?manufactur", "Batteries|Assembly:0.3;Electric Vehicles|Assembly:0.2;Solar|Assembly:0.1;Wind|Assembly:0.1;Critical minerals (other)|Refining:0.3", "mixed_mfg"),
 (r"mineral exploration|exploration and development|metal and mineral mining|(metal|mineral) mining", "Critical minerals (other)|Extraction", ""),
 (r"\bfusion", "Nuclear|Deployment", ""),
 (r"waste.to.fuel|waste.to.energy", "Bioenergy and fuels|All", ""),
 (r"home (retrofit|energy efficiency)", "Buildings efficiency|Deployment", ""),   # before solar and grid: "home retrofit, heat pumps, solar"; "off-gas grid"
 # Whole word only: a bare "wind" also matches windows, funding windows, windfall and wind-down.
 (r"\bwind\b(?!.?down).{0,30}(blade|nacelle|tower|turbine manufactur|component)", "Wind|{stage}", "wind"),
 (r"\bwind\b(?!.?down)|\bwind ?(farm|power)", "Wind|Deployment", ""),
 (r"polysilicon|ingot|wafer", "Solar|Refining", ""),
 (r"solar.{0,30}(module|cell|panel manufactur|manufactur)", "Solar|Components:0.5;Solar|Assembly:0.5", ""),
 (r"solar|photovoltaic|\bPV\b", "Solar|Deployment", ""),
 (r"direct.reduced iron|\bDRI\b|green steel|hydrogen.based steel|electric arc furnace", "Industrial decarbonisation|All", ""),
 (r"shore.side electricity|shore power", "Electric Grid|Deployment", ""),
 (r"electroly[sz]er", "Green Hydrogen|Assembly", ""),
 (r"(?<!de)hydrogen|ammonia", "Green Hydrogen|Deployment", ""),
 (r"uranium|nuclear fuel|enrichment", "Nuclear|Refining", ""),
 (r"\bSMRs?\b|small modular|nuclear|reactor", "Nuclear|{stage}", ""),
 (r"transformer|switchgear|cable manufactur|HVDC cable", "Electric Grid|Components", ""),
 (r"(natural|city).gas.{0,40}(transmission|distribution)", "Gas|{stage}", ""),   # before the grid rule: gas networks
 (r"transmission|intertie|interconnect|grid|smart meter|distribution", "Electric Grid|Deployment", ""),
 (r"alumin", "Electric Grid|Refining", ""),
 (r"copper", "Electric Grid|{stage}", ""),
 (r"heat pump|retrofit|home (energy|efficiency)|(?<!ship)building|insulation|energy.efficien", "Buildings efficiency|Deployment", ""),
 (r"steel|\bcement|chemical|glass|ceramic|energy intensive industr|fertili[sz]er|industrial (decarbon|heat)|CCUS.{0,20}(industr|cement|steel)", "Industrial decarbonisation|All", ""),
 (r"biofuels and refinery|refinery decarbon", "Bioenergy and fuels|All", ""),
 (r"carbon capture.{0,30}refiner", "Industrial decarbonisation|All", ""),
 (r"other energy (production|security|measures)|zero.emission shipping|low.carbon aviation", "Cross-cutting energy|All", ""),
 (r"strategic (petroleum|oil) reserve|\bSPR\b", "Oil|Deployment", ""),
 (r"oil sands|bitumen|crude|\boil\b|refiner", "Oil|{stage}", ""),
 (r"\bLNG\b|natural gas|gas pipeline|\bgas\b", "Gas|{stage}", ""),
 (r"\bcoal\b", "Coal|{stage}", ""),
 (r"carbon capture|\bCCUS\b|\bCCS\b|direct air capture", "Industrial decarbonisation|All", ""),
 (r"biofuel|renewable diesel|\bSAF\b|sustainable aviation|\bRNG\b|biogas|biomethane|biomass|bioenergy|ethanol|biodiesel", "Bioenergy and fuels|All", ""),
 (r"general automotive|auto.?parts|freight|waterway|\brail(way)?\b|port decarbon", "Transport (non-EV)|All", ""),
 (r"industrial (efficiency|gases)|chlor.alkali", "Industrial decarbonisation|All", ""),
 (r"power generation \(cogeneration|climate.related investment", "Cross-cutting energy|All", ""),
 (r"HVDC|power cables?|submarine cable", "Electric Grid|Deployment", ""),
 (r"raw material|fluorspar|fluorite|graphite mine", "Critical minerals (other)|{stage}", ""),
 (r"skills|training|workforce", "Cross-cutting energy|All", ""),
 (r"geotherm", "Geothermal|Deployment", ""),
 (r"hydro(power|electric)|pumped storage|(small|large|mini) hydro|hydro and ocean|ocean energy|tidal", "Hydropower|Deployment", ""),
 (r"energy storage|battery storage|BESS", "Batteries|Deployment", ""),
 (r"flow batter|\bbatter(y|ies)\b", "Batteries|{stage}", ""),
 (r"heat network|district heat", "Buildings efficiency|Deployment", ""),
 (r"\btin\b", "Critical minerals (other)|{stage}", ""),
 (r"critical mineral|boron|tungsten|gallium|germanium|antimony|scandium|niobium|tantalum|titanium|zinc|magnesium", "Critical minerals (other)|{stage}", ""),
 (r"renewable|clean (power|electricity|energy)", "Solar|Deployment:0.4;Wind|Deployment:0.4;Hydropower|Deployment:0.2", ""),
 (r"energy R&D|\bRE technology|energy technolog|clean growth|clean ?tech|clean technology|energy research|energy transition|venture capital|growth equity|natural resources", "Cross-cutting energy|All", ""),
]
# Stage from stage_note (first match); used to fill {stage} and to set R&D / demonstration archetypes.
S = [(r"R&D|research", "R&D"), (r"demonstrat|pilot", "Demo"), (r"consumer|household|purchase", "Deployment"),
     (r"mining|exploration|extraction|upstream", "Extraction"), (r"refin|processing|smelt|separation|conversion|hydroxide|sulphate", "Refining"),
     (r"material|component|part", "Components"), (r"cell|assembl|vehicle|manufactur|pack|plant", "Assembly"), (r"deploy|generation|install|infrastructure|operation", "Deployment")]
ARCH = {"grant": "capital_grant", "repayable_contribution": "concessional_loan", "conditionally_repayable": "concessional_loan",
        "tax_credit": "investment_tax_credit", "production_payment": "production_incentive", "loan": "concessional_loan",
        "guarantee": "loan_guarantee", "equity": "public_equity", "other": "capital_grant"}

def ratio_for(agency, instrument):
    for r in ratios:
        pat = "." if r["agency_regex"] in ("", "*") else r["agency_regex"]   # "*" = any agency
        if re.search(pat, agency, re.I) and r["instrument"] in (instrument, "*"):
            return (float(r["subsidy_ratio"]) if r["subsidy_ratio"] != "" else None), r["basis"]
    return None, "missing"

out = []
for i, r in enumerate(rows):
    txt = " ".join([r["technology_note"], r["project"], r["program"]])
    st_txt = r["stage_note"]
    stage = next((s for pat, s in S if re.search(pat, st_txt, re.I)), "Deployment")
    hit = next((t for t in T if re.search(t[0], txt, re.I)), None)
    real_stage = {"R&D": "Deployment", "Demo": "Deployment"}.get(stage, stage)
    if hit:
        cells = RE2(real_stage if real_stage in ("Extraction", "Refining", "Components") else "Refining") if hit[1] == "RE" else hit[1].replace("{stage}", real_stage)
        cim = hit[2]
    else:
        cells, cim = "Unclassified|All", ""
    ins = r["instrument"] or "grant"
    arch = ARCH.get(ins, "capital_grant")
    if stage == "R&D": arch = "rd_grant_mission"
    elif stage == "Demo": arch = "demonstration_funding"
    elif ins == "tax_credit" and re.search(r"production", txt, re.I): arch = "production_incentive"
    demand = bool(re.search(r"consumer|household|purchase", st_txt, re.I)) or bool(re.search(r"rebate|purchase incentive|iZEV|Greener Homes", txt, re.I))
    stages_in_cells = re.findall(r"\|([A-Za-z]+)", cells)
    if not cim and cells.startswith("Electric Vehicles|Assembly") and ";" not in cells: cim = "ev"   # vehicle assembly matched by the general EV rule
    if not set(stages_in_cells) & {"Refining", "Components", "Assembly"} or arch in ("rd_grant_mission", "demonstration_funding") or demand: cim = ""
    rt, basis = ratio_for(r["agency"], ins)
    if ins in ("grant", "tax_credit", "production_payment", "other") and rt is None: rt, basis = 1.0, "Grant, tax benefit or paid contract at full value (CEEPR)"
    counts = r["status"] in ("awarded", "binding")
    why = "" if counts else "status " + r["status"]
    amount = r["disbursed_amount"] if ins == "production_payment" else (r["max_amount"] or r["disbursed_amount"])
    if not amount and counts: counts, why = False, "no amount"
    if not re.match(r"\d{4}", r["award_date"] or "") and counts: counts, why = False, "no date"
    if cells.startswith("Unclassified") and counts: counts, why = False, "unclassified"
    rec = {"record_id": f"{iso.upper()}-{i:03d}", "agency": r["agency"], "program": r["program"], "recipient": r["recipient"], "project": r["project"],
           "technology_note": r["technology_note"], "stage_note": r["stage_note"], "instrument": ins, "award_date": r["award_date"],
           "currency": r["currency"], "face_value": amount or "0", "max_amount": r["max_amount"], "disbursed_amount": r["disbursed_amount"],
           "status": r["status"], "counts": "TRUE" if counts else "FALSE", "excluded_because": why, "foreign_asset": r["foreign_asset"] or "FALSE",
           "demand_side": "TRUE" if demand else "FALSE", "cells": cells, "archetype": arch, "cim_group": cim, "policy_id": "",
           "subsidy_ratio": "" if rt is None else rt, "ratio_basis": basis, "source_url": r["source_url"], "notes": r["notes"]}
    key = " ".join([r["program"], r["recipient"], r["project"]])
    for o in overrides:
        if re.search(o["match_regex"], key, re.I):
            for f in ("cells", "archetype", "cim_group", "policy_id", "counts", "subsidy_ratio", "ratio_basis", "demand_side"):
                if o.get(f): rec[f] = "" if o[f] == "none" else o[f]   # "none" clears a field (e.g. cim_group)
            if o.get("amount") == "disbursed" and r["disbursed_amount"]: rec["face_value"] = r["disbursed_amount"]   # e.g. approval ceiling vs amount injected
            if o.get("note"): rec["notes"] = "Override: " + o["note"] + " " + rec["notes"]
            if o.get("counts") == "FALSE": rec["excluded_because"] = "override: " + (o.get("note") or "")
            elif o.get("cells") and rec["excluded_because"] == "unclassified":   # the override classifies the row
                rec["counts"], rec["excluded_because"] = "TRUE", ""
            break
    out.append(rec)

with open(f"{cfg}/awards.csv", "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=list(out[0].keys()), lineterminator="\n"); w.writeheader(); w.writerows(out)
n = len(out); c = sum(1 for x in out if x["counts"] == "TRUE")
print(f"{n} awards; {c} counted; {sum(1 for x in out if x['excluded_because'] == 'unclassified')} unclassified; "
      f"{sum(1 for x in out if x['counts'] == 'TRUE' and x['subsidy_ratio'] == '')} counted without a ratio")
