"""config/jpn_subsidies/awards.csv from data/reference/jpn_subsidies/awards_source.csv (the researched award list, with
sources): adds NIPO cells, archetype, CEEPR group, policy record, subsidy ratio and whether the row counts.
Edit the rules here, not the output (docs/jpn-subsidy-ledger-methodology.md).

Usage: python -I scripts/utils/jp_config/classify_awards.py data/reference/jpn_subsidies/awards_source.csv config/jpn_subsidies
"""
import csv, re, sys

src, out_dir = sys.argv[1], sys.argv[2]
rows = list(csv.DictReader(open(src, encoding="utf-8-sig")))
RE_REF = "Electric Vehicles|Refining:0.5;Wind|Refining:0.5"
RE_EXT = "Electric Vehicles|Extraction:0.5;Wind|Extraction:0.5"
MAG = "Electric Vehicles|Components:0.5;Wind|Components:0.5"

# (regex over program + technology_note + stage_note + project, cells, archetype, cim_group, policy_id); first match.
R = [
 # R&D: Green Innovation Fund themes.
 (r"グリーンイノベーション基金.*(EV|mobility|batter|motor)", "Electric Vehicles|Components:0.5;Batteries|Assembly:0.5", "rd_grant_mission", "", "JPN-GI-AUTO"),
 (r"グリーンイノベーション基金.*perovskite", "Solar|Components", "rd_grant_mission", "", "JPN-GI-PEROVSKITE"),
 (r"グリーンイノベーション基金.*wind", "Wind|Deployment", "rd_grant_mission", "", "JPN-GI-OFFSHORE-WIND"),
 (r"グリーンイノベーション基金.*(hydrogen|ammonia)", "Green Hydrogen|Deployment", "rd_grant_mission", "", "JPN-GI-HYDROGEN"),
 (r"グリーンイノベーション基金.*geothermal", "Geothermal|Deployment", "rd_grant_mission", "", ""),
 (r"グリーンイノベーション基金", "Industrial decarbonisation|All", "rd_grant_mission", "", ""),
 # Deployment grants (before the battery manufacturing rules: their programme names contain 蓄電池 and 装置).
 (r"water electrolyser", "Green Hydrogen|Deployment", "capital_grant", "", "JPN-GRID-STORAGE-SUBSIDY"),
 (r"系統用蓄電", "Batteries|Deployment", "capital_grant", "", "JPN-GRID-STORAGE-SUBSIDY"),
 # Battery supply-assurance plans and the FY2021 supplementary battery programme.
 (r"(蓄電池|LIB|battery).*(recycl|リサイクル)", "Batteries|Recovery:0.5;Batteries|Refining:0.5", "capital_grant", "battery", "JPN-ECONSEC-BATTERY"),
 (r"(蓄電池|batter).*(正極|cathode|anode|負極|graphite|活物質|active mat)", "Batteries|Refining", "capital_grant", "battery", "JPN-ECONSEC-BATTERY"),
 (r"(蓄電池|batter).*(cells|電池\b|リチウムイオン電池|automotive|stationary LIB)", "Batteries|Assembly", "capital_grant", "battery", "JPN-ECONSEC-BATTERY"),
 (r"(蓄電池|batter).*(separator|セパレータ|binder|バインダー|electrolyte|電解液|導電助剤|conductive|foil|case|pouch|solid electrolyte|materials|components)",
  "Batteries|Components", "capital_grant", "battery_components", "JPN-ECONSEC-BATTERY"),
 (r"(蓄電池|batter).*(equipment|装置|dry room)", "Batteries|Components", "capital_grant", "battery_components", "JPN-ECONSEC-BATTERY"),
 (r"蓄電池 供給確保計画|蓄電池の国内生産基盤", "Batteries|Components", "capital_grant", "battery_components", "JPN-ECONSEC-BATTERY"),
 # Magnets and rare earths.
 (r"永久磁石.*(recover|scrap|recycl)", "Electric Vehicles|Recovery:0.5;Wind|Recovery:0.5", "capital_grant", "rare_earth", "JPN-ECONSEC-MINERALS"),
 (r"永久磁石|permanent magnet", MAG, "capital_grant", "rare_earth", "JPN-ECONSEC-MINERALS"),
 (r"rare.?earth.*(refin|Dy|Tb)|refining \(rare earths\)", RE_REF, "capital_grant", "rare_earth", "JPN-ECONSEC-MINERALS"),
 (r"rare.?earth", RE_EXT, "capital_grant", "rare_earth", "JPN-JOGMEC-MINERALS"),
 # Other critical minerals.
 (r"Uranium enrichment", "Nuclear|Refining", "capital_grant", "", "JPN-NUCLEAR-FUEL"),
 (r"black.mass|Ni/Co.*recycl", "Batteries|Recovery:0.5;Batteries|Refining:0.5", "capital_grant", "battery", "JPN-ECONSEC-MINERALS"),
 (r"lithium|nickel|cobalt|Ni etc|nickel matte|fluorspar|vanadium|PGMs/nickel", "Batteries|Refining", "capital_grant", "", "JPN-ECONSEC-MINERALS"),
 (r"tungsten|WC |gallium|PGM", "Critical minerals (other)|Refining", "capital_grant", "", "JPN-ECONSEC-MINERALS"),
 (r"copper", "Electric Grid|Extraction", "capital_grant", "", "JPN-JOGMEC-MINERALS"),
 (r"aluminium", "Electric Grid|Refining", "capital_grant", "", ""),
 # GX supply chain manufacturing.
 (r"燃料電池|fuel cell", "Green Hydrogen|Components", "capital_grant", "", "JPN-GX-RE-SUPPLY-CHAIN"),
 (r"水電解(スタック|装置部素材|用電極)|electrolyser stack|CCM/MEA|Ir catalysts|イリジウム|電解セル|PEM水電解装置|manufacturing - hydrogen", "Green Hydrogen|Assembly",
  "capital_grant", "", "JPN-GX-RE-SUPPLY-CHAIN"),
 (r"ペロブスカイト|perovsk|タンデム|tandem", "Solar|Components:0.5;Solar|Assembly:0.5", "capital_grant", "", "JPN-GX-RE-SUPPLY-CHAIN"),
 (r"ナセル|nacelle", "Wind|Assembly", "capital_grant", "wind", "JPN-GX-RE-SUPPLY-CHAIN"),
 (r"浮体|floating|係留|mooring|タワー|tower", "Wind|Components", "capital_grant", "", "JPN-GX-RE-SUPPLY-CHAIN"),
 (r"HVDC", "Electric Grid|Components", "capital_grant", "", "JPN-GX-RE-SUPPLY-CHAIN"),
 # Steel, hydrogen contracts, tax credit.
 (r"green steel", "Industrial decarbonisation|All", "capital_grant", "", ""),
 (r"価格差に着目した支援|CfD", "Green Hydrogen|Deployment", "production_incentive", "", "JPN-H2-CFD"),
 (r"拠点整備|terminal", "Green Hydrogen|Deployment", "enabling_infrastructure", "", "JPN-H2-HUB-INFRA"),
 (r"戦略分野国内生産促進税制", "Electric Vehicles|Assembly:0.5;Industrial decarbonisation|All:0.5", "production_incentive", "ev", "JPN-STRATEGIC-PRODUCTION-TAX"),
 # Fossil fuels and other energy finance.
 (r"可燃性天然ガス|strategic surplus", "Gas|Deployment", "strategic_stockpile", "", "JPN-STRATEGIC-BUFFER-LNG"),
 (r"LNG imports|fuel procurement", "Gas|Deployment", "export_finance_promotion", "", "JPN-JOGMEC-UPSTREAM"),
 (r"LNG|natural gas|oil/gas", "Gas|Extraction", "export_finance_promotion", "", "JPN-JOGMEC-UPSTREAM"),
 (r"\boil\b", "Oil|Extraction", "export_finance_promotion", "", "JPN-JOGMEC-UPSTREAM"),
 (r"coking coal|coal", "Coal|Extraction", "export_finance_promotion", "", "JPN-JOGMEC-UPSTREAM"),
 (r"e-fuels|e-methanol|ammonia|hydrogen", "Green Hydrogen|Deployment", "export_finance_promotion", "", "JPN-JBIC-NEXI-ENERGY-EXPORTS"),
 (r"geothermal", "Geothermal|Deployment", "export_finance_promotion", "", "JPN-JOGMEC-GEOTHERMAL"),
 (r"offshore wind|onshore wind", "Wind|Deployment", "export_finance_promotion", "", "JPN-JBIC-NEXI-ENERGY-EXPORTS"),
 (r"solar PV \+ BESS", "Solar|Deployment:0.7;Batteries|Deployment:0.3", "export_finance_promotion", "", "JPN-JBIC-NEXI-ENERGY-EXPORTS"),
 (r"solar", "Solar|Deployment", "export_finance_promotion", "", "JPN-JBIC-NEXI-ENERGY-EXPORTS"),
]
# Subsidy ratios by agency x instrument (docs/jpn-subsidy-ledger-methodology.md, sec. 3).
def ratio(agency, instrument, notes):
    if instrument in ("grant", "tax_credit"): return 1.0, "Grant or tax benefit at full value (CEEPR)"
    if instrument == "production_payment": return 1.0, "Counted at amount paid (CEEPR); nil paid through 2025"
    if agency.startswith("JBIC"): return 0.0, ("JBIC main account: MOF policy-cost analysis shows new lending lowers policy cost (marginal subsidy about 0; "
                                               "0.2-0.8% of the book as sensitivity)")
    if agency.startswith("JOGMEC") and instrument == "equity":
        return 0.207, "JOGMEC gas equity: ex-post loss 80.2 / 387.0 (JPY bn) across six deals (MOF briefing 2026-11-17; verify); proxy for forgone return"
    if agency.startswith("JOGMEC") and instrument == "guarantee": return 0.01, "JOGMEC guarantee: no published ratio; 1% placeholder (verify)"
    return None, "missing"

out = []
for i, r in enumerate(rows):
    txt = " ".join([r["program"], r["technology_note"], r["stage_note"], r["project"]])
    hit = next((x for x in R if re.search(x[0], txt, re.I)), None)
    cells, arch, cim, pol = (hit[1], hit[2], hit[3], hit[4]) if hit else ("Unclassified|All", "capital_grant", "", "")
    agency, ins = r["agency"], r["instrument"]
    if ins in ("loan", "equity", "guarantee") and arch in ("capital_grant",):
        arch = {"loan": "concessional_loan", "equity": "public_equity", "guarantee": "loan_guarantee"}[ins]
    if ins == "loan" and arch == "export_finance_promotion" and r["foreign_asset"] != "TRUE": arch = "concessional_loan"
    rt, basis = ratio(agency, ins, r["notes"])
    counts = r["status"] in ("awarded", "binding")
    # Production contracts count at paid amounts; grants at the awarded maximum.
    amount = r["disbursed_amount"] if ins == "production_payment" else r["max_amount"]
    if ins == "production_payment" and not amount: amount = "0"
    # FY2021 supplementary battery programme: per-firm amounts were never published; the JPY 100bn budget (cap JPY 15bn a
    # firm) is split evenly over its 22 adoptees.
    if "蓄電池の国内生産基盤" in r["program"] and not (r["max_amount"] or "").strip():
        amount = str(100e9 / sum(1 for x in rows if "蓄電池の国内生産基盤" in x["program"]))
        basis = "Programme budget JPY 100bn split evenly over its adoptees (per-firm amounts unpublished; verify)"
    out.append({"record_id": f"JPN-{i:03d}", "agency": agency, "program": r["program"], "recipient": r["recipient"], "project": r["project"],
                "technology_note": r["technology_note"], "stage_note": r["stage_note"], "instrument": ins, "award_date": r["award_date"],
                "currency": r["currency"] or "JPY", "face_value": amount or "0", "max_amount": r["max_amount"], "disbursed_amount": r["disbursed_amount"],
                "status": r["status"], "counts": "TRUE" if counts else "FALSE", "foreign_asset": r["foreign_asset"] or "FALSE",
                "cells": cells, "archetype": arch, "cim_group": cim, "policy_id": pol,
                "subsidy_ratio": "" if rt is None else rt, "ratio_basis": basis, "source_url": r["source_url"], "notes": r["notes"]})

cols = list(out[0].keys())
with open(f"{out_dir}/awards.csv", "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=cols, lineterminator="\n"); w.writeheader(); w.writerows(out)
print(len(out), "awards;", sum(1 for x in out if x["cells"].startswith("Unclassified")), "unclassified;", sum(1 for x in out if x["counts"] == "TRUE"), "counted")
