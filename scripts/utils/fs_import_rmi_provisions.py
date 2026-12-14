"""config/federal_spending/legislation_provisions.csv from the RMI 2022 workbook "Federal Spending on Climate 1990-2029"
(sheet "2021-2022 Policies (RMI Analysis)"), with the mapping to NIPO technology x stage cells and instrument archetypes.
Usage: python -I scripts/utils/fs_import_rmi_provisions.py <rmi_workbook.xlsx> config/federal_spending/legislation_provisions.csv"""
import csv, sys, openpyxl

wb = openpyxl.load_workbook(sys.argv[1], read_only=True, data_only=True)
ws = [w for w in wb.worksheets if w.title.startswith("2021")][0]
rows = [r for r in list(ws.iter_rows(values_only=True))[1:] if r[0]]
assert len(rows) == 129, len(rows)

ARCH = {"Research Grant": "rd_grant_mission", "Public-Private Institution Grant": "rd_grant_mission", "Agency Funding": "government_procurement",
        "Project Grant": "capital_grant", "Direct Loans": "concessional_loan", "Project Matching Grant": "capital_grant",
        "Commercial Procurement Grant": "government_procurement", "Consumption Tax Credit": "investment_tax_credit",
        "Production Tax Credit": "production_incentive", "Residential Procurement": "capital_grant", "Federal Procurement": "government_procurement",
        "Investment Tax Credit": "investment_tax_credit", "Commercial Procurement": "government_procurement", "De-risking": "capital_grant",
        "Loan Guarantees": "loan_guarantee", None: "strategy_or_announcement"}
X = "Cross-cutting energy|All"
# row number (1-based in the sheet's data) -> (cells, archetype override or None, note)
M = {
 1: ("Basic science|All", None, ""), 2: ("Basic science|All", None, ""), 3: ("Fusion|All", None, ""), 4: ("Fusion|All", "demonstration_funding", ""),
 5: ("Basic science|All", None, ""), 6: (X, None, "NIST including Manufacturing USA."), 7: ("Basic science|All", None, ""), 8: (X, None, ""),
 9: (X, "supplier_development_cluster", "EDA regional technology hubs."), 10: (X, "supplier_development_cluster", ""), 11: (X, None, ""), 12: (X, None, ""),
 13: ("Industrial decarbonisation|All", None, ""), 14: (X, None, ""), 15: ("Buildings efficiency|All", None, ""),
 16: ("Electric Vehicles|Components:0.6;Batteries|Components:0.4", None, "EERE vehicle technologies; split assumed."),
 17: ("Industrial decarbonisation|All", None, ""), 18: ("Industrial decarbonisation|All", None, ""), 19: ("Industrial decarbonisation|All", None, ""),
 20: ("Solar|Components:0.35;Wind|Components:0.25;Geothermal|Deployment:0.2;Hydropower|All:0.2", None, "EERE renewable power; split assumed."),
 21: ("Electric Grid|Components:0.6;Batteries|Deployment:0.4", None, "Office of Electricity incl. storage; split assumed."),
 22: ("Electric Grid|Deployment", None, "Cybersecurity and energy security."), 23: ("Nuclear|Components:0.5;Nuclear|Refining:0.5", None, ""),
 24: ("Out of scope|All", None, "Environmental Management cleanup R&D."),
 25: ("Batteries|Refining:0.5;Electric Vehicles|Refining:0.5", None, "FECM manufacturing assumed to be critical minerals and materials; low confidence."),
 26: ("Green Hydrogen|Deployment", None, "FECM transport assumed hydrogen; low confidence."), 27: ("CCUS and carbon removal|All", None, ""), 28: (X, None, "ARPA-E."),
 29: ("Nuclear|Assembly", None, ""), 30: ("Transport (non-EV)|All", None, "CMAQ is broad."),
 31: ("Electric Vehicles|Deployment:0.9;Green Hydrogen|Deployment:0.1", None, ""), 32: ("Transport (non-EV)|All", None, ""),
 33: ("Electric Grid|Deployment", None, "Includes GRIP resilience and innovation grants."), 34: ("Electric Grid|Deployment", None, "Capacity contracts and loans."),
 35: ("Electric Grid|Deployment", None, ""),
 36: ("Batteries|Extraction:0.4;Electric Vehicles|Extraction:0.4;Electric Grid|Extraction:0.2", "public_data_information", "Earth MRI mapping."),
 37: ("Batteries|Extraction:0.4;Electric Vehicles|Extraction:0.4;Electric Grid|Extraction:0.2", "public_data_information", ""),
 38: ("Electric Vehicles|Refining:0.6;Wind|Refining:0.4", "demonstration_funding", "Rare-earth demonstration facility."),
 39: ("Batteries|Refining:0.5;Batteries|Components:0.3;Batteries|Assembly:0.2", None, "Battery materials processing and manufacturing grants."),
 40: ("Batteries|Recovery", None, ""),
 41: ("Solar|Assembly:0.25;Wind|Assembly:0.25;Batteries|Assembly:0.25;Electric Grid|Assembly:0.25", None, "Small and medium manufacturers in coal communities; split assumed."),
 42: ("Batteries|Extraction:0.5;Electric Vehicles|Refining:0.5", None, ""), 43: ("CCUS and carbon removal|All", None, ""), 44: ("CCUS and carbon removal|All", None, ""),
 45: ("CCUS and carbon removal|All", None, ""), 46: ("CCUS and carbon removal|All", None, ""), 47: ("CCUS and carbon removal|All", "demonstration_funding", "DAC hubs (OCED)."),
 48: ("Green Hydrogen|Components", None, ""),
 49: ("Green Hydrogen|Deployment:0.84;Green Hydrogen|Components:0.11;Green Hydrogen|Assembly:0.05", "demonstration_funding", "Hubs USD 8bn (OCED), electrolysis USD 1bn, manufacturing and recycling USD 0.5bn."),
 50: ("Nuclear|Deployment", "production_incentive", "Credits to keep existing reactors open."), 51: ("Hydropower|Deployment", None, ""),
 52: ("Solar|Deployment:0.5;Wind|Deployment:0.2;Geothermal|Deployment:0.1;Batteries|Deployment:0.2", "demonstration_funding", "Mine-land demonstrations (OCED)."),
 53: ("Buildings efficiency|Deployment", None, ""), 54: ("Industrial decarbonisation|All", None, ""), 55: ("Buildings efficiency|Deployment", None, ""),
 56: ("Buildings efficiency|Deployment", None, ""), 57: ("Buildings efficiency|Deployment", None, ""), 58: ("Buildings efficiency|Deployment", None, ""),
 59: ("Batteries|Deployment", "demonstration_funding", "OCED."), 60: ("Nuclear|Assembly:0.5;Nuclear|Deployment:0.5", "demonstration_funding", "ARDP (OCED)."),
 61: ("CCUS and carbon removal|All", "demonstration_funding", "OCED."), 62: ("CCUS and carbon removal|All", None, ""),
 63: ("Geothermal|Deployment:0.35;Wind|Deployment:0.3;Solar|Deployment:0.35", "demonstration_funding", "OCED."),
 64: ("Industrial decarbonisation|All", "demonstration_funding", "OCED."),
 65: ("Cross-cutting energy|All", "demonstration_funding", "Umbrella appropriation for OCED; overlaps rows 47, 49, 52, 59, 60, 61, 63 and 64, so it is not counted in totals."),
 66: ("Electric Vehicles|Deployment", None, "NEVI formula."), 67: ("Transport (non-EV)|All", None, ""), 68: ("Buildings efficiency|Deployment", None, "25C."),
 69: ("Solar|Deployment:0.8;Batteries|Deployment:0.15;Geothermal|Deployment:0.05", None, "25D; split assumed."), 70: ("Buildings efficiency|Deployment", "investment_tax_credit", "179D deduction."),
 71: ("Buildings efficiency|Deployment", None, "45L."), 72: ("Buildings efficiency|Deployment", None, "HUD Green and Resilient Retrofit."),
 73: ("Buildings efficiency|Deployment", None, "HOMES rebates."), 74: ("Buildings efficiency|Deployment", None, "HEEHRA rebates (heat pumps, electrification)."),
 75: ("Buildings efficiency|Deployment", "workforce_skills", "Contractor training."), 76: ("Buildings efficiency|Deployment", None, ""), 77: ("Buildings efficiency|Deployment", None, ""),
 78: ("Wind|Deployment:0.6;Solar|Deployment:0.3;Geothermal|Deployment:0.05;Hydropower|Deployment:0.05", None, "45 PTC; split assumed."),
 79: ("Solar|Deployment:0.7;Batteries|Deployment:0.2;Wind|Deployment:0.05;Geothermal|Deployment:0.05", None, "48 ITC; split assumed."),
 80: ("Solar|Deployment:0.9;Wind|Deployment:0.1", None, "48(e) low-income bonus."), 81: ("CCUS and carbon removal|All", None, "45Q."),
 82: ("Nuclear|Deployment", None, "45U."), 83: ("Bioenergy and fuels|All", "production_incentive", ""),
 84: ("Wind|Deployment:0.5;Solar|Deployment:0.3;Nuclear|Deployment:0.1;Geothermal|Deployment:0.05;Hydropower|Deployment:0.05", None, "45Y; split assumed."),
 85: ("Solar|Deployment:0.55;Batteries|Deployment:0.3;Wind|Deployment:0.1;Geothermal|Deployment:0.05", None, "48E; split assumed."),
 86: ("Solar|Deployment:0.5;Wind|Deployment:0.3;Batteries|Deployment:0.2", "investment_tax_credit", "MACRS cost recovery."),
 87: ("Solar|Deployment:0.6;Wind|Deployment:0.2;Batteries|Deployment:0.2", None, "USDA PACE loans."),
 88: ("Solar|Deployment:0.7;Batteries|Deployment:0.1;Wind|Deployment:0.1;Geothermal|Deployment:0.1", None, "REAP (RMI label mentions hydrogen; REAP is mostly solar)."),
 89: ("Bioenergy and fuels|Deployment:0.5;Geothermal|Deployment:0.5", None, "REAP underutilised technologies."),
 90: ("Solar|Deployment:0.4;Wind|Deployment:0.3;Batteries|Deployment:0.2;Electric Grid|Deployment:0.1", None, "USDA New ERA."),
 91: ("Solar|Deployment:0.2;Nuclear|Deployment:0.2;Electric Grid|Deployment:0.2;Batteries|Assembly:0.2;Green Hydrogen|Deployment:0.2", None, "LPO 1703 credit subsidy; split assumed."),
 92: ("Electric Grid|Deployment:0.4;Solar|Deployment:0.3;Batteries|Deployment:0.2;Nuclear|Deployment:0.1", "loan_guarantee", "LPO 1706 Energy Infrastructure Reinvestment."),
 93: ("Solar|Deployment", None, ""), 94: ("Electric Grid|Deployment", None, ""), 95: ("Electric Grid|Deployment", "permitting_reform", "Grants to siting authorities."),
 96: ("Electric Grid|Deployment:0.6;Wind|Deployment:0.4", "public_data_information", "Interregional and offshore wind transmission planning."),
 97: (X, None, ""), 98: (X, None, ""), 99: (X, None, ""), 100: (X, None, ""), 101: ("Nuclear|Refining", "government_procurement", "HALEU availability programme."),
 102: ("Wind|Deployment", "permitting_reform", "Offshore wind leasing."), 103: ("Oil|Extraction:0.5;Gas|Extraction:0.5", "permitting_reform", "Ties wind leasing to oil and gas lease sales."),
 104: ("Solar|Deployment:0.4;Buildings efficiency|Deployment:0.3;Electric Vehicles|Deployment:0.15;Batteries|Deployment:0.1;Electric Grid|Deployment:0.05", None, "GGRF incl. Solar for All USD 7bn; split assumed."),
 105: ("Green Hydrogen|Deployment", None, "45V."),
 106: ("Solar|Assembly:0.2;Wind|Assembly:0.15;Batteries|Assembly:0.2;Electric Vehicles|Assembly:0.15;Electric Grid|Assembly:0.1;Batteries|Refining:0.1;Industrial decarbonisation|All:0.1", None, "48C; split assumed (allocation rounds can replace it)."),
 107: ("Solar|Components:0.25;Solar|Assembly:0.1;Batteries|Components:0.3;Batteries|Assembly:0.15;Wind|Components:0.05;Wind|Assembly:0.05;Batteries|Refining:0.05;Electric Vehicles|Refining:0.05", "production_incentive", "45X is a production credit (RMI coded it as an investment credit); split assumed."),
 108: ("Electric Grid|Assembly:0.4;Solar|Components:0.2;Green Hydrogen|Assembly:0.1;Buildings efficiency|All:0.3", "capital_grant", "DPA heat pumps, transformers, solar, electrolysers."),
 109: ("Electric Vehicles|Assembly:0.6;Batteries|Assembly:0.4", None, "ATVM credit subsidy."), 110: ("Electric Vehicles|Assembly", None, "Domestic manufacturing conversion grants."),
 111: ("Industrial decarbonisation|All", None, "Advanced Industrial Facilities Deployment."),
 112: ("Industrial decarbonisation|All", None, ""), 113: ("Industrial decarbonisation|All", None, ""), 114: ("Industrial decarbonisation|All", None, ""),
 115: ("Industrial decarbonisation|All", "public_data_information", ""), 116: ("Industrial decarbonisation|All", "standards_certification_testing", ""),
 117: ("Bioenergy and fuels|All", None, ""), 118: ("Bioenergy and fuels|All", None, ""), 119: ("Electric Vehicles|Deployment", None, "30D."),
 120: ("Electric Vehicles|Deployment", None, "25E."), 121: ("Electric Vehicles|Deployment", None, "45W."),
 122: ("Electric Vehicles|Deployment:0.9;Green Hydrogen|Deployment:0.1", None, "30C."), 123: ("Bioenergy and fuels|All", None, "45Z."),
 124: ("Bioenergy and fuels|All", None, ""), 125: ("Electric Vehicles|Deployment", None, ""), 126: ("Electric Vehicles|Deployment:0.5;Transport (non-EV)|All:0.5", None, ""),
 127: ("Transport (non-EV)|All", None, ""), 128: ("Electric Vehicles|Deployment", None, "USPS EVs and chargers."), 129: ("Bioenergy and fuels|All", None, ""),
}
assert set(M) == set(range(1, 130))
LEG = {"CHIPS and Science Act": "CHIPS", "Infrastructure Investment and Jobs Act": "IIJA", "Inflation Reduction Act": "IRA"}
TAXI = {"Consumption Tax Credit", "Production Tax Credit", "Investment Tax Credit"}
out = []
for i, r in enumerate(rows, 1):
    cells, arch, note = M[i]
    for part in cells.split(";"):
        cell = part.split(":")[0]
        assert "|" in cell, (i, cell)
    s = sum(float(p.split(":")[1]) if ":" in p else 1.0 for p in cells.split(";"))
    assert abs(s - 1) < 1e-9, (i, s)
    leg = LEG[r[1]]
    tax = (r[9] in TAXI) or ("Tax" in str(r[2]) and leg == "IRA" and i in (70, 86))
    basis = "authorization" if leg == "CHIPS" else ("tax_expenditure_estimate" if tax else "appropriation")
    clean = lambda v: " ".join(str(v or "").replace(" ", " ").replace("�", "").split())
    out.append({"provision_id": f"RMI22-{i:03d}", "legislation": leg, "section": clean(r[3]), "title": clean(r[2]),
                "amount_usd": f"{float(r[4] or 0):.0f}", "amount_basis": basis,
                "counted_in_total": "FALSE" if i == 65 else "TRUE",
                "rmi_sector": r[0], "rmi_funding_category": r[6] or "", "rmi_innovation_stage": r[7] or "", "rmi_push_pull": r[8] or "",
                "rmi_instrument": r[9] or "", "archetype": arch or ARCH[r[9]], "cells": cells, "notes": note})
cols = list(out[0].keys())
with open(sys.argv[2], "w", encoding="utf-8", newline="") as f:
    w = csv.DictWriter(f, fieldnames=cols, lineterminator="\n"); w.writeheader(); w.writerows(out)
import collections
c = collections.Counter((o["legislation"], o["amount_basis"]) for o in out)
t = collections.defaultdict(float)
for o in out:
    if o["counted_in_total"] == "TRUE": t[(o["legislation"], o["amount_basis"])] += float(o["amount_usd"])
for k in sorted(c): print(k, c[k], round(t[k] / 1e9, 1))
