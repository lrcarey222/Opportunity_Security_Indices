"""config/federal_spending/program_map.csv: federal account x program-activity regex -> cells, archetype, scope, ips links.
Scope: in = one of the 11 headline technologies; adjacent = clean-energy but outside them (buildings efficiency, CCUS,
industrial decarbonisation, bioenergy, hydropower, fusion, cross-cutting energy RD&D, basic energy science); out = not
energy industrial policy (defence, cleanup, other science, regulators, power-marketing operations funded by ratepayers).
defc_regex (optional) limits a row to lines whose disaster emergency fund code matches, e.g. ^(Z|1)$ for IIJA money.
Usage: python -I scripts/utils/fs_config/gen_program_map.py config/federal_spending/program_map.csv
         scripts/utils/fs_config/pm_epa_usda.py scripts/utils/fs_config/pm_other_agencies.py"""
import csv, sys, runpy

R = []
def m(acct, pa, cells, arch, stage, scope, conf="medium", ips="", by_family="", support="", note="", defc=""):
    R.append([acct, pa, cells, arch, by_family, stage, scope, conf, ips, support, note, defc])

X = "Cross-cutting energy|All"
# ---------------------------------------------------------------- DOE (089)
for a in ("089-0240", "089-0309", "089-0314", "089-0313", "089-0243", "089-0251", "089-5231", "089-0315", "089-0244", "089-0242", "089-0249"):
    m(a, ".*", "Out of scope|All", "out_of_scope", "", "out", "high", note="NNSA, defence and environmental cleanup.")
m("089-0222", "BASIC ENERGY SCIENCES", "Basic science|All", "rd_grant_mission", "Research", "adjacent", "high")
m("089-0222", "FUSION", "Fusion|All", "rd_grant_mission", "Research", "adjacent", "high")
m("089-0222", ".*", "Basic science|All", "rd_grant_mission", "Research", "out", "high", note="High-energy and nuclear physics, computing, biology; not energy technology.")
E = "089-0321"
m(E, "SOLAR", "Solar|Components:0.5;Solar|Assembly:0.2;Solar|Deployment:0.3", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-SETO-RDD")
m(E, "WIND ENERGY", "Wind|Components:0.5;Wind|Deployment:0.5", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-WIND-RDD")
m(E, "GEOTHERMAL", "Geothermal|Extraction:0.5;Geothermal|Deployment:0.5", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-GTO-RDD")
m(E, "HYDROGEN", "Green Hydrogen|Components:0.6;Green Hydrogen|Deployment:0.4", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-H2-RDD")
m(E, "VEHICLE TECHNOLOGIES", "Batteries|Components:0.45;Electric Vehicles|Components:0.35;Electric Vehicles|Deployment:0.2", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-VTO-RDD")
m(E, "MANUFACTURING AND ENERGY SUPPLY CHAINS", "Batteries|Refining:0.4;Batteries|Components:0.25;Batteries|Assembly:0.15;Electric Vehicles|Assembly:0.1;Electric Grid|Assembly:0.1",
  "capital_grant", "Early Adopters", "in", ips="US-BIL-BATTERY-GRANTS;US-DOE-EV-MFG-GRANTS;US-DOE-MFG-GRANTS-OTHER", note="MESC: IIJA battery materials and manufacturing (40207-40209), IRA domestic manufacturing conversion (50143).")
m(E, "INFRASTRUCTURE INVESTMENT AND JOB", "Batteries|Refining:0.35;Batteries|Components:0.2;Buildings efficiency|Deployment:0.25;Green Hydrogen|Components:0.1;Cross-cutting energy|All:0.1",
  "capital_grant", "Early Adopters", "in", "low", ips="US-BIL-BATTERY-GRANTS", note="IIJA lump in EERE before MESC had its own activity; mix assumed (battery 40207, EECBG, electrolysis); split with award data.")
m(E, "STATE AND COMMUNITY|WEATHERIZATION|FEDERAL ENERGY MANAGEMENT|BUILDING TECHNOLOGIES", "Buildings efficiency|Deployment", "capital_grant", "System Integration", "adjacent", "high",
  by_family="rd_contract=rd_grant_mission;laboratory_operations=rd_grant_mission", note="IRA home rebates (50121-50123), SEP, weatherization, EECBG, building codes.")
m(E, "WATER POWER", "Hydropower|All", "rd_grant_mission", "Applied Innovation", "adjacent", "high")
m(E, "BIOENERGY", "Bioenergy and fuels|All", "rd_grant_mission", "Applied Innovation", "adjacent", "high")
m(E, "ADVANCED MANUFACTURING|ADVANCED MATERIALS AND MANUFACTURING|INDUSTRIAL EFFICIENCY", "Industrial decarbonisation|All", "rd_grant_mission", "Applied Innovation", "adjacent")
m(E, "GRID OPERATIONS|RENEWABLE ENERGY INTEGRATION", "Electric Grid|Components", "rd_grant_mission", "Applied Innovation", "in")
m(E, ".*", X, "rd_grant_mission", "Applied Innovation", "adjacent", note="Program direction, facilities (NREL), strategic programmes.")
for a in ("089-4045", "089-5068", "089-0303", "089-0302", "089-4452", "089-5178", "089-0304", "089-5649", "089-5653", "089-5069", "089-5105"):
    m(a, ".*", "Out of scope|All", "out_of_scope", "", "out", "high", note="Power marketing administration operations financed by power sales.")
m("089-4404", ".*", "Electric Grid|Deployment", "concessional_loan", "System Integration", "in", note="WAPA Transmission Infrastructure Program borrowing authority.")
N = "089-0319"
m(N, "HALEU|INFLATION REDUCTION", "Nuclear|Refining", "government_procurement", "Early Adopters", "in", "high", ips="US-DOE-LEU-HALEU")
m(N, "ADVANCED REACTORS? DEMONSTRATION", "Nuclear|Assembly:0.5;Nuclear|Deployment:0.5", "demonstration_funding", "Applied Innovation", "in", "high", ips="US-DOE-ARDP")
m(N, "FUEL CYCLE", "Nuclear|Refining:0.6;Nuclear|Recovery:0.4", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-NUCLEAR-RDD")
m(N, "REACTOR CONCEPTS", "Nuclear|Assembly", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-NUCLEAR-RDD;US-DOE-GEN3-SMR")
m(N, "ENABLING|NEET|NEUP", "Nuclear|Components", "rd_grant_mission", "Research", "in", ips="US-DOE-NUCLEAR-RDD")
m(N, "NAVAL|INTERNATIONAL", "Out of scope|All", "out_of_scope", "", "out", "high")
m(N, ".*", "Nuclear|All", "rd_grant_mission", "Research", "in", note="Idaho and Oak Ridge facilities, security, programme direction.")
O = "089-2297"
m(O, "ADVANCED INDUSTRIAL FACILITIES|INDUSTRIAL EMISSION", "Industrial decarbonisation|All", "demonstration_funding", "Early Adopters", "adjacent", "high")
m(O, "UPGRADING OUR ELECTRIC GRID", "Electric Grid|Deployment", "capital_grant", "System Integration", "in", "high", ips="US-GRIP", note="GRIP (IIJA 40101, 40103, 40107).")
m(O, "ADVANCED REACTOR", "Nuclear|Assembly:0.5;Nuclear|Deployment:0.5", "demonstration_funding", "Applied Innovation", "in", "high", ips="US-DOE-ARDP")
m(O, "RURAL AND REMOTE", "Solar|Deployment:0.5;Batteries|Deployment:0.3;Electric Grid|Deployment:0.2", "capital_grant", "System Integration", "in", "low")
m(O, "MINE LAND", "Solar|Deployment:0.5;Wind|Deployment:0.2;Geothermal|Deployment:0.1;Batteries|Deployment:0.2", "demonstration_funding", "Applied Innovation", "in", "low")
m(O, "CARBON CAPTURE|DIRECT AIR", "CCUS and carbon removal|All", "demonstration_funding", "Applied Innovation", "adjacent", "high")
m(O, "STORAGE|LONG-DURATION", "Batteries|Deployment", "demonstration_funding", "Applied Innovation", "in", "high", ips="US-DOE-STORAGE-RDD")
m(O, "HYDROGEN", "Green Hydrogen|Deployment", "demonstration_funding", "Applied Innovation", "in", "high", ips="US-H2HUBS")
m(O, ".*", X, "demonstration_funding", "Applied Innovation", "adjacent", note="Programme direction and base programme.")
F = "089-0213"
m(F, "CRITICAL MINERALS|CARBON ORE|RARE EARTH", "Batteries|Refining:0.35;Electric Vehicles|Refining:0.35;Batteries|Extraction:0.15;Electric Vehicles|Extraction:0.15", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-REE-GRANTS;US-DOE-COAL-BYPRODUCT-MINERALS")
m(F, "CARBON CAPTURE|CARBON STORAGE|CCUS|CARBON DIOXIDE REMOVAL|CARBON UTILIZATION", "CCUS and carbon removal|All", "rd_grant_mission", "Applied Innovation", "adjacent", "high")
m(F, "NATURAL GAS|UNCONVENTIONAL|METHANE", "Gas|Extraction:0.6;Gas|Deployment:0.4", "rd_grant_mission", "Applied Innovation", "in")
m(F, "ADVANCED ENERGY SYSTEMS|STEP|SUPERCRITICAL|HYDROGEN", "Gas|Deployment:0.4;Coal|Deployment:0.3;Green Hydrogen|Deployment:0.3", "rd_grant_mission", "Applied Innovation", "in", "low")
m(F, ".*", "Coal|All:0.3;Gas|All:0.3;CCUS and carbon removal|All:0.4", "rd_grant_mission", "Applied Innovation", "adjacent", "low", note="NETL programme direction and cross-cutting research.")
L = "089-0318"
m(L, "ENERGY STORAGE", "Batteries|Deployment:0.6;Batteries|Components:0.4", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-STORAGE-RDD")
m(L, "TRANSFORMER", "Electric Grid|Components", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-GRID-RDD")
m(L, "INFRASTRUCTURE|INVESTMENT AND JOBS", "Electric Grid|Deployment", "capital_grant", "System Integration", "in", ips="US-GRIP", note="IIJA grid resilience formula grants (40101(d)).")
m(L, "INFLATION REDUCTION", "Electric Grid|Deployment", "concessional_loan", "System Integration", "in", ips="US-FED-TRANSMISSION-LOANS;US-FED-TRANSMISSION-SITING;US-IRA-TRANSMISSION-PLANNING",
  by_family="grant_or_subsidy=capital_grant", note="IRA 50151-50153: transmission loans, siting grants, planning.")
m(L, "DISASTER", "Electric Grid|Deployment", "capital_grant", "System Integration", "in", note="Puerto Rico and disaster grid rebuilding.")
m(L, ".*", "Electric Grid|Components:0.5;Electric Grid|Deployment:0.5", "rd_grant_mission", "Applied Innovation", "in", ips="US-DOE-GRID-RDD")
m("089-2250", ".*", "Electric Grid|Deployment", "rd_grant_mission", "Applied Innovation", "in", note="CESER grid security.")
m("089-0337", ".*", X, "rd_grant_mission", "Applied Innovation", "adjacent", ips="US-ARPAE-HVDC", note="ARPA-E; projects span technologies (award data can split).")
for a in ("089-0228", "089-0236", "089-0216", "089-0212", "089-4180", "089-5530", "089-8576", "089-4563", "089-8575", "089-0320"):
    m(a, ".*", "Out of scope|All", "out_of_scope", "", "out", "high", note="Departmental administration, inspector general, statistics, regulator, isotopes, working funds.")
for a in ("089-0218", "089-0233", "089-5615"):
    m(a, ".*", "Oil|Extraction:0.7;Oil|Refining:0.3", "strategic_stockpile", "Market Expansion", "in", ips="US-SPR-REFILL", note="Strategic Petroleum Reserve.")
m("089-5369", ".*", "Oil|Refining", "strategic_stockpile", "Market Expansion", "in", note="Northeast Home Heating Oil Reserve.")
m("089-0219", ".*", "Oil|Extraction", "public_equity", "Market Expansion", "in", "low", note="Naval Petroleum Reserve operations.")
for a in ("089-0322", "089-0323"):
    m(a, "ADMINISTRATIVE", "Electric Vehicles|Assembly:0.5;Batteries|Assembly:0.3;Batteries|Refining:0.2", "concessional_loan", "Early Adopters", "in", support="FALSE")
    m(a, ".*", "Electric Vehicles|Assembly:0.5;Batteries|Assembly:0.3;Batteries|Refining:0.2", "concessional_loan", "Early Adopters", "in", "low", ips="US-DOE-LOANS-EV;US-DOE-LOANS-BATT",
      note="ATVM credit subsidy cost and re-estimates (face value is not in USAspending account data).")
for a in ("089-0208", "089-0209"):
    m(a, "ADMINISTRATIVE", "Nuclear|Deployment:0.35;Solar|Deployment:0.15;Electric Grid|Deployment:0.15;Batteries|Assembly:0.15;Green Hydrogen|Deployment:0.1;Geothermal|Deployment:0.05;Wind|Deployment:0.05",
      "loan_guarantee", "System Integration", "in", support="FALSE")
    m(a, ".*", "Nuclear|Deployment:0.35;Solar|Deployment:0.15;Electric Grid|Deployment:0.15;Batteries|Assembly:0.15;Green Hydrogen|Deployment:0.1;Geothermal|Deployment:0.05;Wind|Deployment:0.05",
      "loan_guarantee", "System Integration", "in", "low", ips="US-DOE-LPO-NUCLEAR;US-DOE-LPO-SOLAR;US-DOE-LPO-H2;US-DOE-LOANS-BATT", note="LPO Title 17 (1703 and IRA 1706) credit subsidy; split assumed.")
m("089-0350", ".*", "Solar|Deployment", "loan_guarantee", "System Integration", "in", "low", ips="US-RURAL-TRIBAL-ENERGY-FINANCE")
m("089-2300", ".*", "CCUS and carbon removal|All", "concessional_loan", "System Integration", "adjacent", "high", note="CIFIA.")
m("089-4380", ".*", "Electric Grid|Deployment", "long_term_offtake", "System Integration", "in", "high", ips="US-TFP", note="Transmission Facilitation Program capacity contracts.")
m("089-2301", ".*", "Electric Grid|Deployment", "capital_grant", "System Integration", "in", ips="US-GRIP;US-FED-TRANSMISSION-SITING", note="Grid Deployment Office.")
m("089-2304", ".*", X, "permitting_reform", "System Integration", "adjacent", note="IRA environmental review funds.")
m("089-2305", ".*", X, "capital_grant", "System Integration", "adjacent", "low", note="Congressionally directed energy projects.")
m("089-0342", ".*", "Solar|Deployment:0.6;Batteries|Deployment:0.2;Electric Grid|Deployment:0.2", "capital_grant", "System Integration", "in", "low", ips="US-RURAL-TRIBAL-ENERGY-FINANCE")
m("089-0346", ".*", X, "rd_grant_mission", "Applied Innovation", "adjacent")
m("089-2298", ".*", X, "rd_grant_mission", "Applied Innovation", "adjacent")
m("089-0360", ".*", "Electric Grid|Assembly:0.4;Solar|Components:0.2;Green Hydrogen|Assembly:0.1;Buildings efficiency|All:0.3", "capital_grant", "Early Adopters", "in", "low", ips="US-DPA-DETERMINATIONS", note="IRA 30001 DPA (heat pumps, transformers, solar, electrolysers).")
m("089-5227", ".*", "Nuclear|Recovery", "enabling_infrastructure", "Market Expansion", "in", note="Nuclear waste disposal and interim storage.")
m("089-4397", ".*", X, "capital_grant", "", "adjacent", "low", note="American Energy Independence Fund (2025); purpose to be checked.")
for a in ("089-0215", "089-0224", "089-0235", "089-5523"):
    m(a, ".*", X, "rd_grant_mission", "Applied Innovation", "adjacent", "low", note="Legacy accounts.")

for extra in sys.argv[2:]:
    for row in runpy.run_path(extra)["ROWS"]:
        # extra rows: acct, pa, cells, arch, stage, scope, conf, ips, by_family, support, note[, defc_regex]
        R.append([row[0], row[1], row[2], row[3], row[8], row[4], row[5], row[6], row[7], row[9], row[10], row[11] if len(row) > 11 else ""])

with open(sys.argv[1], "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["map_id", "federal_account", "pa_regex", "cells", "archetype", "archetype_by_family", "innovation_stage", "scope", "confidence", "ips_records", "support_override", "note", "defc_regex"])
    for i, r in enumerate(R, 1):
        w.writerow([f"PM{i:04d}"] + r)
print(len(R), "map rows")
