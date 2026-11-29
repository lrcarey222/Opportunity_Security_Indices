"""config/federal_spending/award_rules.csv (technology rules for award-level data) and award_programs.csv (programme and
legislation by loan number / description). First match by priority; field = recipient | description | cfda.
Usage: python -I scripts/utils/fs_config/gen_award_rules.py config/federal_spending
         scripts/utils/fs_config/rules_exim.py scripts/utils/fs_config/rules_dot.py scripts/utils/fs_config/rules_epa_usda.py
Extra rule rows: field, regex, cells, archetype, scope, confidence, ips, note[, cfda_filter]."""
import csv, sys, os, runpy
d = sys.argv[1]
R = []
def r(field, regex, cells, arch, scope="in", conf="medium", ips="", note=""):
    R.append([field, regex, cells, arch, scope, conf, ips, note])

LG, DL = "loan_guarantee", "concessional_loan"
# ---- DOE Loan Programs Office and ATVM (all assistance listing 81.126) ----
r("recipient", r"GEORGIA POWER COMPANY$|OGLETHORPE POWER|MEAG POWER", "Nuclear|Deployment", LG, ips="US-DOE-LPO-NUCLEAR", conf="high", note="Vogtle 3 and 4 (2014, 2019 loans); the 2026 Georgia Power loan is matched first below.")
r("description", r"EIR0045|EIR0044", "Electric Grid|Deployment:0.4;Gas|Deployment:0.3;Nuclear|Deployment:0.3", DL, conf="low", note="Southern Company (Georgia Power, Alabama Power) 2026 Energy Dominance Financing loans; uses to verify.")
r("recipient", r"HOLTEC PALISADES|SHINE TECHNOLOGIES", "Nuclear|Deployment", DL, ips="US-DOE-LPO-NUCLEAR", conf="high", note="Palisades restart; SHINE (isotopes and recycling) low confidence.")
r("recipient", r"BLUEOVAL SK|STARPLUS ENERGY|ULTIUM CELLS|KOREPLEX|AMERICAN BATTERY SOLUTIONS|EOS ENERGY|ESM ATLIS", "Batteries|Assembly", DL, ips="US-DOE-LOANS-BATT", conf="high", note="Battery cell and pack plants.")
r("recipient", r"REDWOOD BATTERY|LI-CYCLE", "Batteries|Recovery:0.5;Batteries|Refining:0.5", DL, ips="US-DOE-LOANS-BATT", conf="high", note="Battery recycling and cathode materials.")
r("recipient", r"LITHIUM NEVADA|IONEER", "Batteries|Extraction:0.5;Batteries|Refining:0.5", DL, ips="US-DOE-LOANS-BATT", conf="high", note="Lithium mines with on-site processing (Thacker Pass, Rhyolite Ridge).")
r("recipient", r"SYRAH|NOVONIX", "Batteries|Refining", DL, ips="US-DOE-LOANS-BATT", conf="high", note="Graphite anode material.")
r("recipient", r"ENTEK|ASPEN AEROGELS", "Batteries|Components", DL, ips="US-DOE-LOANS-BATT", conf="high", note="Separators, thermal barriers.")
r("recipient", r"RIVIAN|NISSAN|FORD MOTOR|TESLA|FISKER", "Electric Vehicles|Assembly", DL, ips="US-DOE-LOANS-EV", conf="high", note="ATVM vehicle plants (2009-11 loans financed fuel-efficient vehicles generally).")
r("recipient", r"CELLINK|SK SILTRON|SEVERSTAL|ARCONIC", "Electric Vehicles|Components", DL, ips="US-DOE-LOANS-EV", conf="medium", note="Wiring, SiC wafers, lightweight metals for vehicles.")
r("recipient", r"HANWHA Q CELLS|CUBICPV", "Solar|Refining:0.5;Solar|Components:0.5", DL, ips="US-DOE-LPO-SOLAR", conf="high", note="Ingot, wafer and cell plants.")
r("recipient", r"ABOUND SOLAR|SOLOPOWER", "Solar|Assembly", LG, ips="US-DOE-LPO-SOLAR", conf="high", note="Thin-film module plants (2010-11).")
r("recipient", r"NEWTON SOLAR BESS|AMANECER", "Solar|Deployment:0.6;Batteries|Deployment:0.4", DL, conf="medium", note="Solar plus storage.")
r("recipient", r"SOLAR|SUNWEALTH|SUNLIGHT|SUNNOVA|PROSUN|AGUA CALIENTE|GENESIS|MESQUITE|HIGH PLAINS RANCH|KEPCO|FOTOWATIO|YABUCOA|SOLAR PARTNERS|TONOPAH", "Solar|Deployment", LG, ips="US-DOE-LPO-SOLAR", conf="high", note="Utility, CSP and distributed solar projects.")
r("recipient", r"CAITHNESS|RECORD HILL|GRANITE RELIABLE|FIRST WIND", "Wind|Deployment", LG, conf="high")
r("recipient", r"OFC 2|USG OREGON", "Geothermal|Deployment", LG, conf="high")
r("recipient", r"GRAIN BELT|GREAT BASIN TRANSMISSION|AEP TRANSMISSION|JERSEY CENTRAL|PACIFICORP|AEP TEXAS", "Electric Grid|Deployment", DL, ips="US-FED-TRANSMISSION-LOANS", conf="medium", note="Transmission and grid loans (Grain Belt carries Kansas wind).")
r("recipient", r"PACIFIC GAS AND ELECTRIC", "Electric Grid|Deployment:0.6;Batteries|Deployment:0.2;Hydropower|Deployment:0.2", DL, conf="low", note="PG&E 1706 loan: hydropower, grid, virtual power plants (verify).")
r("recipient", r"DTE ELECTRIC|CONSUMERS ENERGY", "Solar|Deployment:0.4;Wind|Deployment:0.35;Batteries|Deployment:0.25", DL, conf="low", note="1706 utility clean-generation loans (verify).")
r("recipient", r"WISCONSIN ELECTRIC|WISCONSIN POWER", "Solar|Deployment:0.5;Batteries|Deployment:0.3;Wind|Deployment:0.2", DL, conf="low", note="1706 utility loans (verify).")
r("recipient", r"ARIZONA PUBLIC SERVICE", "Electric Grid|Deployment:0.5;Solar|Deployment:0.3;Batteries|Deployment:0.2", DL, conf="low", note="1706 loan (verify).")
r("recipient", r"DTE GAS", "Gas|Deployment", DL, conf="medium", note="Gas main replacement (methane reduction).")
r("recipient", r"CLEAN FLEXIBLE ENERGY|CONVERGENT|GEM A-CAES|AES ES WESTOVER|STEPHENTOWN|ICEBRICK", "Batteries|Deployment", DL, ips="US-DOE-STORAGE-RDD", conf="medium", note="Storage (battery, compressed air, flywheel, thermal).")
r("recipient", r"PLUG POWER|ADVANCED CLEAN ENERGY STORAGE", "Green Hydrogen|Deployment", DL, ips="US-DOE-LPO-H2", conf="high")
r("recipient", r"EVGO|ZUM ENERGY", "Electric Vehicles|Deployment", DL, conf="high", note="Chargers; school-bus electrification.")
r("recipient", r"MONTANA RENEWABLES|GEVO|POET|ABENGOA", "Bioenergy and fuels|All", DL, "adjacent", "high")
r("recipient", r"BIOFORGE", "Industrial decarbonisation|All", DL, "adjacent", "high", note="Solugen bio-based chemicals.")
r("recipient", r"LONGPATH", "Gas|Extraction", DL, "in", "low", note="Methane-monitoring network (verify).")
r("recipient", r"U\.S\. BANK", "Solar|Deployment:0.5;Batteries|Deployment:0.5", LG, conf="low", ips="US-RURAL-TRIBAL-ENERGY-FINANCE", note="Tribal Energy Loan Guarantee (TE1005).")
r("recipient", r"MICHIGAN POTASH", "Out of scope|All", DL, "out", "high", note="Fertiliser.")
r("cfda", r"^81\.126", "Unclassified|All", LG, "in", "low", note="LPO / ATVM loan not matched by recipient (ANDP Holdco 2026 commitments, IRG Erie): to classify.")

N_DOE = len(R)
for extra in sys.argv[2:]:
    for row in runpy.run_path(extra)["ROWS"]:
        R.append(row)

with open(os.path.join(d, "award_rules.csv"), "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n")
    w.writerow(["priority", "cfda_filter", "field", "regex", "cells", "archetype", "scope", "confidence", "ips_records", "note"])
    for i, row in enumerate(R, 1):
        flt = r"^81\.126" if i <= N_DOE else (r"^31\." if "PROJECT VAULT" in row[1] or "PERPETUA" in row[1] or "ANADARKO" in row[1] else "")
        if len(row) > 8:   # optional 9th element: the rule's own assistance-listing filter
            flt, row = row[8], row[:8]
        w.writerow([i, flt] + row)

P = [  # programme and legislation
 ("description", r"\bEIR0", "LPO 1706 Energy Infrastructure Reinvestment (IRA; Energy Dominance Financing from 2025)", "IRA"),
 ("recipient", r"FORD MOTOR|NISSAN|TESLA|FISKER|VEHICLE PRODUCTION GROUP", "ATVM", "Base"),
 ("description", r"\bA10[0-9]{2}|\bLOAN A1|ATVM", "ATVM", "Base"),
 ("description", r"\bTE10", "Tribal Energy Loan Guarantee", "Base"),
 ("description", r"TAS::89 4455|TAS::89 4589|LOAN NUMBER 1[0-2][0-9]{2}\b|\b10[0-9]{2}\b", "LPO 1703 / 1705 (pre-2021 commitments)", "Base"),
 ("cfda", r"^81\.126", "LPO Title 17 (1703 / 1705)", "Base"),
]
with open(os.path.join(d, "award_programs.csv"), "w", encoding="utf-8", newline="") as f:
    w = csv.writer(f, lineterminator="\n"); w.writerow(["priority", "cfda_filter", "field", "regex", "program", "legislation"])
    for i, p in enumerate(P, 1): w.writerow([i, "^81[.]126"] + list(p))   # all current programme rules are DOE loan rules
print(len(R), "award rules;", len(P), "programme rules")
