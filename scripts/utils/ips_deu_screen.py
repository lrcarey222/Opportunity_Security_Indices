"""Germany set: screen the Germany GTA NIPO measures (98 linked to the 11 technologies in the October 2026 extract), the
IEA PAMS candidates for Germany (84), and the EU-level candidates (scripts/utils/ips_eu_screen.py) into programme records
of data/reference/industrial_policy/deu/records.yml or exclusions with a reason.

Usage: python scripts/utils/ips_deu_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen
from ips_eu_screen import eu_nipo, eu_pams

nipo = Screen()
nipo.fold("DEU-SIEMENS-ENERGY-GUARANTEE", [129820, 159112])
nipo.fold("DEU-EXPORT-CREDIT-ENERGY", [140348, 140349, 134796, 139443, 139325, 111912, 137265, 136555, 143737, 139970, 141132, 129207, 122824,
                                       121841, 121115, 122825, 152584, 120374, 152588, 138471, 148949, 159865, 152913, 152915, 159871, 121116,
                                       121117, 121119, 100314, 101176, 157482, 146855, 145502, 119751, 108162, 134512])
nipo.fold("EU-EIB-CLEAN-ENERGY", [132052, 143671, 116156, 116083, 116134, 109900, 109902, 140889])
nipo.fold("DEU-VULCAN-LITHIUM", [147813, 147892])
nipo.fold("DEU-COAL-REGIONS", [151587, 151588, 151589, 151590])
nipo.excl("Northvolt Heide gigafactory paused after Northvolt's 2025 bankruptcy (verify)", [119924, 131846, 102236])
nipo.excl("Semiconductor, chips, lithography, wafer or dual-use measure", [157466, 157467, 157462, 157463, 155574, 157460, 157461, 151283, 156702,
          115979, 155310, 137386, 120588, 143175, 116052, 107380, 140193, 63170])
nipo.excl("Not one of the 11 technologies (synthetic fuels, chemicals, aircraft, fusion, shipbuilding and cruise ships, industrial decarbonisation "
          "grants, industrial gases, trucks, air separation, tunnel boring, chemical plant exports)", [141351, 140095, 135395, 159189, 114366, 139637,
          139638, 139639, 139641, 151599, 151600, 151711, 151712, 138478, 13266, 139317, 130107, 130108, 134862, 134798, 143744, 149951, 159873, 159884])
nipo.excl("EIB intermediated SME loan programme; not specific to these cells", [151952])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("DEU-UNIPER-RESCUE", [106598, 116710])
nipo.fold("DEU-EV-CHARGING", [121985])
nipo.fold("DEU-EXPORT-CREDIT-ENERGY", [161468, 149949, 162429, 156873, 140435, 136554, 149947, 101825])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [154258])
nipo.excl("Outside these cells (semiconductor equipment, district heating, polyamide plant, tunnel boring machine, investment screening)",
          [162723, 161277, 109289, 161475, 143183, 138306])

pams = Screen()
pams.fold("DEU-EEG", [9851, 9172, 3697, 5861, 12089, 3568, 6387, 4019, 2130, 2337])
pams.fold("DEU-WINDSEEG", [5319, 4018])
pams.fold("DEU-ONSHORE-WIND-LAND", [2338])
pams.fold("DEU-EV-CHARGING", [9504, 11148, 1800, 1904, 5019, 9858])
pams.fold("DEU-EV-PROCUREMENT", [10073, 1793, 5011, 4412])
pams.fold("DEU-EV-COMPANY-CAR-TAX", [1895])
pams.fold("DEU-POWER-PLANT-STRATEGY", [10086, 4013])
pams.fold("EU-IPCEI", [6718, 10065])
pams.fold("DEU-H2-CORE-NETWORK", [12087, 12271])
pams.fold("DEU-H2GLOBAL", [6710])
pams.fold("DEU-COAL-EXIT", [6297])
pams.fold("DEU-GAS-STORAGE", [10728])
pams.fold("DEU-GRID-EXPANSION", [10080])
pams.excl("Strategy, plan, coalition agreement or umbrella fund implemented through instruments recorded elsewhere", [12252, 11570, 12372, 8106,
          12290, 12185, 6370, 5360, 74, 2527, 10853])
pams.excl("Industrial decarbonisation, green steel or aviation fuel measure; not specific to these cells", [12353, 11523])
pams.excl("Trade agreement, international partnership or research collaboration", [6819, 9810, 6551])
pams.excl("Energy-efficiency, buildings, heating, metering, sandbox or consulting measure", [8454, 4674, 11917, 4673, 1241, 4669, 4672, 841, 1467, 578,
          107, 930, 393, 4015, 9852, 8062, 2184, 271])
pams.excl("Horizontal, old or ended measure (critical entities, SPRIN-D, energy and eco taxes, 2011 energy and climate fund, 2010 energy act, "
          "Länder support, solar development centre, PV-storage subsidy (ended), biogas register, hard-coal mine closures (ended 2018), mining law, "
          "heat market incentive programme)", [11135, 11390, 1210, 2340, 966, 2945, 1326, 2334, 2457, 3588, 11654, 8132, 6554, 7780, 2390, 9602])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("DEU-EMOBILITY-BATTERY-RD", [163169, 163176])
nipo.fold("DEU-EXPORT-CREDIT-ENERGY", [163034, 163228, 163035, 163431])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[5] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[5] + "/pams_screen.csv", "policy_id", title_col="title")
    eu_nipo("Germany").run(a[3], "Entry ID", a[5] + "/eu_nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    eu_pams().run(a[4], "policy_id", a[5] + "/eu_pams_screen.csv", "policy_id", title_col="title")
