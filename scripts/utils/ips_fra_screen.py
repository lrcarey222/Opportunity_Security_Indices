"""France set: screen the France GTA NIPO measures (24 linked to the 11 technologies in the October 2026 extract), the IEA
PAMS candidates for France (84), and the EU-level candidates (scripts/utils/ips_eu_screen.py) into programme records of
data/reference/industrial_policy/fra/records.yml or exclusions with a reason.

Usage: python scripts/utils/ips_fra_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen
from ips_eu_screen import eu_nipo, eu_pams

nipo = Screen()
nipo.fold("FRA-BATTERY-GIGAFACTORY-AID", [121739, 129938, 142881, 131501, 109493])
nipo.fold("EU-EIB-CLEAN-ENERGY", [129550, 134783, 109897, 116109, 143730, 151841, 129544])
nipo.fold("FRA-SMR-SUPPORT", [136037])
nipo.fold("FRA-EV-BONUS-ECOSCORE", [121973, 159367, 156674, 156675])
nipo.fold("FRA-SOLAR-MFG", [136677])
nipo.fold("FRA-C3IV", [149037])
nipo.excl("Regional venture fund (EIF / OCCIGEN); not specific to these cells", [134113])
nipo.excl("E-fuels or semiconductors; not one of the 11 technologies", [150787, 132069, 149390])
nipo.excl("Early offshore-wind tender local-content condition (2011-12), not current (verify)", [20390])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("FRA-ORANO-STATE", [144542])
nipo.fold("FRA-FDI-SCREENING", [101360])
nipo.fold("FRA-CRITICAL-METALS", [157624, 157628])
nipo.fold("FRA-SMR-SUPPORT", [114545])
nipo.fold("FRA-CAPACITY-MECHANISM", [151573])
nipo.fold("FRA-NICKEL-NEW-CALEDONIA", [119456])
nipo.excl("Outside these cells or old (maritime fund, telecom cables, Dunkirk jobs pressure 2010)", [136038, 136039, 135569, 9315])

pams = Screen()
pams.fold("FRA-EV-TAX", [11348, 1955])
pams.fold("FRA-EV-BONUS-ECOSCORE", [7967, 11345, 9515])
pams.fold("FRA-H2-SUPPORT", [12293, 11948, 6727])
pams.fold("FRA-EV-CHARGING", [11352, 6728, 10849, 1784, 709, 1799, 1956, 5017])
pams.fold("FRA-GEOTHERMAL-GUARANTEE", [11483, 2256])
pams.fold("FRA-SOLAR-MFG", [7023])
pams.fold("FRA-BATTERY-GIGAFACTORY-AID", [7025])
pams.fold("FRA-MINING-CODE-REFORM", [7787, 8414])
pams.fold("FRA-CRITICAL-METALS", [8395])
pams.fold("FRA-RENEWABLE-TENDERS", [6681, 3698, 3901, 2548, 2801])
pams.fold("FRA-FDI-SCREENING", [9574])
pams.fold("FRA-FLEET-MANDATE", [4095, 5214])
pams.fold("FRA-NUCLEAR-ACCELERATION-LAW", [5171])
pams.excl("Strategy, plan or umbrella programme implemented through instruments recorded elsewhere (France 2030, resilience plan, hydrogen "
          "strategies, automotive contract, Grenelle, energy framework laws)", [12147, 6741, 7077, 6264, 6902, 11346, 280, 432, 2531, 204, 881, 370,
          8201])
pams.excl("Industrial decarbonisation or chemicals programme; not specific to these cells", [10851, 11879, 7027, 6391])
pams.excl("Energy-efficiency, buildings, heating, white-certificate or demand-side measure", [11351, 7467, 8460, 8461, 4647, 1191, 1224, 215, 1105,
          979, 1421, 2248, 727, 1161, 566, 194, 2642])
pams.excl("Horizontal or general measure (critical entities, windfall levy, power purchasing, anti-waste law, emergency gas plan, carbon tax "
          "frozen since 2018, transport renewable-energy tax, industrial emissions, electricity law 2000, rural electrification, ADEME)",
          [11135, 7962, 7357, 10155, 10727, 9064, 11354, 9602, 2251, 2254, 429, 7133])
pams.excl("Old or ended programme (CITE tax credit ended 2020, hydropower plan, biofuel programme, OSEO / Bpifrance generic innovation aid, "
          "2001 loan guarantees)", [826, 2639, 2250, 94, 2641, 764])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("FRA-CRITICAL-METALS", [161427])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[5] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[5] + "/pams_screen.csv", "policy_id", title_col="title")
    eu_nipo("France").run(a[3], "Entry ID", a[5] + "/eu_nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    eu_pams().run(a[4], "policy_id", a[5] + "/eu_pams_screen.csv", "policy_id", title_col="title")
