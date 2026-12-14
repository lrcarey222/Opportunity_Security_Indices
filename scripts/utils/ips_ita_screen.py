"""Italy set: screen the Italy GTA NIPO measures (43 linked to the 11 technologies in the October 2026 extract), the IEA
PAMS candidates for Italy (88), and the EU-level candidates (scripts/utils/ips_eu_screen.py) into programme records of
data/reference/industrial_policy/ita/records.yml or exclusions with a reason.

Usage: python scripts/utils/ips_ita_screen.py <nipo.csv> <pams.csv> <eu_nipo.csv> <eu_pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen
from ips_eu_screen import eu_nipo, eu_pams

nipo = Screen()
nipo.fold("ITA-SOLAR-MFG", [121366, 116737, 132954, 99691, 120083, 152884])
nipo.fold("EU-EIB-CLEAN-ENERGY", [149801, 158751, 149794, 132145, 116133, 142932, 132090, 116150, 142955])
nipo.fold("ITA-SACE-CDP-FINANCE", [107065, 146278, 100520, 116580, 112525, 120365, 133266])
nipo.fold("ITA-BATTERY-MFG", [104733, 149491])
nipo.fold("ITA-GOLDEN-POWER", [11208])
nipo.fold("ITA-SACE-EXPORTS", [151110, 146757, 145574])
nipo.excl("Not one of the 11 technologies (agricultural machinery, e-bikes, motorcycles, bike brakes, climate control, cruise ships, power-electronics "
          "chips, computing fund, semiconductors, biorefineries, biomethane)", [116734, 116725, 100892, 158408, 116164, 102346, 113964, 107391, 109519,
          154745, 109461, 147921, 154213, 107631])
nipo.excl("Conto Energia bonus for EU-made panels (2011); the scheme closed to new plants in 2013", [14995])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("ITA-CAPACITY-MARKET-MACSE", [131583])
nipo.fold("ITA-BATTERY-MFG", [162663])
nipo.fold("ITA-SACE-EXPORTS", [151109, 101540])
nipo.excl("Covid-era SACE / CDP liquidity guarantees to energy suppliers, a gas-carrier ship, a bio venture fund or general exports; not these cells",
          [101732, 101731, 120267, 112124, 112562, 103992, 103993, 138233])
nipo.excl("Development contract for a product line not identified in the entry (verify)", [149486])

pams = Screen()
pams.fold("ITA-FER-X", [11180, 5730])
pams.fold("ITA-FER-2", [10680])
pams.fold("ITA-EV-INCENTIVES", [9519, 4156, 687, 4275, 4276, 4277])
pams.fold("ITA-RRF-CLEANTECH-MFG", [9725])
pams.fold("ITA-AUTOMOTIVE-FUND", [7477])
pams.fold("ITA-TRANSIZIONE-5", [11187])
pams.fold("EU-IPCEI", [9518])
pams.fold("ITA-H2-VALLEYS", [7806, 11788])
pams.fold("ITA-PERMITTING-RES", [11195, 11197])
pams.fold("ITA-RRF-RENEWABLES", [6421, 11223, 6420, 11196, 11200, 5732, 8206])
pams.fold("ITA-CAPACITY-MARKET-MACSE", [11216, 1329])
pams.fold("ITA-EV-CHARGING", [11219, 11220, 1898, 11085, 4091, 11154, 3888])
pams.fold("EU-OIL-STOCKS", [10222])
pams.fold("ITA-COAL-PHASEOUT", [8601])
pams.fold("EU-ETS", [608])
pams.excl("Strategy, plan or umbrella fund implemented through instruments recorded elsewhere", [10552, 6186, 7358, 1397])
pams.excl("Energy-efficiency, buildings, heating, white-certificate or demand-side measure", [5648, 5965, 7054, 426, 3689, 873, 266, 729, 11151, 121, 460,
          2821, 293, 2573, 113, 1356, 104, 1366, 11184, 11156, 11218, 2047, 502, 252, 1203, 5733])
pams.excl("Horizontal, sectoral or old measure (critical entities, EIA decree, market reform, ports, LNG for shipping, venture capital, rail, smart "
          "meters, gas market rules, hydro concessions, biofuels certification, old feed-in tariffs, purchase-and-resale, energy regulation, "
          "industrial emissions, Africa initiative)", [11135, 6561, 11209, 11236, 11192, 11230, 11321, 6530, 6560, 6559, 99, 10223, 11155, 595, 2927,
          2613, 3305, 6562, 1177, 9602, 8154, 5731])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[5] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[5] + "/pams_screen.csv", "policy_id", title_col="title")
    eu_nipo("Italy").run(a[3], "Entry ID", a[5] + "/eu_nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    eu_pams().run(a[4], "policy_id", a[5] + "/eu_pams_screen.csv", "policy_id", title_col="title")
