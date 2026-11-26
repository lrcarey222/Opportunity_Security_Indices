"""Russia set: screen the Russia GTA NIPO measures (56 linked to the 11 technologies in the October 2026 extract) and the
IEA PAMS candidates for the Russian Federation (15) into programme records of data/reference/industrial_policy/rus/records.yml
or exclusions with a reason.

Usage: python scripts/utils/ips_rus_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("RUS-TRADE-REMEDIES", [144861, 18189])
nipo.fold("RUS-FUEL-EXPORT-BANS", [152345, 132216, 149809, 157219, 156066, 103262])
nipo.fold("RUS-OIL-GAS-TAX-REGIME", [116046, 71797, 71790, 71788])
nipo.fold("RUS-AUTO-LOCALISATION", [18077, 15334, 79987, 13032, 20252, 15286, 15326, 15336, 97278, 140226, 145971, 152391])
nipo.fold("RUS-CRITICAL-MINERALS", [139866, 114487])
nipo.fold("RUS-OILFIELD-EQUIPMENT", [130429])
nipo.fold("RUS-PROCUREMENT-LOCALISATION", [157565])
nipo.fold("RUS-BATTERY-GIGAFACTORY", [129367, 151500, 151503])
nipo.fold("RUS-IDF-ENERGY-EQUIPMENT", [138339, 129972, 154219])
nipo.fold("RUS-RES-CSA", [141613])
nipo.excl("Sanction, precious-metal or fiscal export measure; not a support instrument for these cells", [103835, 19534, 64917, 14528])
nipo.excl("General tariff modification or cable tariff; not targeted", [17074, 111545, 111546])
nipo.excl("Regional, transport or machinery measure outside these cells (Far East subsidies, school buses, trolleybuses, cryogenic stations, "
          "ship leasing, tractors, agricultural machinery, wire ropes, unclear glass firm)", [13720, 80916, 14989, 81366, 159067, 156739, 150322, 133640,
          156878, 144782])
nipo.excl("Microelectronics or general export credit; not these cells", [138679, 141103, 141610, 114431])

pams = Screen()
pams.fold("RUS-RES-CSA", [3263])
pams.fold("RUS-GAS-SUPPLY", [5207])
pams.excl("Strategy or guidelines", [6114, 12159, 2700])
pams.excl("Trade agreement", [9883, 9971, 9947])
pams.excl("Energy-efficiency, metering or environmental-fee measure", [5903, 131, 337, 1124, 858, 741, 4180])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
