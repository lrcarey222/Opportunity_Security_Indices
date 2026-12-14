"""South Africa set: screen the South Africa GTA NIPO measures (34 linked to the 11 technologies in the October 2026 extract)
and the IEA PAMS candidates for South Africa (34) into programme records of data/reference/industrial_policy/zaf/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_zaf_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("ZAF-TARIFFS-CLEANTECH", [138116, 146365, 146371, 15750, 16901, 61771])
nipo.fold("ZAF-TRADE-REMEDIES-PIPES", [150144, 101112, 101143, 13303])
nipo.fold("ZAF-IDC-CRITICAL-MINERALS", [156466, 159738, 150202, 149764, 149517, 149499, 116612])
nipo.fold("ZAF-AUTO-EV", [159737])
nipo.fold("ZAF-IDC-COMPONENT-FINANCE", [149875, 149715])
nipo.fold("ZAF-IDC-COAL", [149518])
nipo.fold("ZAF-REIPPPP", [73543])
nipo.fold("ZAF-DESIGNATED-PROCUREMENT", [111477, 55788])
nipo.excl("General tariff change on steel, aluminium, heat exchangers or mixed lines; not targeted", [72810, 82231, 82229, 83504, 139905])
nipo.excl("Outside these cells or unclear (solar water heaters, pumps and motors, renewable fuels, unidentified automotive loan)", [55769, 60098, 55853,
          149711, 149712])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("ZAF-TARIFFS-CLEANTECH", [160694])
nipo.fold("ZAF-EPR", [56697])
nipo.fold("ZAF-BESIPPPP", [145818])
nipo.fold("ZAF-DESIGNATED-PROCUREMENT", [57122])
nipo.fold("ZAF-IDC-CRITICAL-MINERALS", [159734])
nipo.excl("Petroleum import permit or logistics tax allowance; not these cells", [153322, 61518])

pams = Screen()
pams.fold("ZAF-REIPPPP", [8264])
pams.fold("ZAF-RENEWABLE-TAX-INCENTIVES", [7902])
pams.fold("ZAF-TRANSMISSION-IPP", [9324])
pams.fold("ZAF-EMBEDDED-GENERATION", [6709])
pams.fold("ZAF-EPR", [10183])
pams.excl("Plan, strategy, roadmap or declaration implemented through instruments recorded elsewhere", [10448, 3998, 122, 2921, 2524, 10446, 7796, 9829,
          7762, 825, 8244, 2532])
pams.excl("Trade agreement", [8893, 9921])
pams.excl("Fuel tax, biofuels, chrome ore, emissions rules, solar water heating, efficiency or old measure", [12418, 7603, 7766, 6322, 6227, 6229, 9619,
          1860, 2017, 2637, 2550, 1395, 392, 2487, 8914])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
