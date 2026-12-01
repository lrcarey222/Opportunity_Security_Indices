"""Turkiye set: screen the Turkiye GTA NIPO measures (71 linked to the 11 technologies in the October 2026 extract) and the
IEA PAMS candidates for the Republic of Turkiye (41) into programme records of data/reference/industrial_policy/tur/records.yml
or exclusions with a reason.

Usage: python scripts/utils/ips_tur_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("TUR-TRADE-REMEDIES", [145287, 14450, 149980, 18452, 20158, 18361])
nipo.fold("TUR-HIT30-WIND", [139403, 139405, 139404, 139402])
nipo.fold("TUR-HIT30-EV", [139172, 139175, 139174, 139173, 139177])
nipo.fold("TUR-PROJECT-BASED-INCENTIVES", [78572, 73733, 100455, 100451, 100453, 105491, 83127, 154387, 103814, 103816, 98776, 141617, 83374])
nipo.fold("TUR-TOGG", [78462, 78465, 78167, 129337, 117748])
nipo.fold("TUR-COAL-STATE", [111621, 111622])
nipo.fold("TUR-IMPORT-LICENSING-CLEANTECH", [146839, 100829, 151817, 130418, 139672, 139908, 129779])
nipo.fold("TUR-EV-IMPORT-DUTIES", [107022, 140482, 19326, 149389, 149391, 149394, 84046, 58680])
nipo.fold("TUR-DOMESTIC-GAS", [82813])
nipo.fold("TUR-YEKDEM", [19253])
nipo.excl("Semiconductor or robotics programme; not these cells", [139394, 139397, 139395, 139396, 150239, 150241, 150240])
nipo.excl("General licensing, tariff or excise change outside these cells (doped elements, gas containers, hydraulic pumps, electrical apparatus, "
          "wall coverings, boilers, aluminium, duty reductions, fuel excise, sodium percarbonate, welding consumables)",
          [146841, 77759, 78805, 79034, 139280, 72120, 20481, 105477, 138341, 153814, 56587, 115498])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("TUR-TRADE-REMEDIES", [149979])
nipo.fold("TUR-EV-IMPORT-DUTIES", [149384, 149386])
nipo.fold("TUR-DOMESTIC-GAS", [115483, 115486])

pams = Screen()
pams.fold("TUR-GRID-INVESTMENT", [8931])
pams.fold("TUR-YEKA", [9513, 5796, 8167])
pams.fold("TUR-EV-TAX", [6195, 4160, 1938])
pams.fold("TUR-YEKDEM", [5848, 2914])
pams.fold("TUR-GEOTHERMAL", [2553])
pams.excl("Strategy, plan or market law implemented through instruments recorded elsewhere", [11094, 7908, 5795, 8103, 3440, 4711, 354, 2353])
pams.excl("Trade agreement", [9879, 9886, 9885, 8566, 9952, 8549, 9878, 9881, 9953, 9950, 9898, 9956, 9955, 9876, 9954, 9951])
pams.excl("Public investment budget line, air pollution, stoves or information measure", [9506, 9483, 9484, 9511, 9609, 30, 754])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
