"""Argentina set: screen the Argentina GTA NIPO measures (25 linked to the 11 technologies in the October 2026 extract) and
the IEA PAMS candidates for Argentina (27) into programme records of data/reference/industrial_policy/arg/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_arg_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("ARG-RIGI", [157765, 145827, 156953])
nipo.fold("ARG-YPF-STATE", [122856, 11071])
nipo.fold("ARG-PLAN-GAS", [55967])
nipo.fold("ARG-HYDROCARBON-EXPORT-REGIME", [134829])
nipo.excl("Multilateral development bank loan (CAF), not Argentine policy", [114352, 116727])
nipo.excl("General import licensing, capital-goods or MERCOSUR tariff update; not targeted at these technologies", [100064, 57714, 136372, 140558, 63152, 68862])
nipo.excl("Motorcycle, bus or car programme not specific to EVs", [20708, 15364, 62665, 15102, 20092, 122864, 122947])
nipo.excl("Product outside the 11 technologies sharing HS codes (electrical connection terminals)", [17097])
nipo.excl("Old or general measure (public procurement of fuels, shipping credit line)", [17705, 99954])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("ARG-RIGI", [145828, 138391, 145006, 144085, 161658, 161097, 161899, 156248, 154290, 149107, 156081, 158213, 159201, 158053, 162676])
nipo.fold("ARG-ADCVD-TRANSFORMERS", [19573, 16768])
nipo.excl("Outside these cells, terminated or old (single-phase motors, boilers, Pan American export tax break 2010s)", [15737, 145928, 19907])
nipo.excl("Credit lines of the previous government (CreaAr, SME export and import-substitution lines)", [121687, 104359])

pams = Screen()
pams.fold("ARG-RENEWABLES-LAW", [2513])
pams.fold("ARG-DISTRIBUTED-GENERATION", [6159, 8055])
pams.fold("ARG-STORAGE-AUCTION", [10349])
pams.fold("ARG-PLAN-GAS", [6273])
pams.fold("ARG-NUCLEAR-PROGRAMME", [9873])
pams.excl("Plan or budget programme of the previous government, implemented through instruments recorded elsewhere or lapsed",
          [9043, 9049, 9312, 10343])
pams.excl("Trade agreement", [8538, 8592, 9273, 8591, 8594, 8560, 8595, 8585, 9014])
pams.excl("Energy-efficiency, transport or old environmental measure", [10347, 4006, 4012, 1236, 1138, 350, 9601, 5212])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.fold("ARG-RIGI", [163131])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
