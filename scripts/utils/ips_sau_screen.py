"""Saudi Arabia set: screen the Saudi GTA NIPO measures (17 linked to the 11 technologies in the October 2026 extract) and
the IEA PAMS candidates for Saudi Arabia (6) into programme records of data/reference/industrial_policy/sau/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_sau_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("SAU-TRADE-REMEDIES", [144913])
nipo.fold("SAU-PIF-EV-MFG", [129771])
nipo.fold("SAU-IKTVA", [60127])
nipo.fold("SAU-LCGPA-MANDATORY-LIST", [138369, 138378, 138379, 140351, 149120])
nipo.fold("SAU-LOCALISATION-AGREEMENTS", [145619, 140366, 140367, 141010])
nipo.excl("Investment vehicle for mining assets abroad (Manara Minerals); finance for assets abroad is excluded", [116701])
nipo.excl("General import licensing or customs increase; not targeted", [81370, 140872])
nipo.excl("Trade finance for commodity-trader purchases; not these cells", [140557, 129084])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("SAU-LOCALISATION-AGREEMENTS", [162516, 162517, 162533])
nipo.fold("SAU-SIDF", [162544])
nipo.excl("Naval shipbuilding localisation; not these cells", [73325])

pams = Screen()
pams.fold("SAU-NREP", [6326, 6703])
pams.fold("SAU-EVIQ", [10434])
pams.excl("Institution, air-quality or general environmental regulation", [9606, 2843, 5842])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
