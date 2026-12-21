"""Mexico set: screen the Mexico GTA NIPO measures (15 linked to the 11 technologies in the October 2026 extract) and the
IEA PAMS candidates for Mexico (74) into programme records of data/reference/industrial_policy/mex/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_mex_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("MEX-TRADE-REMEDIES", [55935, 55934, 19268, 19266, 16687, 15706, 63072])
nipo.fold("MEX-PEMEX-STATE", [149475, 55953])
nipo.excl("Trade licensing or prior-authorisation regime for monitoring (hydrocarbon permits, steel products); not a support instrument",
          [62067, 58672, 14697, 14696, 60411])
nipo.excl("2013-14 electricity opening, superseded by the 2025 electricity laws", [12262])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("MEX-PEMEX-STATE", [100893, 121670, 138586, 121919, 71938])
nipo.fold("MEX-LITHIUM-NATIONALISATION", [129259, 102181, 116546])
nipo.excl("Finance for assets or firms abroad (overseas mines, plants, upstream fields, foreign buyers' projects); finance for assets abroad is excluded", [102166])
nipo.excl("Trade authorisation, import monitoring, IMMEX rule or consumer fuel subsidy; not a support instrument", [60414, 60412, 154202, 61666, 162948])
nipo.excl("Undisclosed borrower or landfill biogas; not these cells", [121690, 121943])

pams = Screen()
pams.fold("MEX-EV-INCENTIVES", [11101, 1842, 4254, 4255, 1917])
pams.fold("MEX-ELECTRICITY-LAW-2025", [12306])
pams.fold("MEX-CEL-OBLIGATION", [976, 1243])
pams.fold("MEX-GEOTHERMAL", [3465])
pams.fold("MEX-DISTRIBUTED-GENERATION", [3458, 3459, 2438, 9140])
pams.excl("Budget line, strategy, plan, NDC or general law implemented through instruments recorded elsewhere",
          [9163, 9165, 9170, 9173, 12307, 5130, 7846, 10912, 10737])
pams.excl("Trade agreement", [9999, 8597, 8558, 9001, 8994, 8997, 9000, 8999, 8995, 9911, 8537, 8992, 9014])
pams.excl("Energy-efficiency standard, label or programme", [6120, 5366, 4766, 4935, 4745, 4751, 4737, 4765, 1238, 1705, 1703, 1620, 1623, 1704, 1706,
          568, 3456])
pams.excl("Hydrocarbon safety, methane or environmental technical rule", [5241, 5132, 5242, 5245, 5227, 6940, 5230, 5246, 3451, 10190])
pams.excl("Superseded by the 2013 reform or the 2025 electricity laws, or suspended (clean energy auctions since 2019)",
          [3784, 3466, 3464, 2803, 3467, 3461, 2442, 2441, 3460, 2440])
pams.excl("Single project", [6122, 8278])

# January 2027 extract (as of 2026-12-14): entries new to the candidates
nipo.excl("Trade authorisation, import monitoring, IMMEX rule or consumer fuel subsidy; not a support instrument", [162708])
nipo.excl("Outside these cells (steel wire ropes)", [149675])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
