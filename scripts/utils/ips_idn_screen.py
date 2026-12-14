"""Indonesia set: screen the Indonesia GTA NIPO measures (40 linked to the 11 technologies in the October 2026 extract) and
the IEA PAMS candidates for Indonesia (44) into programme records of data/reference/industrial_policy/idn/records.yml or
exclusions with a reason.

Usage: python scripts/utils/ips_idn_screen.py <nipo.csv> <pams.csv> <out_dir>
"""
import sys
sys.path.insert(0, __import__("os").path.dirname(__file__))
from ips_screen_common import Screen

nipo = Screen()
nipo.fold("IDN-PERTAMINA-STATE", [129739])
nipo.fold("IDN-MINERAL-EXPORT-BANS", [58745, 103466, 143978, 73888, 62372, 56275, 57383, 19101, 17943, 138270, 18218])
nipo.fold("IDN-COAL-SUPPORT", [13775, 98681, 145017, 98609, 57380])
nipo.fold("IDN-EV-PROGRAMME", [73880, 73881, 131567, 121684, 121685])
nipo.fold("IDN-UPSTREAM-FISCAL", [80985])
nipo.excl("General export or import procedure (letters of credit, fuel trade licences, coal exporter registration, used capital goods, measuring "
          "instruments, temporary imports, budget-borne duties)", [63174, 20658, 19619, 19618, 19092, 62853, 62857, 13730, 62845, 64880, 73932, 70971])
nipo.excl("Not one of the 11 technologies or a minor measure (kratom, revoked coal licence, used lithium battery import ban, general aluminium foil "
          "safeguard, firm-specific duty exemption)", [139670, 11434, 83635, 66637, 82851])

# December 2026 extract (as of 2026-11-23): entries new to the candidates
nipo.fold("IDN-PERTAMINA-STATE", [63074, 63075])
nipo.fold("IDN-COAL-SUPPORT", [145009, 145010])
nipo.excl("Shipping and port restrictions; not these cells", [142897])

pams = Screen()
pams.fold("IDN-TKDN-POWER", [9388])
pams.fold("IDN-ROOFTOP-SOLAR", [8979, 6395])
pams.fold("IDN-ENERGY-BUFFER-RESERVES", [10256])
pams.fold("IDN-EV-CHARGING", [10543, 6396])
pams.fold("IDN-CARBON-PRICING", [8476, 10295])
pams.fold("IDN-COAL-SUPPORT", [12037])
pams.fold("IDN-RUPTL-PROCUREMENT", [3869, 10545])
pams.fold("IDN-RE-PRICING", [9176, 3868])
pams.fold("IDN-GEOTHERMAL", [3387, 3395, 2715, 3389, 2807])
pams.excl("Strategy, roadmap, plan or general law implemented through instruments recorded elsewhere", [12305, 12238, 10548, 3390, 1195, 2602, 109])
pams.excl("Trade agreement", [8970, 9880, 9132, 9126, 8562])
pams.excl("Budget, access, biofuels, waste, air-quality, lighting, multilateral fund or superseded measure", [7687, 7951, 8482, 8806, 11562, 12030, 6398,
          3398, 2806, 9614, 5156, 1317, 3229, 3392])

if __name__ == "__main__":
    a = sys.argv
    nipo.run(a[1], "Entry ID", a[3] + "/nipo_screen.csv", "entry_id", value_col="Size of Subsidy (USD Million)", title_col="Title")
    pams.run(a[2], "policy_id", a[3] + "/pams_screen.csv", "policy_id", title_col="title")
