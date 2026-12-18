"""EU-level screen shared by the member-state sets (scripts/utils/ips_fra_screen.py, ips_deu_screen.py, ips_ita_screen.py).

GTA NIPO codes EU measures as implemented by "EUU" (2,059 entries linked to the 11 technologies in the October 2026
extract, most repeated once per member state) and IEA PAMS lists EU policies under "European Union" (129 candidates).
EU-wide instruments (trade remedies, NZIA, CRMA, ETS, Battery Regulation ...) are folded into EU-* records that each
member-state set carries with its own country code; grants and loans to a named project count only for the member
state where the project is, and are excluded from the other set.

Inputs: extracts with OPSI_IPS_ISO3=EUU and OPSI_IPS_PAMS_COUNTRY="European Union".
"""
from ips_screen_common import Screen


def eu_nipo(country):
    s = Screen()
    # member-state project grants and loans: this country's fold, any other excluded
    if country == "France":
        s.fold_title("EU-INNOVATION-FUND", r"^France: .*(Innovation Fund|Eolink)")
        s.excl_title("EU grant to a French project outside the 11 technologies (defence electronics, chips)", r"^France: .*(Thales|SiPearl)")
    if country == "Germany":
        s.fold_title("EU-INNOVATION-FUND", r"^Germany: .*Innovation Fund")
        s.fold_title("DEU-VULCAN-LITHIUM", r"^Germany: .*Vulcan Energy")
        s.excl_title("EU Horizon Europe grant to a German firm outside the 11 technologies (aero-engines, truck R&D)", r"^Germany: .*Horizon Europe")
    s.fold_title("EU-INNOVATION-FUND", r"^" + country + r": .*Innovation Fund")
    # January 2027 extract: provisional safeguard on hybrid vehicles (in force 1 Dec 2026)
    s.fold_title("EU-HYBRID-SAFEGUARD", r"safeguard measure on imports of certain new hybrid vehicles")
    s.excl_title("EU grant or loan to a project in another member state; counts for that country, not this one",
                 r"^(?!EU:)(?!" + country + r":)[^:]{3,120}: ")
    # EU-wide instruments
    s.fold_title("EU-BEV-CVD", r"battery electric vehicles")
    s.fold_title("EU-ADCVD-SOLAR-GLASS", r"solar glass")
    s.fold_title("EU-ADCVD-SILICON", r"imports of silicon from")
    s.fold_title("EU-ADCVD-GOES", r"grain-oriented")
    s.fold_title("EU-ADCVD-WIND-TOWERS", r"steel wind towers")
    s.fold_title("EU-ADCVD-SEAMLESS-PIPES", r"seamless pipes and tubes")
    s.fold_title("EU-ADCVD-ALUMINIUM-FOIL", r"aluminium (converter )?foil")
    s.fold_title("EU-ADCVD-EMD", r"manganese dioxides")
    s.fold_title("EU-CEF-ENERGY", r"Connecting Europe Facility")
    s.fold_title("EU-SOLAR-RULES-OF-ORIGIN", r"rules of origin on solar panels")
    s.fold_title("EU-EIB-CLEAN-ENERGY", r"EIB .*(wind|grid|Wind Power Package)|EIB announces EUR 500 million to support the supply of wind")
    s.fold_title("EU-BATTERY-BOOSTER", r"Battery Booster")
    s.excl_title("Trade remedy on a product outside the 11 technologies sharing HS codes (biodiesel, hot-rolled steel, steel ropes, persulphates, "
                 "e-bikes, graphite electrodes, gas cylinders)", r"biodiesel|hot-rolled|steel ropes|peroxosulphates|electric bicycles|graphite electrode|"
                 r"seamless steel cylinders")
    s.excl_title("Semiconductor, chips or dual-use export-control measure", r"Chips|dual-use|SiPearl")
    s.excl_title("Tariff suspension, tariff-rate quota or general import-duty change; liberalising or general, not support for the cell",
                 r"reduction of import duties|Import restriction changes|tariff-rate quota")
    s.excl_title("EIB fleet-leasing finance; not a cell instrument", r"ALD Pan-European")
    # December 2026 extract (as of 2026-11-23): entries new to the EU candidates
    s.fold("EU-ADCVD-ALUMINIUM-FOIL", [80771])
    s.excl("EIB or EIF general green-transition, venture or infrastructure fund finance; not specific to these cells",
           [141354, 141289, 139134, 137339, 140490])
    return s


def eu_pams():
    s = Screen()
    s.fold("EU-NZIA-PERMITTING", [9321])
    s.fold("EU-CRMA", [11108])
    s.fold("EU-BATTERY-REGULATION", [7635, 7198, 11116])
    s.fold("EU-INNOVATION-FUND", [5425, 6682])
    s.fold("EU-HYDROGEN-BANK", [11427, 12080])
    s.fold("EU-IPCEI", [11636, 5221])
    s.fold("EU-RED-III", [10701, 11602, 11640, 11603, 11604])
    s.fold("EU-AFIR", [11347, 11732])
    s.fold("EU-METHANE-REGULATION", [8478])
    s.fold("EU-GAS-SECURITY", [10246])
    s.fold("EU-OIL-STOCKS", [10245])
    s.fold("EU-ELECTRICITY-MARKET-DESIGN", [6513])
    s.fold("EU-CEF-ENERGY", [6743])
    s.fold("EU-EIB-CLEAN-ENERGY", [6315, 11420, 11438])
    s.fold("EU-HORIZON-BATTERY-RDD", [7197, 11377, 7052])
    s.fold("EU-HYDROGEN-GAS-PACKAGE", [11634, 6633])
    s.fold("EU-WEEE", [10179])
    s.fold("EU-UK-EV-ROO", [10504])
    s.excl("Strategy, plan, communication or roadmap implemented through instruments recorded elsewhere",
           [5418, 5986, 7058, 7199, 7200, 7201, 5406, 958, 5407, 5417, 2667, 2668, 2579, 1398, 5449, 6041, 8141, 5012, 7829, 10282])
    s.excl("Trade agreement, international partnership or declaration; partnerships are scored by the partnership framework",
           [9348, 8522, 7348, 7767, 8116, 9332, 9902, 9906, 9912, 8564, 9920, 9888, 9889, 9900, 9917, 9903, 9923, 9913, 9918, 9887, 9901, 9899, 9904,
            9915, 9910, 9909, 9908, 9911, 9914, 9921, 9922, 9905, 9919, 9907, 9916, 1030, 11405, 11624, 10017, 9319])
    s.excl("Energy-efficiency, ecodesign or labelling measure; not a supply-chain or deployment instrument for these cells",
           [10145, 4898, 8219, 4479, 4483, 4890])
    s.excl("Research infrastructure, skills network or technology platform without a cell instrument (ITER, JRC, ERIC, RES-SKILL, technology "
           "platforms, EIT InnoEnergy, masters programmes)", [6109, 11453, 11454, 8245, 2512, 2582, 2615, 8257, 8263, 7087])
    s.excl("Horizontal rule not specific to these cells (critical entities, dual-use exports, taxonomy, energy communities, waste framework, "
           "industrial emissions, environmental assessment, energy taxation)", [11135, 9318, 6240, 8216, 10129, 8119, 9602, 6368, 11646])
    s.excl("Umbrella fund or framework whose instruments are national (RRF, CISAF state-aid framework) or not available to France and Germany "
           "(Modernisation Fund)", [5989, 12010, 6063])
    s.excl("Old or superseded directive or guideline (2008 state-aid guidelines, 2009 RED, 2008 liberalisation, biofuels proposals)",
           [374, 2583, 2666, 2024])
    s.excl("Carbon capture and storage; not one of the 11 technologies", [5985])
    s.excl("Connecting Europe Facility streams for transport and digital; old CEF transport projects", [6329, 6331, 1769])
    return s
