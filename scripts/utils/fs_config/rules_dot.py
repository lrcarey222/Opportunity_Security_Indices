"""DOT award rules (FHWA 20.2xx / 23.xxx, FTA 20.5xx): field, regex, cells, archetype, scope, confidence, ips, note,
cfda_filter. They split the IIJA lines of FHWA's Highway Infrastructure Programs account (069-0548) and FTA's Transit
Infrastructure Grants account (069-2812) by the awards those accounts fund (File C, award financial).

Every row carries a DOT assistance-listing filter, and the file goes before rules_epa_usda.py in the generator call: the
USDA rule "ELECTRIFICATION|ELECTRIC" on listing titles would otherwise take NEVI's listing (20.277)."""
FHWA = r"^(20\.2|23\.|20\.9)"
FTA = r"^20\.5"
ZE = r"ZERO.EMISSION|BATTERY|ELECTRIC|\bBEBS?\b|\bZEBS?\b|CHARG"
ROWS = [
 # ---- FHWA ----
 ["cfda", r"^20\.277|NATIONAL ELECTRIC VEHICLE", "Electric Vehicles|Deployment", "enabling_infrastructure", "in", "high", "US-NEVI-CFI",
  "NEVI formula programme (IIJA Div. J): its own assistance listing.", FHWA],
 ["description", r"ELECTRIC VEHICLE|\bNEVI\b|EV CHARG|CHARGER|CHARGING (STATION|INFRASTRUCTURE)|ALTERNATIVE FUEL CORRIDOR", "Electric Vehicles|Deployment",
  "enabling_infrastructure", "in", "medium", "US-NEVI-CFI", "NEVI formula projects before FY2026 (booked under 20.205 until FHWA gave NEVI its own listing) and other charging projects.", FHWA],
 ["cfda", r".", "Out of scope|All", "out_of_scope", "out", "high", "",
  "Bridge formula and investment programmes, highway formula, freight, tribal, Appalachian and other highway awards.", FHWA],
 # ---- FTA: Buses and Bus Facilities (5339), incl. Low or No Emission (5339(c)) ----
 ["description", r"^(?!.*(BATTERY|BATTERY.ELECTRIC|\bBEBS?\b|CHARG)).*(HYDROGEN|FUEL.CELL)", "Electric Vehicles|Deployment:0.5;Green Hydrogen|Deployment:0.5",
  "capital_grant", "in", "low", "US-FTA-LOW-NO", "Hydrogen fuel-cell buses and fuelling stations (half vehicle, half hydrogen).", r"^20\.526"],
 ["description", ZE, "Electric Vehicles|Deployment", "capital_grant", "in", "medium", "US-FTA-LOW-NO",
  "Battery-electric and other zero-emission buses, chargers and facilities (Low-No and 5339(b) awards that buy them).", r"^20\.526"],
 ["description", r"\bCNG\b|COMPRESSED NATURAL GAS|NATURAL GAS|PROPANE|HYBRID|DIESEL|\bRNG\b", "Transport (non-EV)|All", "capital_grant", "adjacent", "medium",
  "US-FTA-LOW-NO", "Low-emission (not zero-emission) buses: CNG, propane, hybrid, clean diesel.", r"^20\.526"],
 ["description", r"LOW.?NO|LOW OR NO|NO.EMISSION|5339 ?\(C\)", "Electric Vehicles|Deployment:0.75;Transport (non-EV)|All:0.25", "capital_grant", "in", "low",
  "US-FTA-LOW-NO", "Low-No awards whose text names no fleet type; zero-emission share assumed.", r"^20\.526"],
 ["cfda", r".", "Out of scope|All", "out_of_scope", "out", "medium", "",
  "Bus and bus-facility awards that buy ordinary buses or facilities (5339(a)/(b)).", r"^20\.526"],
 ["cfda", r".", "Out of scope|All", "out_of_scope", "out", "high", "",
  "State of good repair, formula, rural, seniors and disabilities, capital investment and other transit awards. Formula "
  "awards that also mention zero-emission buses stay out: their IIJA money is not separable from the rest.", FTA],
 # ---- other listings funded from these accounts ----
 ["cfda", r".", "Electric Vehicles|Deployment", "rd_grant_mission", "in", "high", "US-NEVI-CFI",
  "Joint Office of Energy and Transportation awards made through DOE listings (EV charging testing, reliability and technical "
  "assistance), paid from FHWA's highway infrastructure account.", r"^81\.(086|010)"],
 ["cfda", r".", "Out of scope|All", "out_of_scope", "out", "high", "",
  "Rail, university transportation centres, ports, tribal roads and other listings funded from these accounts.", r"^(20\.|15\.)"],
]
